#!/usr/bin/env bb
(ns herdr-session
  (:require [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str])
  (:import [java.security SecureRandom]))

;; Flow 0.72.6 / flow-meta 0.72.0: HerdrSessionName and HerdrConfigRoot
;; are the last two fields of the twelve-field ConfigureNexus record.
(defn- fail [message] (throw (ex-info message {})))

(defn- fields
  "Split one compact Datom record without decoding or rewriting its fields."
  [text]
  (when-not (and text (str/starts-with? text "{") (str/ends-with? text "}"))
    (fail "Expected a braced Nexus configuration datom."))
  (let [end (dec (count text))
        groups {\{ \} \[ \] \< \>}
        opaque {\« \» \( \)}]
    (loop [i 1 start nil stack [] quote nil parts []]
      (if (= i end)
        (if (or quote (seq stack))
          (fail "Unclosed Nexus configuration field.")
          (cond-> parts start (conj (subs text start i))))
        (let [c (nth text i)
              next-i (inc i)
              start* (or start i)]
          (cond
            quote
            (let [[open close depth] quote]
              (cond
                (and (= c \\) (< next-i end)) (recur (+ i 2) start stack quote parts)
                (= c open) (recur next-i start stack [open close (inc depth)] parts)
                (= c close) (recur next-i start stack (when (> depth 1) [open close (dec depth)]) parts)
                :else (recur next-i start stack quote parts)))
            (opaque c) (recur next-i start* stack [c (opaque c) 1] parts)
            (groups c) (recur next-i start* (conj stack (groups c)) nil parts)
            (#{\} \] \>} c)
            (if (= c (peek stack))
              (recur next-i start (pop stack) nil parts)
              (fail "Unmatched Nexus configuration delimiter."))
            (#{\» \) \;} c) (fail "Expected compact Datom fields without comments.")
            (and (empty? stack) (or (Character/isWhitespace ^char c) (Character/isSpaceChar ^char c)))
            (recur next-i nil stack nil (cond-> parts start (conj (subs text start i))))
            :else (recur next-i start* stack nil parts)))))))

(defn- body [tag text]
  (if (str/starts-with? text tag)
    (subs text (count tag))
    (fail (str "Expected " tag " from the Nexus configuration."))))

(defn- nexus-fields [record]
  (let [parts (fields record)]
    (when-not (= 12 (count parts))
      (fail "Expected a twelve-field Configure.Nexus declaration."))
    parts))

(defn- snapshot-nexus [snapshot]
  (nexus-fields (first (fields (body "Configuration." snapshot)))))

(defn- datom-string [field]
  (cond
    (and (str/starts-with? field "«") (str/ends-with? field "»"))
    (str/replace (subs field 1 (dec (count field))) #"\\([\\«»])" "$1")
    (re-matches #"[^\s{}\[\]<>()«»;]+" field) field
    :else (fail "Expected a Datom string in the Nexus declaration.")))

(defn- call [argv opts]
  (let [child (process/process argv (merge {:in "" :out :string :err :inherit}
                                          (dissoc opts :timeout-ms)))
        result (if-let [ms (:timeout-ms opts)] (deref child ms ::timeout) @child)]
    (when (= ::timeout result)
      (.destroyForcibly ^Process (:proc child))
      (fail (str (first argv) " did not answer before the deadline.")))
    (when-not (zero? (:exit result))
      (fail (str (first argv) " exited " (:exit result) ".")))
    (str/trim (:out result))))

(defn- new-name [occupied]
  (let [random (SecureRandom.)
        alphabet "abcdefghijklmnopqrstuvwxyz0123456789"]
    (loop []
      (let [name (apply str (repeatedly 4 #(nth alphabet (.nextInt random (count alphabet)))))]
        (if (occupied name) (recur) name)))))

(defn- herdr-env [root]
  (-> (into {} (System/getenv))
      (dissoc "HERDR_SESSION" "HERDR_SOCKET_PATH" "HERDR_CLIENT_SOCKET_PATH" "HERDR_CONFIG_PATH")
      (assoc "XDG_CONFIG_HOME" root)))

(defn- session-list [herdr env]
  (let [{:keys [sessions]} (json/parse-string (call [herdr "session" "list" "--json"] {:env env}) true)]
    (when-not (and (vector? sessions) (every? #(string? (:name %)) sessions))
      (fail "Expected Herdr session list JSON."))
    (into #{} (map :name) sessions)))

(defn- start-session [herdr env name wait-ms poll-ms]
  ;; The same regular named headless server and detachment as Herdr's
  ;; ordinary client autostart. No terminal or Flow daemon owns this process.
  (let [argv [herdr "--session" name]
        child (:proc (process/process (into ["setsid" "--"] (conj argv "server"))
                                     {:env env :in "" :out :discard :err :discard}))
        deadline (+ (quot (System/nanoTime) 1000000) wait-ms)]
    (loop []
      (when-not (.isAlive ^Process child)
        (fail (str "Herdr server " name " exited before it was ready.")))
      (let [left (- deadline (quot (System/nanoTime) 1000000))]
        (when-not (pos? left)
          (fail (str "Herdr server " name " was not ready before the deadline.")))
        (let [reply (call (into argv ["status" "server" "--json"]) {:env env :timeout-ms left})
              status (json/parse-string reply true)]
          (if (false? (:running status))
            (do (Thread/sleep (min left poll-ms)) (recur))
            (when-not (and (true? (:running status)) (true? (:compatible status))
                           (= name (:session status)) (.isAlive ^Process child))
              (fail (str "Herdr status did not confirm the new server " name ".")))))))))

(defn- run-session [flow-meta herdr wait-ms poll-ms baseline]
  (let [read-configuration #(call [flow-meta "Configuration"] {})
        old (read-configuration)
        unconfigured (= "Unconfigured" old)
        original (if unconfigured
                   (if baseline
                     (nexus-fields (body "Configure.Nexus." (str/trim (slurp baseline))))
                     (fail "Unconfigured: supply an authored Configure.Nexus datom file for this place."))
                   (snapshot-nexus old))
        previous (datom-string (nth original 10))
        root (datom-string (nth original 11))
        env (herdr-env root)]
    (when-not (and (str/starts-with? root "/") (not (str/includes? root "\u0000"))
                   (not-any? #{".."} (str/split root #"/")))
      (fail "HerdrConfigRoot must be an absolute path without a parent traversal."))
    (let [name (new-name (conj (session-list herdr env) previous))
          expected (assoc original 10 name)]
      (start-session herdr env name wait-ms poll-ms)
      (try
        (let [request (str "Configure.Nexus.{ " (str/join " " expected) " }")
              ack (nexus-fields (body "Configured.Nexus." (call [flow-meta request] {})))
              readback (snapshot-nexus (read-configuration))]
          ;; Both server replies are canonical. The authored baseline need
          ;; not be; its non-name fields went into the typed request intact.
          (when-not (and (= name (datom-string (nth ack 10))) (= ack readback)
                         (or unconfigured (= (assoc ack 10 name) expected)))
            (fail "Nexus configuration readback did not match the requested change."))
          name)
        (catch Exception e
          (fail (str "Herdr " name " started, but Flow configuration was not confirmed: " (ex-message e))))))))

(defn -main [& args]
  (let [[flow-meta herdr wait poll baseline] args
        wait-ms (some-> wait parse-long)
        poll-ms (some-> poll parse-long)]
    (when-not (and (<= 4 (count args) 5) wait-ms poll-ms (pos? wait-ms) (pos? poll-ms))
      (fail "Usage: bb herdr-session.clj FLOW-META HERDR READY-TIMEOUT-MS POLL-MS [BASELINE-DATOM]"))
    (println (run-session flow-meta herdr wait-ms poll-ms baseline))))

(when (= *file* (System/getProperty "babashka.file"))
  (try
    (apply -main *command-line-args*)
    (catch Exception e
      (binding [*out* *err*] (println (ex-message e)))
      (System/exit 1))))
