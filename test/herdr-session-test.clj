;; Run: bb test/herdr-session-test.clj
(ns herdr-session-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing run-tests]]))

(def tool (str (fs/path (fs/parent (fs/parent (fs/absolutize *file*))) "herdr-session.clj")))
(def root "/fixture/herdr [space] \\ and »")
(def root-datom "«/fixture/herdr [space] \\\\ and \\»»")
(def parts
  ["«/source dir»" "{ /codex/a /home/a /run/a [ A ] }"
   "{ /codex/b /home/b /run/b [ B ] }" "[ { Codex [ / «!» ] [ esc ] [] } ]"
   "[ Psyche Mind ]" "Some./run/message.sock" "None" "/run/curriculum.sock"
   "60" "Some.«one {line} [with] \\«literal\\»\n next; line»" "old-seat" root-datom])
(defn nexus [fields] (str "{ " (str/join " " fields) " }"))

(def flow-fake
  "#!/bin/sh
set -eu
[ \"$#\" = 1 ]
cd \"$FIXTURE\"
case \"$1\" in
  Configuration)
    echo Configuration >> trace
    if [ -f committed ]; then
      printf 'Configuration.{ %s [] [] }\\n' \"$(cat committed)\"
    else
      cat observed
    fi
    ;;
  Configure.Nexus.*)
    echo Configure.Nexus >> trace
    printf '%s' \"$1\" > request
    if [ \"$MODE\" = refused ]; then
      echo ConfigureRefused.StoreRefused
    else
      printf '%s\\n' \"${1#Configure.Nexus.}\" > committed
      printf 'Configured.Nexus.%s\\n' \"$(cat committed)\"
      if [ \"$MODE\" = mismatched ]; then cp other committed; fi
    fi
    ;;
  *) exit 90 ;;
esac
")

(def herdr-fake
  "#!/bin/sh
set -eu
cd \"$FIXTURE\"
[ \"$XDG_CONFIG_HOME\" = \"$EXPECTED_ROOT\" ]
[ -z \"${HERDR_SESSION+x}${HERDR_SOCKET_PATH+x}${HERDR_CLIENT_SOCKET_PATH+x}${HERDR_CONFIG_PATH+x}\" ]
if [ \"$*\" = 'session list --json' ]; then
  echo List >> trace
  echo '{\"sessions\":[{\"name\":\"default\",\"running\":true},{\"name\":\"old-seat\",\"running\":false}]}'
elif [ \"$1\" = '--session' ]; then
  case \"$3\" in
    server)
      [ \"$#\" = 3 ]
      printf '%s' \"$2\" > started
      echo Start >> trace
      if [ \"$MODE\" = failed ]; then exit 91; fi
      touch available
      while [ ! -f stop ]; do sleep 0.02; done
      touch stopped
      ;;
    status)
      [ \"$#\" = 5 ] && [ \"$4\" = server ] && [ \"$5\" = --json ]
      if [ \"$MODE\" != timeout ] && [ -f available ]; then
        [ \"$2\" = \"$(cat started)\" ]
        echo Ready >> trace
        printf '{\"running\":true,\"compatible\":true,\"session\":\"%s\"}\\n' \"$2\"
      else
        echo '{\"running\":false}'
      fi
      ;;
    *) exit 92 ;;
  esac
else
  exit 93
fi
")

(defn fake-cli [dir filename body]
  (let [path (str (fs/path dir filename))]
    (spit path body)
    (fs/set-posix-file-permissions path "rwx------")
    path))

(defn fixture [mode initial authored]
  (fs/with-temp-dir [dir {}]
    (let [file #(str (fs/path dir %))
          flow (fake-cli dir "fake-meta" flow-fake)
          herdr (fake-cli dir "fake-herdr" herdr-fake)
          args ["bb" tool flow herdr (if (= mode "timeout") "350" "4000") "20"]]
      (spit (file "observed") initial)
      (spit (file "other") (nexus (assoc parts 0 "/different")))
      (when authored (spit (file "baseline") authored))
      (try
        (let [result @(process/process
                       (cond-> args authored (conj (file "baseline")))
                       {:out :string :err :string
                        :extra-env {"FIXTURE" (str dir) "MODE" mode "EXPECTED_ROOT" root
                                    "XDG_CONFIG_HOME" "/flow/selected/place"
                                    "HERDR_SESSION" "inherited-session"
                                    "HERDR_SOCKET_PATH" "/other/api"
                                    "HERDR_CLIENT_SOCKET_PATH" "/other/client"
                                    "HERDR_CONFIG_PATH" "/other/config.toml"}})
              read-file #(when (fs/exists? (file %)) (slurp (file %)))]
          (assoc result
                 :trace (some-> (read-file "trace") str/split-lines)
                 :started (read-file "started")
                 :request (read-file "request")))
        (finally
          (spit (file "stop") "")
          (when (and (not= mode "failed") (fs/exists? (file "started")))
            (loop [remaining 100]
              (when (and (pos? remaining) (not (fs/exists? (file "stopped"))))
                (Thread/sleep 20)
                (recur (dec remaining))))))))))

(def existing (str "Configuration.{ " (nexus parts) " [ { fixture [ A B ] } ] [] }"))

(defn assert-success [result source]
  (let [{:keys [exit out err trace started request]} result]
    (is (zero? exit) err)
    (is (= "" err))
    (is (and started (re-matches #"[a-z0-9]{4}" started)))
    (is (= (str started "\n") out))
    (is (= ["Configuration" "List" "Start" "Ready" "Configure.Nexus" "Configuration"] trace))
    (is (= (str "Configure.Nexus." (nexus (assoc source 10 started))) request))))

(deftest same-four-characters-from-herdr-through-nexus
  (assert-success (fixture "ok" existing nil) parts))

(deftest authored-nexus-is-used-only-on-first-configuration
  (let [authored (assoc parts 0 "«/authored source»")
        baseline (str "Configure.Nexus." (nexus authored))]
    (assert-success (fixture "ok" "Unconfigured" baseline) authored)
    (assert-success (fixture "ok" existing baseline) parts)))

(deftest missing-or-incomplete-baseline-never-starts-herdr
  (doseq [[authored message] [[nil #"authored Configure.Nexus"]
                              ["Configure.Nexus.{ /only-one }" #"twelve-field"]]]
    (let [{:keys [exit err trace started request]} (fixture "ok" "Unconfigured" authored)]
      (is (= 1 exit))
      (is (re-find message err))
      (is (= ["Configuration"] trace))
      (is (nil? started))
      (is (nil? request)))))

(deftest flow-is-not-configured-if-herdr-never-becomes-ready
  (doseq [[mode message] [["failed" #"exited before"] ["timeout" #"deadline"]]]
    (let [{:keys [exit err trace request]} (fixture mode existing nil)]
      (is (= 1 exit))
      (is (re-find message err))
      (is (= ["Configuration" "List" "Start"] trace))
      (is (nil? request)))))

(deftest a-configure-reply-and-matching-readback-are-required
  (doseq [[mode trace message]
          [["refused" ["Configuration" "List" "Start" "Ready" "Configure.Nexus"] #"Configured.Nexus"]
           ["mismatched" ["Configuration" "List" "Start" "Ready" "Configure.Nexus" "Configuration"] #"readback"]]]
    (let [result (fixture mode existing nil)]
      (is (= 1 (:exit result)))
      (is (= "" (:out result)))
      (is (= trace (:trace result)))
      (is (re-find message (:err result))))))

(let [{:keys [fail error]} (run-tests)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
