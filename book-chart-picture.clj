(ns book-chart-picture
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str])
  (:import [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpClient WebSocket$Listener]
           [java.time Duration]
           [java.util.concurrent CompletableFuture TimeUnit TimeoutException]))

(def ^:private raster-script (fs/path (fs/parent (fs/absolutize *file*)) "book-chart-raster.js"))
(def ^:private settings-path (fs/path (fs/parent raster-script) "book-chart-render.json"))
(def ^:private raster-page
  (str "<!doctype html><meta charset=\"utf-8\">"
       "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; script-src file:; style-src 'unsafe-inline'; img-src data:\">"
       "<style>html,body,#chart{margin:0;padding:0}</style>"
       "<div id=\"chart\"></div><script src=\"mermaid.js\"></script><script src=\"raster.js\"></script>"))

(defn- fail [reason] (throw (ex-info reason {})))

(defn- settings-fault [reason path field cause]
  (let [data (cond-> {:reason reason :path (str path)}
               field (assoc :field field))]
    (ex-info (pr-str data) data cause)))

(defn read-settings
  "Read the carrier's one ordinary renderer record; invalid or absent data is a refusal."
  ([] (read-settings settings-path))
  ([path]
   (let [{:keys [limits timing viewport capture mermaid browserFlags messages] :as settings}
         (try (json/parse-string-strict (slurp (str path) :encoding "UTF-8") true)
              (catch Exception e (throw (settings-fault :chart-render-settings-unreadable path nil e))))
         require! (fn [field valid?]
                    (when-not valid? (throw (settings-fault :chart-render-settings-invalid path field nil))))
         positive? #(and (number? %) (Double/isFinite (double %)) (pos? %))]
     (require! :limits (pos-int? (:pageBytes limits)))
     (require! :timing
               (every? #(pos-int? (get timing %))
                       [:startPollMs :startAttempts :pagePollMs :pageAttempts :connectMs :callMs :batchMs :retireMs]))
     (require! :viewport (and (every? #(pos-int? (get viewport %)) [:width :height])
                              (positive? (:deviceScaleFactor viewport)) (boolean? (:mobile viewport))))
     (require! :capture (and (pos-int? (:maxDimension capture))
                              (every? #(positive? (get capture %))
                                      [:preferredScale :boundsTolerance :scaleTolerance])
                              (string? (:background capture)) (not (str/blank? (:background capture)))))
     (require! :mermaid (and (false? (:startOnLoad mermaid)) (= "strict" (:securityLevel mermaid))
                              (boolean? (:deterministicIds mermaid)) (string? (:deterministicIDSeed mermaid))
                              (boolean? (get-in mermaid [:flowchart :useMaxWidth]))))
     (require! :browserFlags
               (and (vector? browserFlags) (every? string? browserFlags)
                    (every? #(str/starts-with? % "--") browserFlags)
                    (let [keys (map #(first (str/split % #"=" 2)) browserFlags)]
                      (and (= (count keys) (count (set keys))) (not (some #{"--user-data-dir"} keys))))
                    (every? (set browserFlags)
                            ["--disable-background-networking" "--remote-debugging-address=127.0.0.1"
                             "--remote-debugging-port=0" "--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE localhost"])))
     (require! :messages
               (every? #(let [s (get messages %)] (and (string? s) (not (str/blank? s))))
                       [:browserStart :browserTimeout :browserRefused :browserExpression :pageStart :chart
                        :chartUnknown :missingSvg :invalidViewBox :canvasMismatch :geometry :png :size :renderer
                        :prepare :slots :incomplete :retiredFigures :alt :browserRetirement]))
     settings)))

(defn message [settings key & args]
  (apply format (get-in settings [:messages key]) args))

(defn- browser-url [{:keys [timing] :as settings} profile browser]
  (let [port-file (fs/path profile "DevToolsActivePort")]
    (loop [left (:startAttempts timing)]
      (let [[port route] (when (fs/exists? port-file) (str/split-lines (slurp (str port-file))))]
        (cond
          (and port route) (str "ws://127.0.0.1:" port route)
          (or (zero? left) (not (.isAlive ^Process (:proc browser)))) (fail (message settings :browserStart))
          :else (do (Thread/sleep (:startPollMs timing)) (recur (dec left))))))))

(defn- with-cdp [{:keys [timing] :as settings} url body]
  (let [pending (atom {})
        buffer (StringBuilder.)
        listener (reify WebSocket$Listener
                   (onOpen [_ ws] (.request ws 1) nil)
                   (onText [_ ws chars last?]
                     (.append buffer chars)
                     (when last?
                       (let [{:keys [id] :as m} (json/parse-string (str buffer) true)]
                         (.setLength buffer 0)
                         (when-let [reply (@pending id)] (deliver reply m))))
                     (.request ws 1)
                     nil))
        client (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofMillis (:connectMs timing))) .build)
        socket (.get (.buildAsync (.newWebSocketBuilder client) (URI/create url) listener)
                     (:connectMs timing) TimeUnit/MILLISECONDS)
        next-id (atom 0)
        deadline (+ (System/nanoTime) (* 1000000 (:batchMs timing)))]
    (try
      (body (fn [method params session]
              (let [id (swap! next-id inc)
                    reply (promise)
                    remaining #(max 1 (long (min (:callMs timing) (quot (- deadline (System/nanoTime)) 1000000))))
                    request (cond-> {:id id :method method :params params}
                              session (assoc :sessionId session))]
                (swap! pending assoc id reply)
                (try
                  (.get (.sendText socket (json/generate-string request) true) (remaining) TimeUnit/MILLISECONDS)
                  (let [m (deref reply (remaining) nil)]
                    (cond
                      (nil? m) (fail (message settings :browserTimeout method))
                      (:error m) (fail (message settings :browserRefused method (get-in m [:error :message])))
                      :else (:result m)))
                  (finally (swap! pending dissoc id))))))
      (finally (.abort socket)))))

(defn- evaluate [settings call expression]
  (let [reply (call "Runtime.evaluate" {:expression expression :awaitPromise true :returnByValue true})]
    (if (:exceptionDetails reply)
      (fail (or (get-in reply [:result :description]) (message settings :browserExpression)))
      (get-in reply [:result :value]))))

(defn- await-page [{:keys [timing] :as settings} call page]
  (call "Page.navigate" {:url page})
  (loop [left (:pageAttempts timing)]
    (if (zero? left)
      (fail (message settings :pageStart))
      (when-not (evaluate settings call (str "location.href === " (json/generate-string page)
                                    " && typeof window.bookChartPicture === 'function'"))
        (Thread/sleep (:pagePollMs timing))
        (recur (dec left))))))

(defn- capture [{:keys [limits viewport mermaid capture] :as settings} request page charts]
  (let [{:keys [targetId]} (request "Target.createTarget" {:url "about:blank"} nil)
        {:keys [sessionId]} (request "Target.attachToTarget" {:targetId targetId :flatten true} nil)
        call #(request %1 %2 sessionId)]
    (call "Page.enable" {})
    (call "Emulation.setDeviceMetricsOverride" viewport)
    (await-page settings call page)
    (evaluate settings call (str "window.mermaid.initialize(" (json/generate-string mermaid) ")"))
    (loop [left (seq charts) index 1 pictures [] size 0]
      (if-let [chart (first left)]
        (let [picture
              (try
                (let [{:keys [width height scale labels fault]}
                      (evaluate settings call (str "window.bookChartPicture(" (json/generate-string chart) "," index ","
                                                   (json/generate-string capture) ")"))
                      alt (str (message settings :alt index) (when (seq labels) (str ": " (str/join "; " labels))))]
                  (when fault (fail (message settings (keyword fault))))
                  (when-not (and (pos-int? width) (pos-int? height) (number? scale) (pos? scale)
                                 (string? alt) (not (str/blank? alt)))
                    (fail (message settings :geometry)))
                  (let [{:keys [data]} (call "Page.captureScreenshot"
                                            {:format "png" :fromSurface true :captureBeyondViewport true
                                             :clip {:x 0 :y 0 :width width :height height :scale scale}})]
                    (when-not (and (string? data) (str/starts-with? data "iVBORw0KGgo"))
                      (fail (message settings :png)))
                    {:width width :height height :alt alt :png data}))
                (catch Exception e
                  (throw (ex-info (message settings :chart index
                                          (first (str/split-lines (or (ex-message e) (message settings :chartUnknown)))))
                                  {:chart index} e))))
              total (+ size (count (:png picture)))]
          (when (> total (:pageBytes limits)) (fail (message settings :size (:pageBytes limits))))
          (recur (next left) (inc index) (conj pictures picture) total))
        pictures))))

(defn- descendants [^ProcessHandle owner]
  (with-open [handles (.descendants owner)]
    (vec (.toArray handles))))

(defn- alive? [^ProcessHandle owner] (.isAlive owner))

(defn- stop-owned! [force? tree]
  (doseq [^ProcessHandle owner tree :when (alive? owner)]
    (if force? (.destroyForcibly owner) (.destroy owner))))

(defn- retired? [tree timeout-ms]
  (try
    (let [exits (for [^ProcessHandle owner tree :when (alive? owner)] (.onExit owner))]
      (.get (CompletableFuture/allOf (into-array CompletableFuture exits)) timeout-ms TimeUnit/MILLISECONDS))
    true
    (catch TimeoutException _ false)))

(defn- retire! [{:keys [timing] :as settings} root]
  (let [timeout (:retireMs timing)
        fault (fn [data cause]
                (ex-info (message settings :browserRetirement)
                         (assoc data :reason :chart-browser-retirement-unproved) cause))
        ;; Keep the ProcessHandles captured before signaling; never reacquire by PID.
        {:keys [tree complete? cause]}
        (try
          (if (alive? root)
            (let [tree (into [root] (descendants root))]
              ;; If the root exits during the snapshot, known handles are still
              ;; ours to stop but the snapshot is not proof of the whole tree.
              {:tree tree :complete? (alive? root)})
            {:tree [root]})
          (catch Exception e {:tree [root] :cause e}))
        attempt (try
                  (stop-owned! false tree)
                  (if-not (retired? tree timeout) {:phase :timeout})
                  (catch Exception e {:phase :wait :cause e}))]
    (if attempt
      (let [later (try {:handles (into [] (mapcat descendants) (filter alive? tree))}
                       (catch Exception e {:error e}))
            owned (distinct (into tree (:handles later)))
            cleanup (try
                      (stop-owned! true owned)
                      {:retired-after-force (retired? owned timeout)}
                      (catch Exception e {:error e}))
            problem (fault (assoc (dissoc attempt :cause)
                                  :retired-after-force (:retired-after-force cleanup))
                           (or (:cause attempt) cause))]
        (doseq [e (keep :error [later cleanup])] (.addSuppressed problem e))
        (throw problem))
      (when-not complete?
        (throw (fault {:phase :snapshot} cause))))))

(defn- with-browser-retirement [settings root render]
  (let [result (try {:pictures (render)} (catch Throwable e {:render-fault e}))
        cleanup (try (retire! settings root) nil (catch Exception e e))]
    (if-let [render-fault (:render-fault result)]
      (if cleanup
        (let [problem (ex-info (str (or (ex-message render-fault) (message settings :renderer))
                                    "\n" (ex-message cleanup))
                               (assoc (ex-data render-fault) :retirement (ex-data cleanup))
                               render-fault)]
          (.addSuppressed problem cleanup)
          (throw problem))
        (throw render-fault))
      (if cleanup (throw cleanup) (:pictures result)))))

(defn render-pictures
  "Draw all charts in one offline pinned browser, or refuse the whole output."
  [{:keys [browserFlags] :as settings} charts]
  (if (empty? charts)
    []
    (if-let [{:keys [chromium bundle]} (book-mermaid/pinned-runtime)]
      (fs/with-temp-dir [work (if-let [tmp (System/getenv "TMPDIR")] {:dir tmp} {})]
        (let [page (fs/path work "raster.html")
              profile (fs/path work "profile")
              _ (fs/write-bytes (fs/path work "mermaid.js") bundle)
              _ (fs/copy raster-script (fs/path work "raster.js"))
              _ (spit (str page) raster-page)
              browser (process/process
                       (into [chromium] (concat browserFlags [(str "--user-data-dir=" profile) "about:blank"]))
                       {:out :ignore :err :ignore
                        :extra-env (into {} (for [k ["HOME" "XDG_CACHE_HOME" "XDG_CONFIG_HOME" "XDG_DATA_HOME"]]
                                              [k (str work)]))})]
          (with-browser-retirement settings (.toHandle ^Process (:proc browser))
            (fn []
              (try
                (with-cdp settings (browser-url settings profile browser)
                  #(capture settings % (str (.toUri page)) charts))
                (catch Exception e
                  (throw (ex-info (or (ex-message e) (message settings :renderer)) (ex-data e) e))))))))
      (fail (message settings :renderer)))))
