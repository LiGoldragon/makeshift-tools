(ns book-mermaid
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json])
  (:import (java.security MessageDigest)
           (java.util Base64)))

;; Byte-identical to the artifact platform's Mermaid 11.16.1 bundle.
(def ^:private bundle-sha256 "GDJ773DZb7UF/nKH2fanNi6/B/9ldt36/7Ggbz4aKVQ=")
(def ^:private deadline-ms 45000)

(defn- fingerprint [bytes]
  (.encodeToString (Base64/getEncoder)
                   (.digest (MessageDigest/getInstance "SHA-256") bytes)))

(defn- charset64 [s]
  (.encodeToString (Base64/getEncoder) (.getBytes ^String s "UTF-8")))

(defn- parser-page [charts]
  (str "<!doctype html><meta charset=\"utf-8\">"
       "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; script-src file: 'unsafe-inline'; style-src 'unsafe-inline'\">"
       "<body><pre id=\"book-result\"></pre><script src=\"mermaid.js\"></script><script>"
       "(async () => { const out = document.getElementById('book-result');"
       "try { mermaid.initialize({startOnLoad:false, securityLevel:'strict'});"
       "if (!(await mermaid.parse('flowchart TB\\nA --> B'))) throw new Error('Parser bootstrap failed');"
       "const decoder = new TextDecoder('utf-8', {fatal:true});"
       "const results = [];"
       "for (const b64 of " (json/generate-string (mapv charset64 charts)) ") {"
       " const source = decoder.decode(Uint8Array.from(atob(b64), c=>c.charCodeAt(0)));"
       " try { if (await mermaid.parse(source)) results.push(null); else results.push('No diagram parsed'); }"
       " catch(e) { results.push(String(e?.message ?? e).slice(0, 512)); }"
       "}"
       "out.textContent = JSON.stringify(results); out.dataset.status = 'ok';"
       "} catch (_) { out.dataset.status = 'unavailable'; }"
       "})();</script></body>"))

(defn- run-page [chromium verified-bytes page]
  (let [work (fs/create-temp-dir (cond-> {:prefix "book-mermaid-"}
                                    (System/getenv "TMPDIR")
                                    (assoc :dir (System/getenv "TMPDIR"))))]
    (try
      (let [html (fs/path work "parse.html")
            _ (fs/write-bytes (fs/path work "mermaid.js") verified-bytes)
            _ (spit (str html) page :encoding "UTF-8")
            env (into {} (map (fn [k] [k (str work)]))
                      ["XDG_CACHE_HOME" "XDG_CONFIG_HOME" "XDG_DATA_HOME"])
            p (process/process
               [chromium "--headless=new" "--no-sandbox" "--disable-gpu"
                "--disable-dev-shm-usage" "--no-first-run" "--no-default-browser-check"
                "--disable-background-networking" "--disable-component-update" "--disable-extensions" "--disable-sync"
                "--host-resolver-rules=MAP * ~NOTFOUND"
                (str "--user-data-dir=" (fs/path work "profile"))
                "--virtual-time-budget=15000" "--dump-dom" (str (.toUri html))]
               {:out :string :err :string :extra-env env})
            result (try (deref p deadline-ms ::timeout)
                        (finally (process/destroy-tree p)))]
        (when (and (not= result ::timeout) (zero? (:exit result)))
          (when-let [node (.selectFirst (org.jsoup.Jsoup/parse (:out result))
                                       "#book-result[data-status=ok]")]
            (json/parse-string-strict (.wholeText node) true))))
      (finally (fs/delete-tree work)))))

(defn- run-pinned-page [page]
  (let [bundle (System/getenv "BOOK_MERMAID_BUNDLE")
        chromium (System/getenv "BOOK_MERMAID_CHROMIUM")]
    (when (and bundle chromium (fs/regular-file? bundle)
               (fs/absolute? chromium) (fs/executable? chromium))
      (let [bytes (fs/read-all-bytes bundle)]
        (when (= bundle-sha256 (fingerprint bytes))
          (run-page chromium bytes page))))))

(def ^:private assets-dir (fs/parent (fs/absolutize *file*)))

(defn- run-browser-script [asset function input fault]
  (try
    (or
     (run-pinned-page
      (str "<!doctype html><meta charset=\"utf-8\">"
           "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; script-src file: 'unsafe-inline'; style-src 'unsafe-inline'\">"
           "<body><pre id=\"book-result\"></pre><script src=\"mermaid.js\"></script><script>"
           (slurp (str (fs/path assets-dir asset)) :encoding "UTF-8")
           "\n(async () => {const out = document.getElementById('book-result'); try {"
           "const input = JSON.parse(new TextDecoder('utf-8', {fatal:true}).decode(Uint8Array.from(atob('"
           (charset64 (json/generate-string input))
           "'), c => c.charCodeAt(0))));"
           "out.textContent = JSON.stringify(await " function "(input));"
           "} catch (error) {out.textContent = JSON.stringify({fault:" (json/generate-string fault) ","
           "detail:String(error?.message ?? error).slice(0,512)});}"
           "out.dataset.status = 'ok';})();</script></body>"))
     {:fault fault})
    (catch Exception _ {:fault fault})))

(defn fit-xychart [xy-input style css]
  (run-browser-script "book-xy-chart-fit.js" "bookFitXY"
                      (assoc xy-input :style style :css css) "mermaid-xychart-render"))

(defn observe-drawn-charts
  "Render the finished page at the configured widths, and measure each full label."
  ([html settings] (observe-drawn-charts html settings nil))
  ([html settings authored]
   (run-browser-script "book-chart-witness.js" "bookChartWitness"
                       {:html html :settings settings :authored authored}
                       "mermaid-label-check-unavailable")))

(defn check-charts
  "Check a batch of authored sources with the actual pinned Mermaid grammar.
  An unavailable parser is distinct from a chart rejected by a working parser."
  [charts]
  (if (empty? charts)
    []
    (let [results (try (run-pinned-page (parser-page charts)) (catch Exception _ nil))]
      (if (and (vector? results) (= (count charts) (count results))
               (every? #(or (nil? %) (string? %)) results))
        (into [] (keep-indexed (fn [i reason]
                                 (when reason {:chart (inc i) :reason "invalid-mermaid-chart"
                                               :detail reason}))) results)
        [{:reason "mermaid-parser-unavailable"}]))))
