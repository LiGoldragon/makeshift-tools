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

(def picture-style "display:block;max-inline-size:100%;block-size:auto")

(defn source-digest [source]
  (apply str (map #(format "%02x" (bit-and 255 %))
                  (.digest (MessageDigest/getInstance "SHA-256") (.getBytes ^String source "UTF-8")))))

(defn pinned-runtime
  "Resolve the same exact browser and Mermaid bytes for parsing and for drawing."
  []
  (let [bundle (System/getenv "BOOK_MERMAID_BUNDLE")
        chromium (System/getenv "BOOK_MERMAID_CHROMIUM")]
    (when (and bundle chromium (fs/regular-file? bundle)
               (fs/absolute? chromium) (fs/executable? chromium))
      (let [bytes (fs/read-all-bytes bundle)]
        (when (= bundle-sha256 (fingerprint bytes))
          {:chromium chromium :bundle bytes})))))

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

(defn- parse-batch [chromium verified-bytes charts]
  (let [work (fs/create-temp-dir (cond-> {:prefix "book-mermaid-"}
                                    (System/getenv "TMPDIR")
                                    (assoc :dir (System/getenv "TMPDIR"))))]
    (try
      (let [html (fs/path work "parse.html")
            _ (fs/write-bytes (fs/path work "mermaid.js") verified-bytes)
            _ (spit (str html) (parser-page charts) :encoding "UTF-8")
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
            (let [results (json/parse-string-strict (.wholeText node))]
              (when (and (vector? results) (= (count charts) (count results))
                         (every? #(or (nil? %) (string? %)) results))
                results)))))
      (finally (fs/delete-tree work)))))

(defn check-charts
  "Check a batch of authored sources with the actual pinned Mermaid grammar.
  An unavailable parser is distinct from a chart rejected by a working parser."
  [charts]
  (if (empty? charts)
    []
    (let [results (try
                    (when-let [{:keys [chromium bundle]} (pinned-runtime)]
                      (parse-batch chromium bundle charts))
                    (catch Exception _ nil))]
      (if results
        (into [] (keep-indexed (fn [i reason]
                                 (when reason {:chart (inc i) :reason "invalid-mermaid-chart"
                                               :detail reason}))) results)
        [{:reason "mermaid-parser-unavailable"}]))))
