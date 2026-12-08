(require '[babashka.fs :as fs] '[babashka.process :as process] '[cheshire.core :as json])
(import '(java.io DataInputStream) '(java.security MessageDigest) '(java.util Base64))

(def home (fs/parent (fs/absolutize *file*)))
(load-file (str (fs/path home "cdp.clj")))

(defn sha [path]
  (apply str (map #(format "%02x" (bit-and 255 %)) (.digest (MessageDigest/getInstance "SHA-256") (fs/read-all-bytes path)))))

(defn insist [condition message]
  (when-not condition (throw (ex-info message {}))))

(defn file-url [path]
  (str (.toUri (fs/absolutize path))))

(defn layout [request session]
  (select-keys (request "Page.getLayoutMetrics" {} session) ["cssContentSize" "cssLayoutViewport"]))

(defn whole-pixels [size]
  (insist (and (number? size) (< 0 (double size) Double/POSITIVE_INFINITY)) "Invalid rendered capture dimension")
  (long (Math/ceil (double size))))

(defn png-size [path]
  (with-open [input (DataInputStream. (java.io.FileInputStream. (str path)))]
    (insist (and (= 0x89504E47 (bit-and 0xFFFFFFFF (.readInt input)))
                 (= 0x0D0A1A0A (.readInt input))
                 (= 13 (.readInt input))
                 (= 0x49484452 (.readInt input)))
            "Browser capture is not a PNG with an IHDR")
    [(.readInt input) (.readInt input)]))

(defn write-png! [request session path width top height]
  (let [clip {"x" 0 "y" top "width" width "height" height "scale" 1}
        response (request "Page.captureScreenshot" {"format" "png" "captureBeyondViewport" true "clip" clip} session)]
    (with-open [out (java.io.FileOutputStream. (str path))]
      (.write out (.decode (Base64/getDecoder) ^String (get response "data"))))
    (insist (= [width height] (png-size path)) "Browser capture does not cover its requested pixel dimensions")))

(defn capture [request session output stem max-width max-height max-pixels]
  (let [before (layout request session)
        {x "x" y "y" w "width" h "height"} (before "cssContentSize")
        width (whole-pixels w)
        height (whole-pixels h)
        part-height (min max-height (quot max-pixels width))
        multi? (> height part-height)]
    (insist (and (zero? x) (zero? y)) "Rendered page does not start at the capture origin")
    (insist (and (<= width max-width) (pos? part-height)) "Rendered width exceeds configured capture dimensions")
    (let [parts (mapv (fn [index start]
                        (let [end (min height (+ start part-height))
                              order (inc index)
                              path (fs/path output (str stem (when multi? (format "-part-%04d" order)) ".png"))]
                          (write-png! request session path width start (- end start))
                          (insist (= before (layout request session)) "Page layout changed during capture")
                          {"order" order "start_y" start "end_y_exclusive" end
                           "width" width "height" (- end start)
                           "png" (str path) "png_sha256" (sha path)}))
                      (range) (range 0 height part-height))]
      (cond-> {"capture_width" width "capture_height" height
               "layout_viewport" (before "cssLayoutViewport")
               "parts" parts}
        (not multi?) (merge (select-keys (first parts) ["png" "png_sha256"]))))))

(defn observation-expression [bundle mount?]
  (str "(async () => {const report = await ("
       (slurp (str (fs/path home "inspect.js"))) ")("
       (json/generate-string (file-url bundle)) "," (if mount? "true" "false") ");"
       "try {report.page_text = (" (slurp (str (fs/path home "page-text.js"))) ")();}"
       "catch (error) {report.page_text = {error: String(error)};} return report;})()"))

(defn comparison-report [source source-hash html-hash cmark captures]
  (let [captures (mapv #(select-keys % ["viewport" "theme" "page_text" "chart_mount_problem" "capture_problem"]) captures)
        request {"source" source "expected_source_sha256" source-hash "html_sha256" html-hash
                 "cmark" cmark "captures" captures}]
    (try
      (let [{:keys [exit out]} (process/shell {:continue true :in (json/generate-string request)
                                                :out :string :err :string}
                                               "python3" (str (fs/path home "book-preview-text.py")))]
        (insist (zero? exit) "Comparison program did not complete")
        (let [report (json/parse-string out)]
          (insist (and (string? (get report "status")) (= html-hash (get report "html_sha256"))
                       (= (count captures) (count (get report "captures"))))
                  "Comparison program returned no view coverage")
          report))
      (catch Exception error
        (let [reason (ex-message error)]
          {"status" "unavailable" "reason" reason "source" source "source_sha256" nil
           "expected_source_sha256" source-hash "html_sha256" html-hash
           "captures" (mapv #(merge (select-keys % ["viewport" "theme"])
                                    {"status" "unavailable" "compared" [] "excluded" [reason] "differences" []})
                            captures)})))))

(let [[html expected-hash output mode source source-hash & extra] *command-line-args*
      {:strs [carrier builder browser bundle bundle_sha256 viewports themes page_scale_probe
              max_capture_width max_capture_height max_capture_pixels hide_scrollbars_for_capture cmark]}
      (json/parse-string (slurp (System/getenv "BOOK_PREVIEW_CONFIGURATION")))
      preview-version (clojure.string/trim (slurp (str (fs/path home "VERSION"))))
      html (fs/real-path html)
      output (fs/absolutize output)
      source (when source (str (fs/absolutize source)))
      mount? (= mode "local-mermaid-preview")
      expression (observation-expression bundle mount?)]
  (insist (and (empty? extra) (contains? #{"unchanged" "local-mermaid-preview"} mode))
          "Expected HTML HTML_SHA256 NEW_OUTPUT unchanged|local-mermaid-preview SOURCE SOURCE_SHA256")
  (insist (and (fs/regular-file? html) (= expected-hash (sha html))) "Exact input hash mismatch")
  (insist (= bundle_sha256 (sha bundle)) "Pinned Mermaid SHA-256 mismatch")
  (insist (= builder (clojure.string/trim (:out (process/shell {:out :string} (str carrier "/bin/book-build") "--version"))))
          "Pinned serving builder changed")
  (insist (every? pos-int? [max_capture_width max_capture_height max_capture_pixels]) "Invalid configured capture limits")
  (fs/create-dir output)
  (let [views (vec (for [{:strs [name width height mobile]} viewports, theme themes]
                     {"viewport" name "configured_width" width "configured_height" height
                      "theme" theme "mobile" mobile}))
        records (try
                  (cdp/with-page browser
                    (fn [request session events]
                      ;; Chromium's beyond-viewport screenshot hides desktop scrollbars.
                      ;; Establish the same layout before measuring or capturing any part.
                      (request "Emulation.setScrollbarsHidden" {"hidden" hide_scrollbars_for_capture} session)
                      (request "Network.enable" {} session)
                      (request "Network.setBlockedURLs" {"urls" ["http://*" "https://*"]} session)
                      (request "Page.addScriptToEvaluateOnNewDocument"
                               {"source" (slurp (str (fs/path home "capture-errors.js")))} session)
                      (mapv
                       (fn [{:strs [viewport configured_width configured_height theme mobile] :as view}]
                         (let [view (dissoc view "mobile")
                               observed (volatile! nil)]
                           (try
                             (request "Emulation.setDeviceMetricsOverride"
                                      {"width" configured_width "height" configured_height
                                       "deviceScaleFactor" 1 "mobile" mobile} session)
                             (request "Emulation.setPageScaleFactor" {"pageScaleFactor" 1} session)
                             (request "Emulation.setEmulatedMedia"
                                      {"features" [{"name" "prefers-color-scheme" "value" theme}]} session)
                             (cdp/navigate request session events (file-url html))
                             (let [report (vreset! observed (cdp/evaluate request session expression))
                                   captured (capture request session output (str viewport "-" theme)
                                                     max_capture_width max_capture_height max_capture_pixels)]
                               (merge view report captured
                                      {"detail_at_phone_scale" (when (and mobile (seq (get report "charts")))
                                                                 (do (request "Emulation.setPageScaleFactor"
                                                                              {"pageScaleFactor" page_scale_probe} session)
                                                                     (cdp/evaluate request session "window.visualViewport.scale")))}))
                             (catch Exception error
                               (merge view @observed {"capture_problem" (ex-message error)})))))
                       views)))
                  (catch Exception error
                    (mapv #(assoc (dissoc % "mobile") "capture_problem" (ex-message error)) views)))]
    (insist (= expected-hash (sha html)) "Input changed during preview")
    (let [report (comparison-report source source-hash expected-hash cmark records)
          report-path (str (fs/path output "text-differences.json"))
          receipt-path (str (fs/path output "receipt.json"))]
      (spit report-path (json/generate-string report {:pretty true}))
      (spit receipt-path
            (json/generate-string {"input" (str html) "html_sha256" expected-hash "mode" mode
                                   "preview_version" preview-version
                                   "capture_limits" {"width" max_capture_width "height" max_capture_height "pixels" max_capture_pixels}
                                   "scrollbars_hidden_before_measurement" hide_scrollbars_for_capture
                                   "carrier_reference" carrier "builder_reference" builder
                                   "text_comparison" (assoc (select-keys report ["status" "source" "expected_source_sha256"
                                                                               "source_sha256" "source_hash_kind" "source_mode"])
                                                            "report" report-path)
                                   "captures" records} {:pretty true}))
      (println receipt-path)
      (when (some #(get % "capture_problem") records)
        (binding [*out* *err*] (println "Preview capture unavailable; see" receipt-path))
        (System/exit 1)))))
