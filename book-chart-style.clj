(ns book-chart-style
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clj-yaml.core :as yaml]
            [clojure.string :as str]))

(def ^:private default-path (fs/path (fs/parent (fs/absolutize *file*)) "book-chart-style.json"))
(def ^:private class-statement
  #"(?is)^classDef[ \t]+([\w.-]+(?:[ \t]*,[ \t]*[\w.-]+)*)(?:[ \t]+(.*?))?$")

(defn- class-definition [statement]
  (when-let [[_ names declarations] (re-matches class-statement (str/trim statement))]
    {:names (str/split names #"[ \t]*,[ \t]*")
     :properties (into #{} (map (comp str/lower-case second))
                       (re-seq #"(?:^|(?<!\\),)[ \t]*([\w-]+)[ \t]*:[ \t]*(?=[^,;\s])"
                               (or declarations "")))}))

(def ^:private required-properties #{"fill" "stroke" "color"})

(defn- complete-class? [definition]
  (every? (:properties definition) required-properties))

(def ^:private spacing-keys ["nodeSpacing" "rankSpacing" "padding" "diagramPadding"])

(defn- compact-layout? [layout]
  (and (map? layout)
       (every? (conj (set spacing-keys) "labelColumns") (keys layout))
       (every? #(contains? layout %) ["nodeSpacing" "rankSpacing" "padding"])
       (pos-int? (get layout "labelColumns"))
       (every? #(and (int? %) (not (neg? %))) (vals (select-keys layout spacing-keys)))))

(defn- sequence-layout? [layout]
  (and (map? layout)
       (= #{"width" "actorMargin"} (set (keys layout)))
       (every? pos-int? (vals layout))))

(def ^:private xy-size-keys
  #{"width" "height" "maxDimension" "attempts" "growthPercent" "labelFontSize"
    "labelPadding" "titleFontSize" "titlePadding" "tickLength" "axisLineWidth"
    "plotReservedSpacePercent" "horizontalPlotReservedSpacePercent" "verticalPlotReservedSpacePercent" "reflowLabelPadding"
    "dataLabelFontSize" "dataLabelOutline" "lineWidth" "labelGap" "categoryRotation" "pointLabelOffset" "barValueOffset" "outerPaddingPx"})

(defn- colour? [s] (and (string? s) (boolean (re-matches #"#[0-9a-fA-F]{6}" s))))

(defn- xy-palette? [palette]
  (and (map? palette) (= #{"background" "text" "series"} (set (keys palette)))
       (every? colour? (map palette ["background" "text"]))
       (let [series (get palette "series")]
         (and (vector? series) (seq series) (every? colour? series)))))

(defn- xy-style? [{:strs [light dark sizes minTextContrast minSeriesContrast] :as xy}]
  (and (map? xy)
       (= #{"light" "dark" "sizes" "minTextContrast" "minSeriesContrast"} (set (keys xy)))
       (every? xy-palette? [light dark])
       (= (count (get light "series")) (count (get dark "series")))
       (map? sizes) (= (conj xy-size-keys "fontFamily") (set (keys sizes)))
       (every? #(pos-int? (get sizes %)) xy-size-keys)
       (<= (max (get sizes "width") (get sizes "height")) (get sizes "maxDimension"))
       (every? #(< (get sizes %) 100) ["plotReservedSpacePercent" "horizontalPlotReservedSpacePercent" "verticalPlotReservedSpacePercent"])
       (<= (get sizes "categoryRotation") 90)
       (let [font (get sizes "fontFamily")]
         (and (string? font) (re-matches #"[A-Za-z0-9 ,_-]+" font)))
       (every? #(and (number? %) (< 1 % 21.01)) [minTextContrast minSeriesContrast])))

(defn xy-css
  "Theme the platform's live xychart SVG, without changing other Mermaid kinds."
  [{:strs [light dark sizes] :as style}]
  (when style
    (let [svg "svg[aria-roledescription=xychart]"
          caption ".book-xy > :is(.book-xy-title,.book-xy-axis-title)"
          px #(str (get sizes %) "px")
          swatches (fn [{:strs [background text series]}]
                     (str "{--book-xy-bg:" background ";--book-xy-fg:" text ";"
                          (apply str (map-indexed #(str "--book-xy-series-" (inc %1) ":" %2 ";") series)) "}"))
          dark-rule (fn [selector] (str selector " " svg (swatches dark)))]
      (str caption "{margin:0;max-inline-size:" (px "width")
           ";box-sizing:border-box;padding:" (px "outerPaddingPx") ";overflow-wrap:anywhere;"
           "text-align:center;font:" (px "titleFontSize") " " (get sizes "fontFamily") ";"
           "background:var(--book-xy-bg);color:var(--book-xy-fg)}"
           svg "," caption (swatches light)
           "@media(prefers-color-scheme:dark){" (dark-rule ":root:not([data-theme=light])") "}"
           (dark-rule ":root[data-theme=dark]")
           "@media(prefers-color-scheme:dark){:root:not([data-theme=light]) " caption (swatches dark) "}"
           ":root[data-theme=dark] " caption (swatches dark)
           svg "{box-sizing:border-box;overflow:visible;padding:" (px "outerPaddingPx") "}"
           svg " .background{fill:var(--book-xy-bg)!important}"
           svg " text{fill:var(--book-xy-fg)!important}"
           svg " .top-axis .title > text{text-anchor:end}"
           svg " :is(.left-axis,.bottom-axis,.top-axis,.right-axis) path{stroke:var(--book-xy-fg)!important}"
           svg " .plot > g > text," svg " .plot .labels>text{font-size:" (px "dataLabelFontSize")
           "!important;stroke:var(--book-xy-bg);stroke-width:" (px "dataLabelOutline") ";paint-order:stroke fill}"
           svg ":has(.top-axis) .plot .labels>text{text-anchor:end;translate:0 -" (px "pointLabelOffset") "}"
           svg ":has(.top-axis) .plot > [class^=bar-plot-] > text{translate:0 " (px "barValueOffset") "}"
           svg " .plot > [class^=line-plot-] > path{stroke-width:" (px "lineWidth") "!important;vector-effect:non-scaling-stroke}"
           (apply str
             (for [i (range 1 (inc (count (get light "series"))))
                   :let [series (str svg " .plot > g:nth-child(" (count (get light "series")) "n+" i ")")
                         colour (str "var(--book-xy-series-" i ")!important")]]
               (str series " > :is(rect,circle){fill:" colour ";stroke:" colour "}"
                    series " > path{stroke:" colour "}")))))))

(defn xy-measure-css [widths]
  ;; Mermaid reads CSS pixels from temporary SVG text, then distances its
  ;; axes in viewBox units. The final SVG remains proportional; it has no
  ;; temporary text. This also applies when the artifact chooses a new mount.
  (apply str
    (for [width (sort (set widths))]
      (str "svg[viewBox^=\"0 0 " width " \"]:has(>.mermaid-tmp-group text)"
           "{width:" width "px!important;max-width:none!important}"))))

(defn- witness-style? [{:strs [widths height tolerancePx readableMinPx] :as witness}]
  (and (map? witness) (= (set (keys witness)) #{"widths" "height" "tolerancePx" "readableMinPx"})
       (vector? widths) (seq widths) (every? pos-int? widths)
       (pos-int? height) (number? tolerancePx) (<= 0 tolerancePx)
       (number? readableMinPx) (pos? readableMinPx)))

(defn read-style
  "Read the page palette, look, and compact flowchart layout from the supplied JSON file."
  [path]
  (let [path (str (or path default-path))
        style (try (json/parse-string-strict (slurp path :encoding "UTF-8"))
                   (catch Exception e (throw (ex-info "mermaid-style-unavailable" {:path path} e))))
        classes (get style "classDefs" [])
        look (get style "look")
        fallback (when (not= path (str default-path))
                   (delay (read-style nil)))
        setting (fn [key field]
                  (if (and (map? style) (contains? style key))
                    (get style key)
                    (when fallback (get @fallback field))))
        xy (setting "xyChart" :xy-chart)
        witness (setting "labelWitness" :label-witness)
        layout (get style "flowchartLayout")
        sequence-layout (setting "sequenceLayout" :sequence-layout)
        definitions (when (and (vector? classes) (every? string? classes))
                      (mapv #(let [line (str/replace % #";[ \t]*$" "")]
                               (when-not (re-find #"[\r\n;]" line) (class-definition line)))
                            classes))
        names (vec (mapcat :names definitions))]
    (when-not (and (map? style) (every? #{"classDefs" "look" "flowchartLayout" "sequenceLayout" "xyChart" "labelWitness"} (keys style))
                   definitions (every? #(and % (complete-class? %)) definitions)
                   (= (count names) (count (distinct names)))
                   (or (nil? look) (#{"classic" "neo" "handDrawn"} look))
                   (or (nil? layout) (compact-layout? layout))
                   (sequence-layout? sequence-layout)
                   (or (not (contains? style "xyChart")) (xy-style? xy))
                   (witness-style? witness))
      (throw (ex-info "invalid-mermaid-style" {:path path})))
    {:class-defs classes :look look :flowchart-layout layout :sequence-layout sequence-layout
     :xy-chart xy :label-witness witness}))

(defn- front-matter [source]
  (let [lines (str/split source #"\n" -1)
        open (count (take-while str/blank? lines))
        close (when (= "---" (some-> (get lines open) str/trimr))
                (first (filter #(= "---" (str/trimr (lines %))) (range (inc open) (count lines)))))]
    (if close
      (let [fields (subvec lines (inc open) close)
            parsed (try (yaml/parse-string (str/join "\n" fields)
                                          :keywords false :allow-duplicate-keys false)
                        (catch Exception _ ::invalid))]
        {:lines lines :open open :close close :fields fields :parsed parsed
         :body (str/join "\n" (subvec lines (inc close)))})
      {:lines lines :body source})))

(def ^:private quoted-token #"(?:\"(?:\\.|[^\"\\])*\"|\x60[^\x60]*\x60)")

(defn- mask-quotes [text]
  (str/replace text quoted-token #(str/replace % #"[^\n]" " ")))

(def ^:private state-kinds #{"stateDiagram" "stateDiagram-v2"})
(def ^:private class-diagram-kinds #{"classDiagram" "classDiagram-v2"})
(def ^:private end-state-note #"(?im)^[ \t]*end[ \t]+note[ \t]*(?:;[ \t]*)?(?:\n|\z)")

(defn- authored-style-statement [kind statement]
  (let [pattern (if (or (state-kinds kind) (= "erDiagram" kind))
                  #"(?i)^(classDef|style|linkStyle)\h+(?=[\p{L}\p{N}_$.-])"
                  #"^(classDef|style|linkStyle)\h+(?=[\p{L}\p{N}_$.-])")]
    (when-let [[_ command] (re-find pattern statement)]
      (case (str/lower-case command)
        "classdef" "mermaid-class-def-forbidden"
        "style" "mermaid-style-forbidden"
        "linkstyle" "mermaid-link-style-forbidden"))))

(defn- statements
  "Scan Mermaid statements without opening a statement inside a label, shape
  or regular comment. Keep directive tokens distinct from comments, and scan
  composite state bodies as code rather than as braced text."
  [body kind]
  (let [n (count body)
        state? (state-kinds kind)
        colon-labels? (or state? (class-diagram-kinds kind))
        token #(subs body %1 %2)
        flush (fn [out a z]
                (let [s (str/trim (token a z))]
                  (if (str/blank? s) out (conj out s))))]
    (loop [i 0 start 0 quote nil close [] out []]
      (if (= i n)
        (flush out start i)
        (let [c (.charAt ^String body i)
              next-index (inc i)]
          (cond
            quote
            (cond
              (and (= c \\) (< next-index n)) (recur (+ i 2) start quote close out)
              (= c quote) (recur next-index start nil close out)
              :else (recur next-index start quote close out))

            (#{\" \u0060} c)
            (recur next-index start c close out)

            (and (empty? close) (= c \%) (= \% (get body next-index)))
            (if (= \{ (get body (+ i 2)))
              (if-let [end (str/index-of body "}%%" (+ i 3))]
                (let [end (+ end 3)]
                  (recur end end nil [] (conj (flush out start i) (token i end))))
                (flush out start n))
              (let [end (or (str/index-of body "\n" next-index) n)]
                (recur end end nil [] (flush out start i))))

            (and (empty? close) (#{\newline \;} c))
            (if (and state? (= c \newline)
                     (re-matches #"(?i)note[ \t]+(?:left|right)[ \t]+of[ \t]+(?:\S+|\"[^\"]+\")[ \t]*"
                                 (str/trim (token start i))))
              (let [matcher (re-matcher end-state-note body)
                    end (if (.find matcher next-index) (.end matcher) n)]
                (recur end end nil [] out))
              (recur next-index next-index nil [] (flush out start i)))

            ;; State descriptions, transition labels and class members can be
            ;; raw text to end of line, with unmatched quotes or brackets.
            (and colon-labels? (empty? close) (= c \:) (not= \: (get body next-index))
                 (not= \: (get body (dec i)))
                 (not (authored-style-statement kind (str/trim (token start i)))))
            (let [end (or (str/index-of body "\n" i) n)]
              (recur end end nil [] (flush out start end)))

            (and state? (empty? close)
                 (or (= c \})
                     (and (= c \{) (re-find #"(?i)^state[ \t]+\S" (str/trim (token start i))))))
            (recur next-index next-index nil [] (flush out start i))

            (= c (peek close))
            (recur next-index start nil (pop close) out)

            (and (#{\[ \( \{} c)
                 (not (and (= "erDiagram" kind) (= c \{)
                           (re-find #"(?:--|\.\.)[o|]$" (token start i)))))
            (recur next-index start nil (conj close ({\[ \] \( \) \{ \}} c)) out)

            :else (recur next-index start nil close out)))))))

(defn- diagram-kind [statements]
  (some->> statements
           (remove #(str/starts-with? % "%%"))
           first
           (re-find #"^([a-zA-Z][\w-]*)\b")
           second))

;; Independently checked in the pinned grammar and renderer.
(def ^:private class-kinds #{"flowchart" "graph" "stateDiagram" "stateDiagram-v2"
                            "classDiagram" "classDiagram-v2" "block" "block-beta" "erDiagram"})
(def ^:private look-kinds (disj class-kinds "block" "block-beta"))

(defn- colour-variable? [key]
  (and (not (re-find #"(?i)(size|width|opacity|family|weight|spacing|padding|height|radius)$" key))
       (boolean (re-find #"(?i)(colo[u]?r|background|bkg|fill|stroke|border|palette|contrast|^pie[0-9]+$|^cscale|^git[0-9]+$)" key))))

(defn- colour-variables [variables]
  (for [[key value] (when (map? variables) variables)
        property (if (map? value) (colour-variables value) [(str key)])
        :when (or (map? value) (colour-variable? property))]
    property))

(defn- icon-node? [statement]
  (let [matcher (re-matcher #"@\{[^{}]*\}" (mask-quotes statement))]
    (boolean
     (loop []
       (when (.find matcher)
         (let [raw (subs statement (inc (.start matcher)) (.end matcher))
               props (try (yaml/parse-string raw :keywords false)
                          (catch Exception _ nil))]
           (or (and (map? props) (or (contains? props "icon") (= "icon" (get props "shape"))))
               (recur))))))))

(defn- config-line? [line]
  (re-find #"^(?:config|\"config\"|'config')[ \t]*:" line))

(defn- append-config [{:keys [lines open close fields parsed]} entries]
  (let [indented (fn [indent] (map #(str indent %) entries))]
    (cond
      (nil? close)
      (into (vec (concat ["---" "config:"] (indented "  ") ["---"])) lines)

      (= ::invalid parsed) nil

      (not (and (map? parsed) (contains? parsed "config")))
      (into (into (conj (subvec lines 0 (inc open)) "config:") (indented "  "))
            (subvec lines (inc open)))

      :else
      (when-let [offset (first (keep-indexed #(when (config-line? %2) %1) fields))]
        (let [at (+ (inc open) offset)
              line (get lines at)
              flow (re-find #"^((?:config|\"config\"|'config')[ \t]*:[ \t]*\{)(.*)$" line)]
          (cond
            flow (let [[_ prefix remainder] flow
                       next-token (first (str/triml (str/join "\n" (cons remainder (subvec lines (inc at) close)))))]
                   (assoc lines at (str prefix (str/join ", " entries) (when-not (= \} next-token) ", ") remainder)))
            (and (map? (get parsed "config"))
                 (re-matches #"^(?:config|\"config\"|'config')[ \t]*:[ \t]*(?:#.*)?$" line))
            (let [indent (or (some->> (subvec lines (inc at) close)
                                     (remove str/blank?)
                                     (remove #(str/starts-with? (str/triml %) "#"))
                                     first
                                     (re-find #"^[ \t]+")) "  ")]
              (into (into (subvec lines 0 (inc at)) (indented indent))
                    (subvec lines (inc at))))
            :else nil))))))

(defn- xy-kind? [kind] (#{"xychart" "xychart-beta"} kind))

(def ^:private flowchart-kinds #{"flowchart" "graph"})

(def ^:private flowchart-prose
  ;; A bracket-quoted node label or a quoted edge label containing plain prose.
  ;; Keep syntax examples, formatting, comments and other quoted tokens intact.
  (re-pattern (str "%%[^\\n]*|"
                   "((?:\\[\\h*|--\\h+)\")([\\p{L}\\p{M}\\p{N}.,:!?'’–— -]+)(\"(?=\\h*(?:\\]|--[>xo-])))|"
                   quoted-token)))

(defn- wrap-flowchart-labels [body columns]
  (str/replace body flowchart-prose
               (fn [[original prefix label suffix]]
                 (if (and label (= label (str/trim label)) (not (str/includes? label "  ")))
                   (let [lines (reduce (fn [lines word]
                                         (if-let [line (peek lines)]
                                           (if (<= (+ (count line) 1 (count word)) columns)
                                             (conj (pop lines) (str line " " word))
                                             (conj lines word))
                                           [word]))
                                       [] (str/split label #" "))]
                     (str prefix (str/join "<br/>" lines) suffix))
                   original))))

(defn prepare-chart
  "Apply the page style only to a chart with no forbidden authored settings."
  [style source]
  (let [{:keys [parsed body] :as front} (front-matter source)
        kind (diagram-kind (statements body nil))
        code (statements body kind)
        config (if (map? parsed) (get parsed "config") nil)
        settings-sources (filter map? [(when (map? parsed) (dissoc parsed "config")) config])
        settings (apply merge {} settings-sources)
        look (:look style)
        colours (sort (set (mapcat #(colour-variables (get % "themeVariables")) settings-sources)))
        findings (vec
                  (concat
                   (when (contains? settings "theme") [{:reason "mermaid-theme-forbidden"}])
                   (when (contains? settings "themeCSS") [{:reason "mermaid-theme-css-forbidden"}])
                   (when (or (= "flowchart-elk" kind)
                             (some #(or (= "elk" (get % "layout"))
                                        (= "elk" (get-in % ["flowchart" "defaultRenderer"]))) settings-sources))
                     [{:reason "mermaid-elk-layout-forbidden"}])
                   (map #(hash-map :reason "mermaid-theme-colour-forbidden" :setting %) colours)
                   (when (some #(re-find #"(?i)^%%\{[ \t\r\n]*(?:init|initialize)\b" %) code)
                     [{:reason "mermaid-init-forbidden"}])
                   (when (or (and (flowchart-kinds kind) (some icon-node? code))
                             (and (= "mindmap" kind) (some #(re-find #"^::icon\s*\(" %) code))
                             (and (= "architecture-beta" kind) (some #(re-find #"^(?:service|group)\s+[\w-]+\s*\([^)]*\)" %) code)))
                     [{:reason "mermaid-icon-forbidden"}])
                   (when (and (flowchart-kinds kind) (some #(re-find #"(?<![\w:])fa:fa-[\w-]+" %) code))
                     [{:reason "mermaid-font-awesome-forbidden"}])
                   (when (and (flowchart-kinds kind) (some #(re-find #"(?i)^click\s+\S+\s+call\s+" (mask-quotes %)) code))
                     [{:reason "mermaid-click-call-forbidden"}])
                   (when (or (class-kinds kind) (= "flowchart-elk" kind))
                     (map #(hash-map :reason %)
                          (distinct (keep #(authored-style-statement kind %) code))))
                   (when (contains? settings "look")
                     [{:reason "mermaid-look-forbidden" :authored-look (get settings "look")}])))
        add-look? (and look (look-kinds kind))
        layout (:flowchart-layout style)
        wrapped (when (and layout (empty? findings) (flowchart-kinds kind))
                  (wrap-flowchart-labels body (get layout "labelColumns")))
        compact? (and wrapped (not= wrapped body))
        add-layout? (and compact? (not (contains? settings "flowchart")))
        sequence-layout (when (and (= "sequenceDiagram" kind) (not (contains? settings "sequence")))
                          (:sequence-layout style))
        entries (cond-> []
                  add-look? (conj (str "look: " look))
                  add-layout? (conj (str "flowchart: " (json/generate-string (select-keys layout spacing-keys))))
                  sequence-layout (conj (str "sequence: " (json/generate-string sequence-layout))))
        front (if compact?
                (update front :lines #(into (if-let [close (:close front)] (subvec % 0 (inc close)) [])
                                            (str/split wrapped #"\n" -1)))
                front)
        styled-lines (when (empty? findings)
                       (if (seq entries) (append-config front entries) (:lines front)))
        add-classes? (and (class-kinds kind) (seq (:class-defs style)))
        title (get parsed "title")]
    (assoc
     (cond
       (= ::invalid parsed) {:source source :findings [{:reason "invalid-mermaid-front-matter"}]}
       (seq findings) {:source source :findings findings}
       (and add-look? (nil? styled-lines)) {:source source :findings [{:reason "mermaid-look-injection-unavailable"}]}
       :else {:source (cond-> (if styled-lines (str/join "\n" styled-lines) source)
                        add-classes? (str "\n" (str/join "\n" (:class-defs style))))
              :findings []})
     :kind kind :title (when (string? title) title)
     :xy-input (when (and (:xy-chart style) (xy-kind? kind)
                          (not= ::invalid parsed) (empty? findings))
                 {:front (or parsed {}) :body body}))))
