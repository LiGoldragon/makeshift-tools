(ns book-mermaid-parser-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]))

(def tools-dir (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str (fs/path tools-dir "book-build.clj")))

(defn reasons [findings] (mapv :reason findings))
(defn chart-page [charts]
  (str "---\ntype: Plain\n---\n\n# Chart witnesses\n\n"
       (str/join "\n\n" (for [src charts] (str "~~~mermaid\n" src "\n~~~"))) "\n"))

(defn checker [file opts & extra]
  (apply process/shell (merge {:continue true :out :string :err :string} opts)
         "bb" (str (fs/path tools-dir "book-check.clj")) (str file) extra))

(deftest exact-grammar-syntax-and-parser-failure-are-distinct
  (is (= [] (book-mermaid/check-charts [])))
  (is (= [{:chart 2 :reason "invalid-mermaid-chart"}]
         (mapv #(select-keys % [:chart :reason])
               (book-mermaid/check-charts ["flowchart LR\nA --> B"
                                           "flowchart TB\nA[unterminated"
                                           "sequenceDiagram\nAlice->>Bob: Hello"
                                           "pie\n\"One\" : 1"]))))
  ;; These are authored chart grammars, not a flowchart approximation.
  (is (= [2 4]
         (mapv :chart
               (book-mermaid/check-charts ["sequenceDiagram\nAlice->>Bob: Hello"
                                           "sequenceDiagram\nAlice->>Bob: Hello\nclassDef kind fill:#eee,stroke:#999,color:#111"
                                           "pie\n\"One\" : 1"
                                           "pie\n\"One\" : 1\nclassDef kind fill:#eee,stroke:#999,color:#111"])))))

(deftest style-refusals-are-actual-chart-settings-and-statements
  (let [style (book-chart-style/read-style nil)
        prepare #(book-chart-style/prepare-chart style %)
        flow "flowchart TB\nA --> B"
        setting #(str "---\nconfig:\n  " % "\n---\n" flow)]
    (doseq [[source reason]
            [[(setting "theme: neutral") "mermaid-theme-forbidden"]
             [(setting "themeCSS: '.node { fill: red }'") "mermaid-theme-css-forbidden"]
             [(setting "layout: elk") "mermaid-elk-layout-forbidden"]
             ["flowchart-elk TB\nA --> B" "mermaid-elk-layout-forbidden"]
             [(setting "themeVariables: {fontSize: '14px', fontColor: red}") "mermaid-theme-colour-forbidden"]
             [(setting "themeVariables: {pie1: '#123456'}") "mermaid-theme-colour-forbidden"]
             [(str "%%{init: {'theme':'forest'}}%%\n" flow) "mermaid-init-forbidden"]
             [(str flow "\nA@{ icon: \"logos:openai\", label: \"Service\" }") "mermaid-icon-forbidden"]
             [(str flow "\nA[fa:fa-twitter]") "mermaid-font-awesome-forbidden"]
             [(str flow "\nclick A call callback()") "mermaid-click-call-forbidden"]
             [(str flow "; classDef temporary fill:#eee,stroke:#111") "mermaid-class-def-forbidden"]
             [(str flow "\nclassDef temporary fill:#eee,stroke:#111,color:#222") "mermaid-class-def-forbidden"]
             [(str flow "; style A fill:#eee") "mermaid-style-forbidden"]
             [(str flow "\nlinkStyle 0 stroke:#111") "mermaid-link-style-forbidden"]
             [(setting "look: classic") "mermaid-look-forbidden"]
             [(str "---\nlook: neo\n---\n" flow) "mermaid-look-forbidden"]]]
      (let [{:keys [source findings]} (prepare source)]
        (is (some #{reason} (reasons findings)) (pr-str [reason source]))))
    (let [labels (str "---\ntitle: 'theme: is a word here'\nconfig:\n"
                      "  themeVariables:\n    fontFamily: 'Red and blue'\n    fontSize: 18px\n---\n"
                      "flowchart TB\n%% style A fill:red\n"
                      "A[\"classDef x; click A call demo(); icon: example; fa: is a word\"] --> B\n"
                      "B[\"first line\nlinkStyle 0 stroke:red\nlook: neo\nlast line\"]")
          {:keys [source findings]} (prepare labels)]
      (is (= [] findings))
      (is (str/starts-with? source labels))
      (is (= [] (book-mermaid/check-charts [labels source]))))))

(deftest style-statements-are-detected-in-their-grammar-not-in-labels
  (let [style (book-chart-style/read-style nil)
        prepare #(book-chart-style/prepare-chart style %)
        state (str "stateDiagram-v2\nstate \"Outer frame\" as Outer {\n[*] --> A\n"
                   "note right of A\nstyle A fill:red\nclassDef kind fill:red\nend note\n"
                   "A : a description with an unmatched [ and \"\n")
        state-label (str state "}\n")
        state-style (str state "STYLE A fill:#eee\n}\n")
        nested-class (str state "state Inner {\n[*] --> B\nclassDef fresh fill:#eee,stroke:#111,color:#222\n}\n}\n")
        class-style (str "classDiagram\nclass A\nA \"1\" --> \"many\" B : relation with an unmatched [\n"
                         "A : a description with an unmatched [\nstyle A fill:#eee")
        er-style "erDiagram\nA ||--o{ B : \"style B fill:red\"\nSTYLE A fill:#eee"
        block-style "block\nA[\"style A fill:red\"]\nstyle A fill:#eee"
        mindmap "mindmap\nroot\n  style A fill:#eee"]
    (is (= [] (book-mermaid/check-charts [state-label state-style nested-class class-style er-style block-style mindmap])))
    (is (= [] (:findings (prepare state-label))))
    (is (= mindmap (:source (prepare mindmap))))
    (is (= [] (:findings (prepare mindmap))))
    (doseq [chart [state-style class-style er-style block-style]]
      (is (= ["mermaid-style-forbidden"] (reasons (:findings (prepare chart))))))
    (is (= ["mermaid-class-def-forbidden"] (reasons (:findings (prepare nested-class)))))))

(deftest configured-class-definitions-require-a-complete-triple
  (fs/with-temp-dir [dir {}]
    (let [file (fs/path dir "style.json")]
      (doseq [css ["fill:#eee,stroke:#111" "stroke:#111,color:#222" "fill:#eee,color:#222"]]
        (spit (str file) (json/generate-string {:classDefs [(str "classDef kind " css)]}))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid-mermaid-style"
                              (book-chart-style/read-style file))))
      (let [complete ["classDef kind fill:#eee,stroke:#111,color:#222"]]
        (spit (str file) (json/generate-string {:classDefs complete}))
        (is (= complete (:class-defs (book-chart-style/read-style file))))))))

(deftest configured-classes-and-look-preserve-front-matter-and-mixed-types
  (let [style (assoc (book-chart-style/read-style nil) :look "neo")
        flow (str "---\ntitle: Example title # keep this\nconfig: # original\n"
                  "  flowchart: {curve: stepAfter}\n  themeVariables: {fontSize: 16px}\n---\n"
                  "flowchart LR\nA[\"source <&>\"]:::signal edge1@--> B:::op\nclass edge1 op")
        flow-inline "---\ntitle: Example\nconfig: {themeVariables: {fontSize: 16px}}\n---\nflowchart TB\nA --> B"
        same (str/replace flow "  flowchart:" "  look: neo\n  flowchart:")
        different (str/replace same "look: neo" "look: handDrawn")
        no-class "sequenceDiagram\nAlice->>Bob: classDef signal is prose"
        configured-sequence (str "---\nconfig:\n  sequence: "
                                 (json/generate-string (:sequence-layout style))
                                 "\n---\n" no-class)
        chart-pie "pie\n\"One\" : 1"
        with-class (str flow "\nclassDef signal fill:#eee,stroke:#111,color:#222")
        prepare #(book-chart-style/prepare-chart style %)
        styled (:source (prepare flow))
        inline-styled (:source (prepare flow-inline))]
    (is (str/starts-with? styled (str/replace flow "  flowchart:" "  look: neo\n  flowchart:")))
    (is (str/includes? inline-styled "config: {look: neo, themeVariables: {fontSize: 16px}}"))
    (is (= [configured-sequence chart-pie] (mapv (comp :source prepare) [no-class chart-pie])))
    (is (= ["mermaid-class-def-forbidden"] (reasons (:findings (prepare with-class)))))
    (doseq [authored [same different]]
      (is (= ["mermaid-look-forbidden"] (reasons (:findings (prepare authored))))))
    (is (= [same different with-class] (mapv (comp :source prepare) [same different with-class])))
    (is (= [] (book-mermaid/check-charts
               [flow styled flow-inline inline-styled no-class configured-sequence chart-pie])))
    (let [html (binding [book-build/*chart-style* style]
                 (book-build/build (chart-page [flow no-class chart-pie]) ""))]
      (is (= [styled configured-sequence chart-pie] (book-check/mermaid-sources html)))
      (is (str/includes? html "source &lt;&amp;&gt;"))
      (is (empty? (.select (org.jsoup.Jsoup/parse html) "pre.mermaid > *, .figure, script"))))))

(deftest cli-validates-authored-and-configured-chart-sources
  (let [dir (fs/create-temp-dir)
        file (fs/path dir "page.md")
        style (fs/path dir "style.json")
        write-page #(spit (str file) (chart-page %))]
    (try
      (spit (str style) "{\"look\":\"neo\",\"classDefs\":[\"classDef kind fill:#eee,stroke:#111,color:#222\"]}")
      (write-page ["flowchart TB\nA:::kind edge1@--> B\nclass edge1 kind" "sequenceDiagram\nAlice->>Bob: Hello"])
      (is (= 0 (:exit (checker file {} "--chart-style" (str style)))))
      (let [missing (checker file {:extra-env {"BOOK_MERMAID_BUNDLE" (str (fs/path dir "missing-bundle"))}}
                             "--chart-style" (str style))]
        (is (= 1 (:exit missing)))
        (is (= ["mermaid-parser-unavailable"] (reasons (get (json/parse-string (:err missing) true) :errors)))))
      (write-page ["flowchart TB\nA --> B"
                   (str "---\ntitle: Authored style\nconfig: {look: neo}\n---\nflowchart TB\nX --> Y\n"
                        "classDef fresh fill:#eee,stroke:#111,color:#222\nstyle X fill:#eee\nlinkStyle 0 stroke:#222")])
      (let [refused (checker file {} "--chart-style" (str style))
            errors (:errors (json/parse-string (:err refused) true))]
        (is (= 1 (:exit refused)))
        (is (= ["mermaid-class-def-forbidden" "mermaid-style-forbidden"
                "mermaid-link-style-forbidden" "mermaid-look-forbidden"] (reasons errors)))
        (is (every? #(and (= 2 (:chart %)) (= "flowchart" (:diagram %))
                          (= "Authored style" (:title %))) errors)))
      (write-page ["flowchart TB\nA[unterminated"])
      (let [bad (checker file {})
            errors (:errors (json/parse-string (:err bad) true))]
        (is (= 1 (:exit bad)))
        (is (some #(= {:chart 1 :reason "invalid-mermaid-chart" :form "authored"}
                      (select-keys % [:chart :reason :form])) errors)))
      (finally (fs/delete-tree dir)))))

(deftest class-diagrams-can-use-the-page-look-and-blocks-only-the-palette
  (let [style (assoc (book-chart-style/read-style nil) :look "neo")
        class-v1 "classDiagram\nclass Animal:::signal\nclass Mineral"
        class-v2 (str/replace class-v1 "classDiagram" "classDiagram-v2")
        block "block\nA space B\nA-->B\nclass A signal"
        [styled-v1 styled-v2 styled-block :as styled]
        (mapv (comp :source #(book-chart-style/prepare-chart style %)) [class-v1 class-v2 block])]
    (is (str/includes? styled-v1 "look: neo"))
    (is (str/includes? styled-v2 "look: neo"))
    (is (str/includes? styled-block "classDef signal"))
    (is (not (str/includes? styled-block "look:")))
    (is (every? #(str/includes? % "classDef signal") styled))
    (is (= [] (book-mermaid/check-charts (into [class-v1 class-v2 block] styled))))))

(deftest a-chart-inside-a-signed-diff-fence-stays-live-on-both-sides
  (let [source (str "# Changes\n\n### Proposal 1: Chart · repo › page.md\n\n"
                    "~~~~diff\n  ```mermaid\n  flowchart TB\n"
                    "-   A --> B\n+   A --> C\n  ```\n~~~~\n")
        html (book-build/render-edit source "")]
    (is (= ["flowchart TB\n  A --> B" "flowchart TB\n  A --> C"]
           (book-check/mermaid-sources html)))
    (is (str/includes? html "figmark fig-del"))
    (is (str/includes? html "figmark fig-add"))))

(deftest a-declared-structured-page-checks-its-live-chart-and-ignores-the-old-credit
  (fs/with-temp-dir [dir {}]
    (let [path (fs/path dir "change.md")
          source (str "---\ntype: ModuleEdit\n---\n\n# The change\n\n"
                      "Created by Fable. Drawn by the visualizer.\n\n"
                      "### Proposal 1: Chart · repo › page.md\n\n"
                      "~~~mermaid\n+ flowchart TB\n+ A --> B\n~~~\n")]
      (spit (str path) source)
      (is (empty? (book-check/check-book source)))
      (is (= 0 (:exit (checker path {}))))
      (let [html (book-build/build source "")]
        (is (str/includes? html "<p class=\"book-subtitle\">Created by Fable.</p>"))
        (is (= ["flowchart TB\nA --> B"] (book-check/mermaid-sources html))))
      (spit (str path) (str/replace source "A --> B" "A[unterminated"))
      (let [rejected (checker path {})]
        (is (= 1 (:exit rejected)))
        (is (str/includes? (:err rejected) "invalid-mermaid-chart"))))))

(deftest the-generated-drawing-interfaces-are-retired
  (fs/with-temp-dir [dir {}]
    (let [source (fs/path dir "page.md")
          html (fs/path dir "page.html")
          generated (fs/path dir "generated")
          call (fn [command & args]
                 (apply process/shell {:continue true :out :string :err :string}
                        "bb" (str (fs/path tools-dir (str command ".clj"))) args))]
      (spit (str source) (chart-page ["flowchart TB\nA --> B"]))
      (is (= 1 (:exit (call "book-build" (str source) (str html) "--figures" (str generated)))))
      (is (= 1 (:exit (call "book-tools" "figures" (str dir) (str generated)))))
      (is (= 1 (:exit (call "book-tools" "drawer" (str dir) "Luna"))))
      (is (not (fs/exists? html)))
      (is (not (fs/exists? generated))))))

(let [{:keys [fail error]} (run-tests)]
  (when (pos? (+ fail error)) (System/exit 1)))
