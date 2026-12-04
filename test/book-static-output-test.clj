;; Static-output regressions for book-build.clj.
;; Run: bb test/book-static-output-test.clj
(ns book-static-output-test
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]))

(def tools-dir (fs/parent (fs/parent (fs/absolutize *file*))))
(load-file (str (fs/path tools-dir "book-build.clj")))

(deftest every-signed-code-fence-is-static-html
  (is (= "<pre class=\"code-add\"><code class=\"language-rust\">one\ntwo</code></pre>"
         (book-build/signed-code-html "rust" ["+ one" "+ two"]))
      "an added-only fence is one green-margin fence")
  (is (= "<pre class=\"code-del\"><code class=\"language-rust\">one\ntwo</code></pre>"
         (book-build/signed-code-html "rust" ["- one" "- two"]))
      "a removed-only fence is one red-margin fence")
  (is (= (str "<pre class=\"code-diff\"><code class=\"language-rust\">"
              "<span class=\"ln ln-replace\">let <del>old</del><ins>new</ins> = 1;\n</span></code></pre>")
         (book-build/signed-code-html "rust" ["- let old = 1;" "+ let new = 1;"]))
      "a replaced code line is one passage with word marks")
  (doseq [[name source mark]
          [["added" "+ let one = 1;\n+ let two = 2;" "<pre class=\"code-add\">"]
           ["removed" "- let one = 1;\n- let two = 2;" "<pre class=\"code-del\">"]
           ["mixed" "- let old = 1;\n+ let new = 1;" "<span class=\"ln ln-replace\">let <del>old</del><ins>new</ins> = 1;"]]]
    (let [html (book-build/render-edit (str "```rust\n" source "\n```\n") "")]
      (is (str/includes? html mark) (str name " fence is marked in built HTML"))
      (is (not (re-find #"(?m)^[+-] " html)) (str name " fence leaves no sign for page JavaScript")))))

(deftest page-form-controls-are-structural
  (let [html (book-build/render-edit
               (str "# Book\n\n## psyche-belief › vision/book/0.md\n\n"
                    "The module stands whole.\n\n"
                    "#### Proposal 1: Added · psyche-belief › vision/book/0.md\n\n"
                    "::: comment\nAn author note about the change.\n:::\n\n"
                    "+ The added line.\n") "")]
    (is (str/includes? html "{ Vision book 0 }</code></h2></header>"))
    (is (str/includes? html "The module stands whole."))
    (is (str/includes? html "The added line."))
    (is (not (str/includes? html "An author note about the change.")))))

(deftest whole-module-inline-proposal-marks
  (let [html (str/replace (book-build/render-edit
              (str "# Book\n\n"
                   "## psyche-belief › vision/book.md\n\n"
                   "A line is [+added+] here.\n\n"
                   "A word is [-removed-] here.\n\n"
                   "[~moved from vision/old.md: The passage appears here once.~]\n") "")
                          book-build/colour-key "")]
    (is (str/includes? html "<article class=\"module diff\">")
        "the module is the proposal and supplies the change context")
    (is (not (str/includes? html "class=\"pnum\"")) "the module proposal has no badge")
    (is (not (str/includes? html "as it stands")) "the module proposal has no state heading")
    (is (str/includes? html "A line is <ins>added</ins> here.") "added words stay in place")
    (is (str/includes? html "A word is <del>removed</del> here.") "removed words stay in place")
    (is (str/includes? html "<span class=\"moved-origin\">from vision/old.md:</span>")
        "a moved passage names its origin")
    (is (= 1 (count (re-seq #"The passage appears here once\." html)))
        "a moved passage is shown once at its destination")
    (is (not (re-find #"\[(?:\+|-|~moved)" html)) "authoring marks do not reach built HTML")))

(deftest proposal-mark-theme-contract
  (let [css (slurp (str (fs/path tools-dir "book-code.html")))]
    (is (str/includes? css "--moved-bg:#e4e9fb") "light theme declares the moved colour")
    (is (str/includes? css "--moved-bg:#1f2747") "dark theme declares the moved colour")
    (is (str/includes? css ".diff del,pre del") "removed words use the inline prose rule")
    (is (str/includes? css "text-decoration:line-through") "removed words are struck through")
    (is (str/includes? css ".sw-replace") "the key carries the two-colour margin of a replaced passage")
    (is (str/includes? css "font:17px/1.6 var(--f-prose)") "module prose keeps ordinary body type")))

(deftest description-theme-contract
  (let [css (slurp (str (fs/path tools-dir "book-code.html")))
        rules (map second (re-seq #"(?s)\.description[^\{]*\{([^}]*)\}" css))]
    (is (seq rules) "the description block has its own rules")
    (is (every? #(not (re-find #"#[0-9a-fA-F]{3,8}|rgb" %)) rules)
        "its colours are the page's variables, so it follows the light and the dark")))

(deftest move-state-theme-contract
  (let [css (slurp (str (fs/path tools-dir "book-code.html")))
        ;; the move's own rules; the words of an edit inside a move are marked as a replaced line's are
        move-re #"(?s)\.move(?![A-Za-z0-9_-])(?! (?:del|ins)\b)[^\{]*\{([^}]*)\}"
        move-rules (map second (re-seq move-re css))
        regression-css (str/replace css "padding:4px 0 4px 12px" "padding:4px 0 4px 12px;background:#fff;color:red")
        regression-rules (map second (re-seq move-re regression-css))]
    (is (seq move-rules) "move declarations are present")
    (is (str/includes? css ".move{border-left:4px solid var(--move-edge)") "move is a single left margin border")
    
    (is (str/includes? css ".move-proposed,.move-landed{--move-edge:var(--move-proposed-edge)}") "a landed move keeps its proposed colour")
    (is (str/includes? css ".move-landed{--rail:var(--fg);--rail-width:4px}") "a landed move adds the text-colour rail")
    (is (str/includes? css "--move-proposed-edge:#6b7ed6") "light edge")
    (is (str/includes? css "--move-proposed-edge:#9aaeff") "dark theme edge")
    (is (not (str/includes? css "landed-edge")) "no separate dark shade of a landed edge")
    (is (not (str/includes? css ".move{border:2px")) "move has no full surround")
    (is (every? #(not (re-find #"(?m)(?:^|;)\s*(?:background|color)\s*:" %)) move-rules)
        "move rules do not recolour their body")
    (is (not (every? #(not (re-find #"(?m)(?:^|;)\s*(?:background|color)\s*:" %)) regression-rules))
        "regression witness detects recolour declarations after padding")
    (is (not (str/includes? css "--move-bg:")) "move has no background variable")
    (is (not (str/includes? css "--move-fg:")) "move has no foreground variable")
    (is (not (str/includes? css ".move h2")) "move heading keeps ordinary colour")
    (is (not (str/includes? css ".move>p")) "move descendants keep ordinary colours")
    (is (str/includes? css ".ts-keyword,.ts-type,.ts-constructor{color:var(--hl-type)}") "code token colours remain internal")
    (is (str/includes? css ".figure{overflow-x:auto") "figure rendering remains unchanged")))

(deftest ordinary-output-embeds-ordered-responsive-pictures
  (fs/with-temp-dir [dir {}]
    (let [source (str (fs/path dir "input.md"))
          output (str (fs/path dir "page.html"))
          code (str (fs/path tools-dir "book-code.html"))
          plain "---\ntype: Plain\n---\n\n# Example\n\nBefore and after.\n"
          charts ["flowchart LR\nA --> B" "flowchart TB\nC --> D"]
          with-charts (str plain (str/join "" (map #(str "\n```mermaid\n" % "\n```\n") charts)))
          calls (atom [])
          publish #(#'book-build/publish! source output code [])
          picture {:width 720 :height 120 :alt "A \"quoted\" <label>" :png "iVBORw0KGgoAA"}]
      (spit source plain)
      (with-redefs [book-chart-picture/render-pictures (fn [_ xs] (swap! calls conj xs) (repeat (count xs) picture))]
        (publish)
        (is (empty? @calls))
        (is (= (book-build/build plain (slurp code)) (slurp output)))
        (spit source with-charts)
        (publish)
        (let [html (slurp output)
              pictures (.select (org.jsoup.Jsoup/parse html) "img.book-chart-picture")]
          (is (= [charts] @calls))
          (is (= 2 (count pictures)))
          (is (= [(:alt picture) (:alt picture)] (mapv #(.attr % "alt") pictures)))
          (is (empty? (book-check/mermaid-sources html)))
          (is (empty? (book-check/check-chart-pictures charts html)))
          (is (empty? (book-check/check-proposal-artifact [] "" html)))
          (is (= [{:reason "proposal-artifact-image-count-mismatch" :expected 0 :actual 2}]
                 (book-check/check-proposal-artifact [] "" (str/replace html "data-book-chart=" "data-unknown="))))
          (is (= [{:reason "proposal-artifact-mermaid-mismatch"}]
                 (book-check/check-chart-pictures (vec (reverse charts)) html)))
          (is (= [{:reason "proposal-artifact-chart-picture-invalid"}]
                 (book-check/check-chart-pictures charts (str/replace html "max-inline-size:100%" "max-inline-size:none"))))
          (with-redefs-fn {#'book-build/probe-directory (fn [& _] {:slots "" :charts (mapv #(hash-map :source %) charts)})
                           #'book-check/check-publication-form (constantly [])
                           #'book-mermaid/check-charts (constantly [])}
            (fn []
              (is (empty? (book-build/directory-page-faults dir output)))
              (spit output (str/replace-first html #"data-book-chart=\"[0-9a-f]+\"" "data-book-chart=\"stale\""))
              (is (= [{:reason "proposal-artifact-mermaid-mismatch"}]
                     (book-build/directory-page-faults dir output)))))))
      (fs/delete output)
      (with-redefs [book-chart-picture/render-pictures (fn [& _] (throw (ex-info "renderer refused chart 2" {})))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"renderer refused chart 2" (publish)))
        (is (not (fs/exists? output)))))))

(deftest ordinary-output-obeys-the-carrier-record-without-a-new-flag
  (fs/with-temp-dir [dir {}]
    (let [path (fs/path dir "settings.json")
          source (str (fs/path dir "page.md"))
          output (str (fs/path dir "page.html"))
          code (str (fs/path tools-dir "book-code.html"))
          read-original book-chart-picture/read-settings
          settings (read-original)
          plain "---\ntype: Plain\n---\n\n# Example\n"
          picture {:width 10 :height 5 :alt "Chart" :png "iVBORw0KGgoAA"}
          publish #(#'book-build/publish! source output code [])]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"chart-render-settings-unreadable" (read-original path)))
      (spit (str path) (json/generate-string (dissoc settings :viewport)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"chart-render-settings-invalid.*viewport" (read-original path)))
      (spit (str path) (json/generate-string (assoc-in settings [:limits :pageBytes] 16)))
      (with-redefs [book-chart-picture/read-settings #(read-original path)
                    book-chart-picture/render-pictures (fn [record _]
                                                        (is (= 16 (get-in record [:limits :pageBytes])))
                                                        [picture])]
        (spit source plain)
        (publish)
        (is (= (book-build/build plain (slurp code)) (slurp output)))
        (fs/delete output)
        (spit source (str plain "\n```mermaid\nflowchart LR\nA --> B\n```\n"))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exceeds the 16 byte page limit" (publish)))
        (is (not (fs/exists? output)))))))

(deftest directory-publication-keeps-signed-chart-order
  (fs/with-temp-dir [dir {}]
    (let [output (str (fs/path dir "directory.html"))
          code (str (fs/path tools-dir "book-code.html"))
          source (str "# Changes\n\n### Proposal 1: Chart · repo › page.md\n\n"
                      "~~~~diff\n  ```mermaid\n  flowchart TB\n"
                      "-   A --> B\n+   A --> C\n  ```\n~~~~\n")
          charts ["flowchart TB\n  A --> B" "flowchart TB\n  A --> C"]
          pic {:width 10 :height 5 :alt "Chart" :png "iVBORw0KGgoAA"}]
      (with-redefs [book-proposal/publication-page (fn [& _] {:source source})
                    book-proposal/check-directory (constantly [])
                    book-chart-picture/render-pictures (fn [_ forms]
                                                        (is (= charts forms))
                                                        [pic pic])]
        (#'book-build/publish! (str dir) output code [])
        (let [html (slurp output)
              doc (org.jsoup.Jsoup/parse html)]
          (is (= 1 (count (.select doc ".figmark.fig-del img.book-chart-picture"))))
          (is (= 1 (count (.select doc ".figmark.fig-add img.book-chart-picture"))))
          (is (empty? (book-check/check-chart-pictures charts html))))))))

(let [{:keys [fail error]} (binding [book-build/*highlight* false] (run-tests 'book-static-output-test))]
  (when (pos? (+ fail error)) (System/exit 1)))
