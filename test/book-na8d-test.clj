(ns book-na8d-test
  (:require [clojure.test :refer [deftest is run-tests]]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.java.shell :as shell]))

(def tools-dir (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str (fs/path tools-dir "book-build.clj")))

(defn with-figures [figures f]
  (let [dir (fs/create-temp-dir)]
    (try
      (doseq [[name body] figures] (spit (str (fs/path dir name)) body))
      (binding [book-build/*figures-dir* (str dir)
                book-build/*ethos-check* (constantly nil)]
        (f))
      (finally (fs/delete-tree dir)))))

(def svg
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 10 10\"><text>figure</text></svg>")

(deftest fenced-ethos-keeps-drain-vector-literal
  (let [html (binding [book-build/*ethos-check* (constantly nil)]
               (book-build/render-edit
                "# Fixture\n\n## psyche-belief › vision/x.md\n\n```ethos\ndrain![ ⟦String⟧ ]\n```\n"
                ""))]
    (is (and (str/includes? html "drain") (str/includes? html "⟦String⟧")))))

(deftest missing-mermaid-uses-explicit-fenced-code-fallback
  ;; A missing numbered figure must not make the fallback code path disappear:
  ;; a fenced text rendering remains visible and does not request fig-1.svg.
  (let [html (binding [book-build/*ethos-check* (constantly nil)]
               (book-build/render-edit "# Fixture\n\n```text\nflowchart LR\n    a --> b\n```\n" ""))]
    (is (str/includes? html "flowchart LR"))
    (is (not (str/includes? html "fig-1.svg")))))

(deftest mixed-mermaid-replacement-preserves-both-sides
  (let [source (str "# Fixture\n\n### Proposal 1: Figure · repo › x.md\n\n"
                    "```mermaid\n"
                    "  flowchart LR\n"
                    "-     old[old] --> end[end]\n"
                    "+     new[new] --> end[end]\n"
                    "```\n")
        html (with-figures {"fig-1.svg" svg "fig-2.svg" svg}
               #(book-build/render-edit source ""))]
    (is (= 2 (count (re-seq #"class=\"figure\"" html))))
    (is (str/includes? html "figmark fig-del"))
    (is (str/includes? html "figmark fig-add"))))

(deftest plain-source-publishes-without-module-or-figure
  (let [html (binding [book-build/*ethos-check* (constantly nil)]
               (book-build/build "# Plain\n\nA plain source paragraph.\n" ""))]
    (is (str/includes? html "A plain source paragraph."))
    (is (not (str/includes? html "class=\"figure\"")))))

(defn- build-plain-file
  ([source] (build-plain-file source {}))
  ([source {:keys [args landed figures]}]
   (let [dir (fs/create-temp-dir)
         src (str (fs/path dir "source.md"))
         out (str (fs/path dir "page.html"))
         old (str (fs/path dir "landed.md"))
         fig-dir (fs/path dir "figures")]
     (try
       (spit src source)
       (when landed (spit old landed))
       (when figures
         (fs/create-dir fig-dir)
         (doseq [[file body] figures]
           (spit (str (fs/path fig-dir file)) body)))
       (let [result (apply shell/sh "bb" (str (fs/path tools-dir "book-build.clj")) src out
                           (concat args
                                   (when landed ["--landed-module" old])
                                   (when figures ["--figures" (str fig-dir)])))]
         (assoc result :html (when (fs/regular-file? out) (slurp out))))
       (finally (fs/delete-tree dir))))))

(deftest plain-source-renders-its-content-without-legacy-checks
  ;; The reported proposal had exactly this combination: a bare front matter
  ;; fence with a blank line, ordinary headings, a table and notes in bullets.
  (let [source (str "# Thread management, as proposed\n\nAn ordinary page.\n\n---\n\n"
                    "```\n---\ndescription: The starting of threads.\n\nvisibility: Listed\n---\n```\n\n"
                    "## The kinds of thread\n\n*New.*\n\n"
                    "| Kind of thread | Started with |\n|---|---|\n| Every thread | Skills |\n\n"
                    "#### Beside the proposal\n\n- A note.\n+ Another note.\n")
        {:keys [exit err html]} (build-plain-file source)]
    (is (= 0 exit) err)
    (is (not (str/includes? err "missing-proposal")))
    (is (not (str/includes? err "text-outside-proposal-without-module")))
    (doseq [rendered ["<h1 class=\"book-title\">Thread management, as proposed</h1>"
                      "<h2>The kinds of thread</h2>" "<h4>Beside the proposal</h4>" "<hr>" "<em>New.</em>"
                      "<pre><code class=\"language-text\">---\ndescription: The starting of threads.\n\nvisibility: Listed\n---</code></pre>"
                      "<table><thead><tr><th>Kind of thread</th><th>Started with</th></tr>"
                      "<tr><td>Every thread</td><td>Skills</td></tr>"
                      "<ul><li>A note.</li><li>Another note.</li></ul>"]]
      (is (str/includes? html rendered) rendered))
    (is (not (str/includes? err "fig-1.svg")))))

(deftest plain-source-preserves-leading-front-matter-and-fence-bodies
  (let [source (str "---\ndescription: Draft <not markup>\n\nvisibility: Listed\n---\n"
                    "# Plain\n\n"
                    "````markdown\n```\n\n## Proposal 7: Example only\n::: shown\n```\n````\n\n"
                    "Closing prose.\n")
        {:keys [exit err html]} (build-plain-file source)]
    (is (= 0 exit) err)
    (is (str/includes? html "<section class=\"description\">"))
    (is (str/includes? html "Draft &lt;not markup&gt;"))
    (is (str/includes? html "<dt>Visibility</dt><dd>Listed</dd>"))
    (is (str/includes? html ">```\n\n## Proposal 7: Example only\n::: shown\n```</code>"))
    (is (str/includes? html "<p>Closing prose.</p>"))))

(deftest an-undeclared-page-is-plain-even-when-it-resembles-a-legacy-book
  (let [source (str "Presentation.{ Notes.1 Account }\n\n"
                    "# The authored title\n\nCreated by Sol. Drawn by Luna.\n\n"
                    "### Proposal 7: Heading, not a change sheet\n\n- A list item.\n")
        {:keys [exit err html]} (build-plain-file source)]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? html "<title>The authored title</title>"))
    (is (str/includes? html "<p>Presentation.{ Notes.1 Account }</p>"))
    (is (str/includes? html "<h3>Proposal 7: Heading, not a change sheet</h3>"))
    (is (str/includes? html "<ul><li>A list item.</li></ul>"))
    (is (= "" err))))

(def legacy-presentation-source
  (str "Presentation.{ «The new curriculum» Proposal }\n\n# Draft title\n\nCreated by Fable.\n\n"
       "## psyche-belief › vision/curriculum/0.md, a new file\n\n"
       "#### Proposal 1: The whole module, as proposed · psyche-belief › vision/curriculum/0.md\n\n"
       "::: description\n+ The curriculum assembles a start.\n:::\n\n"
       "+ ## Its signal\n+\n"
       "```ethos\n+ Signal\n+ []\n+ [ Ask ]\n+ [ Records.⟦Record⟧ ]\n+ [ Record.{ String } ]\n```\n"))

(deftest an-existing-presentation-keeps-its-change-sheet
  (let [{:keys [exit err html]} (build-plain-file legacy-presentation-source)]
    (is (= 0 exit) err)
    (doseq [value ["<meta name=\"page-type\" content=\"ModuleEdit\">"
                   "<h1 class=\"book-title\">The new curriculum</h1>"
                   "{ Vision curriculum 0 }" "<section class=\"description\">"
                   "<div class=\"add\"><h4>Its signal</h4>"
                   "<pre class=\"code-add\"><code class=\"language-ethos\">"]]
      (is (str/includes? html value) value))
    (is (not (str/includes? html "::: description")))
    (is (not (str/includes? err "Ethos check warning")))))

(deftest an-explicit-plain-type-takes-precedence-over-a-presentation
  (let [{:keys [exit err html]} (build-plain-file (str "---\ntype: Plain\n---\n\n" legacy-presentation-source))]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? html "<h1 class=\"book-title\">Draft title</h1>"))
    (is (str/includes? html "<p>Presentation.{ «The new curriculum» Proposal }</p>"))))

(deftest a-declared-new-module-is-rendered-as-markdown
  (let [{:keys [exit err html]}
        (build-plain-file (str "---\ndescription: A new module.\nvisibility: Named\ntype: NewModule\n---\n\n"
                               "# The whole module\n\n- A list item.\n+ A second item.\n"))]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"NewModule\">"))
    (is (str/includes? html "<h1 class=\"book-title\">The whole module</h1>"))
    (is (str/includes? html "<section class=\"description\">"))
    (is (str/includes? html "A new module."))
    (is (str/includes? html "<dt>Visibility</dt><dd><ins>Named</ins></dd>"))
    (is (str/includes? html "<ul><li>A list item.</li><li>A second item.</li></ul>"))
    (is (= "" err))))

(deftest a-new-module-preview-uses-the-authored-markdown
  (let [source (str "# Curriculum, whole\n\n"
                    "```\n---\ndescription: >-\n  Curriculum assembles the start.\n  It reads the selected modules.\n"
                    "visibility: Named\nstate: Dormant\n---\n```\n\n"
                    "## Its signal\n\n```ethos sketch\nSignal\n[]\n[]\n[]\n[]\n```\n\n"
                    "```markdown\n# Example module\n\nAn example paragraph.\n```\n\n"
                    "```mermaid\nflowchart TB\n    A --> B\n```\n")
        figures {"fig-1.svg" svg}
        {:keys [exit err html]} (build-plain-file source {:args ["--new-module" "vision:curriculum:0"
                                                                "--creator" "Fable" "--drawer" "Luna"]
                                                         :figures figures})
        plain (build-plain-file source {:figures figures})]
    (is (= 0 exit) err)
    (doseq [rendered ["<meta name=\"page-type\" content=\"NewModule\">"
                      "<h1 class=\"book-title\">Curriculum, whole</h1>"
                      "Created by Fable. Drawn by Luna."
                      "{ Vision curriculum 0 }"
                      "<section class=\"description\">"
                      "Curriculum assembles the start. It reads the selected modules."
                      "Visibility" "Named" "State" "Dormant"
                      "<div class=\"add\"><h4>Its signal</h4>"
                      "<pre class=\"code-add\"><code class=\"language-ethos\">"
                      "Example module</h" "<p>An example paragraph.</p>"
                      "<div class=\"figmark fig-add\"><div class=\"figure\""]]
      (is (str/includes? html rendered) rendered))
    (is (not (str/includes? html "description: &gt;-")))
    (is (not (str/includes? html "mermaid-fallback")))
    (is (not (str/includes? err "Ethos check warning")))
    (is (= 0 (:exit plain)) (:err plain))
    (is (str/includes? (:html plain) "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? (:html plain) "description: &gt;-"))
    (is (not (str/includes? (first (str/split (:html plain) #"<!--" 2)) "<section class=\"description\">")))))

(deftest a-module-edit-compares-two-whole-markdown-files
  (let [landed (str "---\ndescription: The old start.\nvisibility: Named\nstate: Dormant\n---\n\n"
                    "# Curriculum\n\nAn unchanged introduction.\n\n"
                    "## Remove this part\n\nRemoved details.\n\n"
                    "## The stable part\n\nUnchanged details.\n")
        source (str "---\ndescription: The new start.\nvisibility: Listed\nstate: Dormant\n---\n\n"
                    "# Curriculum\n\nAn unchanged introduction.\n\n"
                    "## The stable part\n\nUnchanged details.\n\n"
                    "## Add this part\n\nAdded details.\n")
        {:keys [exit err html]} (build-plain-file source {:landed landed})]
    (is (= 0 exit) err)
    (doseq [rendered ["<meta name=\"page-type\" content=\"ModuleEdit\">" "<section class=\"description\">"
                      "old" "new" "Named" "Listed" "Dormant"
                      "Remove this part" "Add this part"]]
      (is (str/includes? html rendered) rendered))
    (is (re-find #"(?s)(?:class=\"del\">|<del>)(?:(?!</(?:div|del)>).)*Removed details\." html))
    (is (re-find #"(?s)(?:class=\"add\">|<ins>)(?:(?!</(?:div|ins)>).)*Added details\." html))
    (is (= 1 (count (re-seq #"An unchanged introduction\." html))))
    (is (= 1 (count (re-seq #"Unchanged details\." html))))
    (is (< (str/index-of html "An unchanged introduction.") (str/index-of html "Removed details.")
           (str/index-of html "Unchanged details.") (str/index-of html "Added details.")))))

(deftest a-declared-module-edit-without-its-landed-module-keeps-markdown-readable
  (let [{:keys [exit err html]}
        (build-plain-file (str "---\ntype: ModuleEdit\n---\n\n"
                               "# A module edit\n\n- First item.\n\n"
                               "Text between lists.\n\n+ Second item.\n"))]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"ModuleEdit\">"))
    (is (re-find #"(?i)landed[- ]module" err))
    (is (str/includes? html "<ul><li>First item.</li></ul>"))
    (is (str/includes? html "<ul><li>Second item.</li></ul>"))
    (is (str/includes? html "<p>Text between lists.</p>"))
    (is (not (re-find #"<div class=\"(?:add|del)\">" (first (str/split html #"<!--" 2)))))))

(deftest an-unknown-type-is-reported-and-preserves-the-page
  (let [{:keys [exit err html]}
        (build-plain-file "---\ntype: FutureForm\n---\n\n# Try this form\n\n- An item.\n")]
    (is (= 0 exit) err)
    (is (str/includes? err "unrecognised type \"FutureForm\"; shown as Plain"))
    (is (str/includes? html "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? html "<ul><li>An item.</li></ul>"))))

(deftest loose-legacy-markup-cannot-block-the-rest-of-a-file
  (let [source (str "Presentation.{ «A page» Proposal }\n\n# A page\n\n::: comment later\nA source-only note.\n:::\n\n"
                    "### Proposal 1: An example\n\n"
                    "::: dependencies\n<not a dependency>\n:::\n\n"
                    "::: move unknown\nfrom: a\nto: b\n\nAn unmapped move.\n:::\n\n"
                    "::: description\n\nUnclosed metadata stays visible.\n\n"
                    "```\n---\ndescription: Fenced front matter\n---\n```\n\n"
                    "## The next section\n\nVisible after the markup.\n")
        {:keys [exit err html]} (build-plain-file source)]
    (is (= 0 exit) err)
    (doseq [line ["&lt;not a dependency&gt;" "An unmapped move." "Unclosed metadata stays visible."
                  "description: Fenced front matter" "<h2>The next section</h2>" "Visible after the markup."]]
      (is (str/includes? html line) line))
    (is (not (str/includes? html "A source-only note.")))
    (doseq [kind ["dependencies" "move" "description"]]
      (is (str/includes? err (str "unrecognised " kind " container"))))))

(deftest plain-markdown-keeps-notes-in-source-but-renders-fenced-examples
  (let [{:keys [exit err html]}
        (build-plain-file (str "# Plain\n\n::: comment\nSource-only note.\n:::\n\n"
                               "```text\n::: comment\nA public example.\n:::\n```\n\n"
                               "Visible.\n\n::: comment\nAn open private note.\n"))]
    (is (= 0 exit) err)
    (is (str/includes? html "::: comment\nA public example."))
    (is (str/includes? html "<p>Visible.</p>"))
    (is (not (str/includes? html "Source-only note.")))
    (is (not (str/includes? html "An open private note.")))
    (is (str/includes? err "unclosed comment"))))

(deftest composite-fixture-keeps-all-four-visible
  (let [source (str "# Composite\n\n"
                    "Plain source.\n\n"
                    "## psyche-belief › vision/x.md\n\n"
                    "```ethos\ndrain![ ⟦String⟧ ]\n```\n\n"
                    "```text\nflowchart LR\n    fallback --> visible\n```\n\n"
                    "### Proposal 1: Figure · repo › x.md\n\n"
                    "```mermaid\n  flowchart LR\n-     old[old] --> end[end]\n+     new[new] --> end[end]\n```\n")
        html (with-figures {"fig-1.svg" svg "fig-2.svg" svg}
               #(book-build/render-edit source ""))]
    (doseq [needle ["Plain source." "drain" "⟦String⟧" "flowchart LR" "figmark fig-del" "figmark fig-add"]]
      (is (str/includes? html needle) needle))))

(when (= *file* (System/getProperty "babashka.file"))
  (let [{:keys [fail error]} (run-tests 'book-na8d-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
