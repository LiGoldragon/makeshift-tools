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

(defn- build-plain-file [source]
  (let [dir (fs/create-temp-dir)
        src (str (fs/path dir "source.md"))
        out (str (fs/path dir "page.html"))]
    (try
      (spit src source)
      (let [result (shell/sh "bb" (str (fs/path tools-dir "book-build.clj")) src out)]
        (assoc result :html (when (fs/regular-file? out) (slurp out))))
      (finally (fs/delete-tree dir)))))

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

(deftest plain-source-renders-only-the-body-with-or-without-an-explicit-type
  (let [fields (str "description: Draft <not markup>\nvisibility: Listed\n"
                    "notes: |\n  First line\n  Second line\n"
                    "dependencies: [\n  vision:first:0,\n  vision:second:0\n]\n")
        body (str "\n# Plain\n\n"
                  "````markdown\n```yaml\n---\ntype: An example\n---\n```\n````\n\n"
                  "Closing prose.\n")
        plain (build-plain-file body)]
    (is (= 0 (:exit plain)) (:err plain))
    (is (str/includes? (:html plain) "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? (:html plain) "<h1 class=\"book-title\">Plain</h1>"))
    (is (str/includes? (:html plain) ">```yaml\n---\ntype: An example\n---\n```</code>"))
    (is (str/includes? (:html plain) "<p>Closing prose.</p>"))
    (doseq [declared ["" "type: Plain\n"]]
      (let [{:keys [exit err html]} (build-plain-file (str "---\n" declared fields "---\n" body))]
        (is (= 0 exit) err)
        (is (= (:html plain) html) (str "Plain renders identically with " (if (seq declared) "explicit" "default") " type"))))))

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

(deftest a-declared-new-module-is-rendered-as-markdown
  (let [{:keys [exit err html]}
        (build-plain-file (str "---\ndescription: A new module.\ntype: NewModule\nmodule: vision:flow-nexus:0\n"
                               "dependencies: [vision:first:0]\n---\n\n"
                               "# The whole module\n\n- A list item.\n+ A second item.\n\n"
                               "```yaml\n---\ntype: Example\nmodule: vision:example:0\n---\n```\n"))]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"NewModule\">"))
    (is (str/includes? html "<div class=\"description-label\">Description</div><p>A new module.</p>"))
    (is (not (str/includes? html "<dt>Type</dt>")))
    (is (not (str/includes? html "<dt>Module</dt>")))
    (is (not (str/includes? html "vision:flow-nexus:0")))
    (is (str/includes? html "<ul class=\"fm-dependencies\"><li>vision:first:0</li></ul>"))
    (is (str/includes? html "<title>{ Vision flow-nexus 0 }</title>"))
    (is (str/includes? html "<h1 class=\"book-title module-head\"><code>{ Vision flow-nexus 0 }</code></h1>"))
    (is (str/includes? html "<h1>The whole module</h1>"))
    (is (str/includes? html "<ul><li>A list item.</li><li>A second item.</li></ul>"))
    (is (str/includes? html "<pre><code class=\"language-yaml\">---\ntype: Example\nmodule: vision:example:0\n---</code></pre>"))
    (is (empty? (.select (org.jsoup.Jsoup/parse html) ".add, .del, .replacement, .proposal, ins, del")))
    (is (= "" err))))

(deftest a-new-module-title-does-not-depend-on-a-body-heading
  (let [{:keys [exit err html]} (build-plain-file "---\nmodule: vision:flowNexus:0-1\ntype: NewModule\n---\n\nProse.\n")]
    (is (= 0 exit) err)
    (is (str/includes? html "<title>{ Vision flowNexus 0-1 }</title>"))
    (is (str/includes? html "<h1 class=\"book-title module-head\"><code>{ Vision flowNexus 0-1 }</code></h1>"))
    (is (str/includes? html "<p>Prose.</p>")))
  (let [{:keys [exit err html]} (build-plain-file "---\ntype: NewModule\n---\n\n# Not a module identity\n")]
    (is (= 1 exit))
    (is (str/includes? err "missing-page-module"))
    (is (nil? html))))

(deftest a-declared-module-edit-needs-no-legacy-heading-or-note
  (let [{:keys [exit err html]}
        (build-plain-file (str "---\ntype: ModuleEdit\ndescription: An edited module.\nvisibility: Listed\n---\n\n"
                               "# A module edit\n\n- Delete this paragraph.\n\n"
                               "Text between changes.\n\n+ Add this paragraph.\n"))]
    (is (= 0 exit) err)
    (is (str/includes? html "<meta name=\"page-type\" content=\"ModuleEdit\">"))
    (is (str/includes? html "<div class=\"description-label\">Description</div><p>An edited module.</p>"))
    (is (not (str/includes? html "<dt>Type</dt>")))
    (is (str/includes? html "<dt>Visibility</dt><dd><p>Listed</p></dd>"))
    (is (str/includes? html "<div class=\"del\"><p>Delete this paragraph.</p>"))
    (is (str/includes? html "<div class=\"add\"><p>Add this paragraph.</p>"))
    (is (str/includes? html "<p>Text between changes.</p>"))))

(deftest an-unknown-type-is-reported-and-preserves-the-page
  (let [{:keys [exit err html]}
        (build-plain-file "---\ntype: FutureForm\n---\n\n# Try this form\n\n- An item.\n")]
    (is (= 0 exit) err)
    (is (str/includes? err "unrecognised type \"FutureForm\"; shown as Plain"))
    (is (str/includes? html "<meta name=\"page-type\" content=\"Plain\">"))
    (is (str/includes? html "<ul><li>An item.</li></ul>"))))

(deftest loose-legacy-markup-cannot-block-the-rest-of-a-file
  (let [source (str "---\ntype: ModuleEdit\n---\n\n# A page\n\n::: comment later\nA source-only note.\n:::\n\n"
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
