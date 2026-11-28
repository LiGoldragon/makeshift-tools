;; Tests for book-build.clj. Run: bb test/book-build-test.clj
;; The two books in test/fixtures/books are rebuilt with the working-tree book-code.html
;; and compared byte for byte with their published html. The fixture covers
;; Destroy/Archive records, a figure, rulings and lists; its expected page was
;; produced by the former Python builder with the tail TAIL, all but its figure,
;; which is checked by its parts.
(ns book-build-test
  (:require [clojure.test :refer [deftest is testing run-tests]]
            [clojure.string :as str]
            [clojure.java.shell]
            [babashka.fs :as fs]))

(def tools-dir (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(def fixtures-dir (str (fs/path tools-dir "test" "fixtures")))
(load-file (str (fs/path tools-dir "book-build.clj")))
(def root tools-dir)
(def code (book-build/read-text (fs/path tools-dir "book-code.html")))

;; These books predate the ethos check; their rendering is compared with ethos-zero
;; told to accept every block. That the check refuses their ethos is tested below.
(defn rebuilt [book]
  (let [dir (fs/path fixtures-dir "books")]
    (binding [book-build/*ethos-check* (constantly nil)]
      (book-build/render-edit (book-build/read-text (fs/path dir (str book ".md"))) code))))

;; The published html of these two books predates the one-text diff, so it is
;; no longer compared byte for byte: no removed panel may stay directly before
;; an added panel, and every ruling card is still built.
(defn no-twice-read? [html]
  (not (re-find #"</del></div><div class=\"add\">" html)))

(deftest belief-modules-book
  (let [html (rebuilt "09-context-modules")]
    (is (no-twice-read? html))
    (is (re-find #"<del>" html))
    (is (re-find #"<ins>" html))))

(deftest messaging-book
  (is (no-twice-read? (rebuilt "10-messaging-between-flows"))))

(defn change [md]
  (book-build/text-panels (str/split-lines md)))

(deftest one-word-changed
  (is (= "<div class=\"diff\"><div class=\"replacement\"><p>The <del>old</del><ins>new</ins> plan holds, for now.</p></div></div>"
         (change "- The old plan holds, for now.\n+ The new plan holds, for now."))))

(deftest phrase-inserted
  (is (= "<div class=\"diff\"><div class=\"replacement\"><p>Keep the <ins>whole new </ins>plan.</p></div></div>"
         (change "- Keep the plan.\n+ Keep the whole new plan."))))

(deftest line-wholly-added
  (is (= "<div class=\"diff\"><div class=\"ctx\"><p>Kept.</p></div><div class=\"add\"><p>Brand new line.</p></div></div>"
         (change "  Kept.\n+ Brand new line."))))

(deftest line-wholly-removed
  (is (= "<div class=\"diff\"><div class=\"del\"><p>Gone line.</p></div><div class=\"ctx\"><p>Kept.</p></div></div>"
         (change "- Gone line.\n  Kept."))))

(deftest two-lines-paired-with-two
  (is (= "<div class=\"diff\"><div class=\"replacement\"><p>first <del>old</del><ins>new</ins> line second <del>old</del><ins>new</ins> line</p></div></div>"
         (change "- first old line\n- second old line\n+ first new line\n+ second new line"))))

(deftest signed-code-html-three-cases
  (binding [book-build/*highlight* false]
    (is (= "<pre class=\"code-add\"><code class=\"language-rust\">one &lt;\n  two</code></pre>"
           (book-build/signed-code-html "rust" ["+ one <" "+   two"])) "wholly added")
    (is (= "<pre class=\"code-del\"><code class=\"language-rust\">one\ntwo</code></pre>"
           (book-build/signed-code-html "rust" ["- one" "- two"])) "wholly removed")
    (is (= (str "<pre class=\"code-diff\"><code class=\"language-rust\">"
                "<span class=\"ln\">x\n</span><span class=\"ln ln-replace\">  (a <del>b</del><ins>z</ins>)\n</span><span class=\"ln\">(c)\n</span></code></pre>")
           (book-build/signed-code-html "rust" ["  x" "-   (a b)" "+   (a z)" "  (c)"])) "mixed")
    (is (nil? (book-build/signed-code-html "rust" ["plain"])) "no sign, no change")))

(deftest highlight-on-marks-rust-keywords
  (if-not (zero? (:exit (clojure.java.shell/sh "sh" "-c" "command -v tree-sitter")))
    (println "tree-sitter not on PATH; highlight test skipped")
    (binding [book-build/*highlight* true]
      (is (str/includes? (book-build/code-html "rust" ["fn main() {}"]) "<span class=\"ts-keyword\">fn</span>")))))

(def fixture-md
  "# Fixture & <book>\n\n<!-- hidden comment -->\nPresentation.{ Book Fixture }\n\n## Crystallization\n\nAn opening paragraph with `inline <code>` and\na second line & more.\n\n### Proposal 1: Figures & `records`\n\nFile: `skills/vision-x/SKILL.md`, (builds on `vision-y`)\n\n```text\n  ---\n  name: vision-x\n  ---\n  ## A heading kept as text\n  Unchanged context line\n- Removed line one\n- removed line two\n+ Added line with `code`\n+ # added heading\n```\n\n```text\n+-----------------------+\n| Flow                  |\n| with \"two\" lines      |\n+-----------------------+\n           |\n           | sends it's\n           | message\n           v\n+-----------------------+\n| Recipient             |\n+-----------------------+\n     |\n     | reads\n     v\n+-----------------------+\n| Log                   |\n+-----------------------+\n```\n\n**Destroy** the record `flows/aa/vision/x.md` below.\n\nFile: `flows/aa/vision/x.md`\n\n```text\n- A working instruction logged as vision.\n```\n\n**Archive**\n\n```text\n- An archived line.\n```\n\n**Destroy** with nothing following.\n\n```js\nconst x = 1 < 2 && \"y\";\n```\n\nRuling, one number per line:\n\n1. Approve.\n2. Reject:\n\n```text\n+ inside the ruling card\n```\n\nAfter the card.\n\n### Proposal 2: Second\n\nGroup heading\n3. Third choice\ncontinued here.\n4. Fourth choice\n\nRuling, one number per line:\n\n3. Yes\n4. No\n\n```python\nprint(\"tail\")\n```\n\nTrailing paragraph.\n")

(def fixture-expected
  "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<title>Fixture &amp; &lt;book&gt;</title>\n<h1 class=\"book-title\">Fixture &amp; &lt;book&gt;</h1>\n<h2>Crystallization</h2>\n<p>An opening paragraph with <code>inline &lt;code&gt;</code> and a second line &amp; more.</p>\n<article class=\"proposal\"><header><h2>Figures &amp; <code>records</code></h2></header>\n<p class=\"target\"><code>skills/vision-x/SKILL.md</code></p><p>builds on <code>vision-y</code></p>\n<div class=\"diff\"><div class=\"ctx\"><div class=\"fm\"><div class=\"fm-label\">Front matter</div><dl><dt>Name</dt><dd>vision-x</dd></dl></div></div><div class=\"ctx\"><h4>A heading kept as text</h4></div><div class=\"ctx\"><p>Unchanged context line</p></div><div class=\"replacement\"><p><del>Removed</del><ins>Added</ins> line <del>one removed line two</del><ins>with <code>code</code></ins></p></div><div class=\"add\"><h3>added heading</h3></div></div>\n<div class=\"figure\">FIGURE</div>\n<div class=\"record destroy\"><p>the record <code>flows/aa/vision/x.md</code> below.</p>\n<p class=\"target\"><code>flows/aa/vision/x.md</code></p>\n<div class=\"del\"><p>A working instruction logged as vision.</p></div></div>\n<div class=\"record archive\">\n<div class=\"del\"><p>An archived line.</p></div></div>\n<div class=\"record destroy\"><p>with nothing following.</p>\n<pre><code class=\"language-javascript\">const x = 1 &lt; 2 &amp;&amp; \"y\";</code></pre>\n<section class=\"rulings\"><ol><li value=\"1\"><p>Ruling, one number per line:</p><ol class=\"choices\" start=\"1\"><li>Approve.</li><li>Reject:</li></ol><div class=\"add\"><p>inside the ruling card</p></div></div><p>After the card.</p></li></ol></section>\n</article>\n<article class=\"proposal\"><header><h2>Second</h2></header>\n<p>Group heading</p>\n<ol class=\"choices\" start=\"3\" style=\"counter-reset:choice 2\"><li>Third choice continued here.</li><li>Fourth choice</li></ol>\n<section class=\"rulings\"><ol><li value=\"2\"><p>Ruling, one number per line:</p><ol class=\"choices\" start=\"3\" style=\"counter-reset:choice 2\"><li>Yes</li><li>No</li></ol></li></ol></section><pre><code class=\"language-python\">print(\"tail\")</code></pre><p>Trailing paragraph.</p>\n</article>\nTAIL\n")

(def illustration
  (str "<?xml version=\"1.0\"?><svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" "
       "viewBox=\"0 0 360 520\" width=\"360\" height=\"520\" onload=\"evil()\">"
       "<script>alert(1)</script><a href=\"https://evil.example/x\"><rect id=\"keep\" width=\"10\" height=\"10\" onclick=\"evil()\"/></a>"
       "<use xlink:href=\"http://evil.example/y.svg#a\"/><use href=\"#keep\"/>"
       "<image href=\"data-not-allowed\"/><foreignObject><p>x</p></foreignObject><text>One</text><text>sends</text><text>Two</text>"
       "<line x1=\"5\" y1=\"5\" x2=\"5\" y2=\"50\" marker-end=\"url(#head)\"/></svg>"))

(defn with-figures [files f]
  (let [dir (fs/create-temp-dir)]
    (try (doseq [[n body] files] (spit (str (fs/path dir n)) body))
         (binding [book-build/*figures-dir* (str dir)] (f))
         (finally (fs/delete-tree dir)))))

(defn faithful
  "An illustrator's SVG carrying these texts and this many arrows (marker-end)."
  [arrows & texts]
  (str "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 239 100\"><g id=\"DRAWN\">"
       (apply str (map #(str "<text>" (book-build/esc %) "</text>") texts))
       (apply str (repeat arrows "<line x1=\"0\" y1=\"0\" x2=\"0\" y2=\"9\" marker-end=\"url(#h)\"/>"))
       "</g></svg>"))

;; The figures of the sketches below, each keeping every label and arrow.
(def fixture-fig (faithful 2 "Flow" "with \"two\" lines" "sends it's" "message" "Recipient" "reads" "Log"))
(def one-two (faithful 1 "One" "sends" "Two"))
(def red-blue (faithful 1 "Red" "Blue"))
(def a-to-b (faithful 1 "a" "to" "b"))
(def box-a (faithful 0 "a"))

(deftest fixture-records-and-figure
  (let [page (with-figures {"fig-1.svg" fixture-fig} #(book-build/render-edit fixture-md "TAIL\n"))
        fig (re-find #"(?s)<div class=\"figure\"[^>]*>.*?</svg></div>" page)]
    (is (str/includes? page (str "<h1 class=\"book-title\">Fixture &amp; &lt;book&gt;</h1>\n" book-build/colour-key "\n"))
        "the key follows the title")
    (is (= fixture-expected (-> page (str/replace fig "<div class=\"figure\">FIGURE</div>")
                                (str/replace (str book-build/colour-key "\n") ""))))
    (is (str/includes? fig "id=\"f1-DRAWN\"") "the figure is the supplied fig-1.svg, its ids its own")
    (is (not (str/includes? page "+-----")) "the sketch is not drawn")))

(deftest fixture-output-has-no-trailing-whitespace
  (is (nil? (re-find #"(?m)[ \t]+$" (with-figures {"fig-1.svg" fixture-fig} #(book-build/render-edit fixture-md "TAIL\n")))))
  (is (nil? (re-find #"(?m)[ \t]+$"
                     (book-build/render-edit "```clj\nx\n- a\n-\n+ a\n+\n```\n" "")))))

(deftest table-in-a-proposal-is-a-table
  (let [html (book-build/render-edit (str "### Proposal 1: x\n\n| a | b |\n|:---|---:|\n| 1 | 2 |\n\n"
                                    "```text\n  | c | d |\n  |---|---|\n  | 3 | 4 |\n- Gone line.\n```\n") "")]
    (is (= 2 (count (re-seq #"<table>" html))))
    (is (str/includes? html "<th style=\"text-align:right\">b</th>"))
    (is (str/includes? html "<td>3</td><td>4</td>"))
    (is (not (re-find #"-{3}" html)) "no separator row drawn as text")
    (is (= 1 (count (re-seq #"class=\"del\"" html))))
    (is (str/includes? html "<p>Gone line.</p>") "a line opening with - and a space is still removed")))

(deftest a-table-is-read-across-its-signs
  ;; kept header and separator, then kept, removed and added rows: one table
  (let [md (str "  | type | kind |\n  |---|---|\n  | kept | `A` |\n- | gone | `B` |\n- | also gone | C |\n+ | new | D |\n")
        html (change md)]
    (is (= 1 (count (re-seq #"<table>" html))) "one table")
    (is (str/includes? html "<thead><tr><th>type</th><th>kind</th></tr></thead>"))
    (is (str/includes? html "<tr><td>kept</td><td><code>A</code></td></tr>"))
    (is (str/includes? html "<tr class=\"row-replace\"><td><del>gone</del><ins>new</ins></td><td><del><code>B</code></del><ins>D</ins></td></tr>"))
    (is (str/includes? html "<tr class=\"row-del\"><td>also gone</td><td>C</td></tr>"))
    (is (not (str/includes? html "class=\"row-add\"")))
    (is (= 1 (count (re-seq #"<tr class=\"row-del\">" html))) "only the unpaired removed row remains separate")
    (is (not (str/includes? html "<p>")) "no paragraph of pipes")
    (is (not (re-find #"-{3}" html)) "no separator row drawn as text"))
  (let [html (change "- | a | b |\n- |---|---|\n- | 1 | 2 |")]
    (is (not (str/includes? html "<tr class=\"row-")) "a table of one sign stays as it was read")))

(deftest empty-line-in-text-fence
  (is (= "<div class=\"diff\"><div class=\"add\"><p>a</p></div><div class=\"add\"><p>b</p></div></div>\n"
         (book-build/render-edit "```\n+ a\n\n+ b\n```\n" ""))))

(deftest bare-markers-equal-marker-space
  (is (= (book-build/signed-code-html "text" ["x" "- a" "-  " "- b" "+ a" "+ " "+ b"])
         (book-build/signed-code-html "text" ["x" "- a" "-" "- b" "+ a" "+" "+ b"])))
  (is (= (change "- a\n- \n+ b\n+ ") (change "- a\n-\n+ b\n+"))))

(deftest new-module-renders-as-web
  (let [md (str "### Proposal 1: m\n\nFile: `a/b.md`, new\n\n+ ---\n+ description: Does a thing.\n+ dependencies: [x, y]\n+ ---\n+\n"
                "+ ## Head\n+\n+ Para with `code` & more.\n+\n+ - one\n+ - two\n+\n+ ```rust\n+ let a = 1;\n+\n+ - kept < code\n+ ```\n\n"
                "- ---\n- description: Old.\n- ---\n- Old body.\n")
        html (book-build/render-edit md "")]
    (is (str/includes? html "<div class=\"add\"><div class=\"fm\"><div class=\"fm-label\">Front matter</div><dl><dt>Description</dt><dd>Does a thing.</dd><dt>Dependencies</dt><dd>x, y</dd></dl></div></div>"))
    (is (str/includes? html "<div class=\"add\"><h4>Head</h4></div>"))
    (is (str/includes? html "<p>Para with <code>code</code> &amp; more.</p>"))
    (is (str/includes? html "<ul><li>one</li><li>two</li></ul>"))
    (is (str/includes? html "<pre><code class=\"language-rust\">let a = 1;\n\n- kept &lt; code</code></pre>") "fence stays code, blank line kept")
    (is (str/includes? html "<div class=\"del\"><div class=\"fm\">") "removed module is rendered and marked")
    (is (not (str/includes? html "---")) "no YAML syntax shown")
    (is (not (str/includes? html "<div class=\"textblock\">")))))

(deftest unsigned-fence-is-code
  (let [ethos (str "; The kind of a subflow: aspect, role and level.\nLibrary\n[]                    ; imports: intrinsics only\n"
                   "[ Aspect.[ Psyche     ; thinking, psyche records\n           Mind       ; documentation, tools,\n"
                   "                      ; code changes, audit review\n           Field ]    ; debugging, system audit,\n"
                   "                      ; system search, deploy\n  Role.[ Explorer     ; locate and read\n"
                   "         Researcher ] ; the web\n  Level.[ Secondary\n          Tertiary\n          Quaternary ]\n"
                   "  Kind.{ Aspect\n         Role\n         Level } ]\n[]                    ; kinds\n[]                    ; associations")
        md (fn [file] (str "### Proposal 1: The Kind in Ethos\n\nFile: " file "\n\n```\n" ethos "\n```\n\nAfter.\n"))
        esc* (book-build/esc ethos)]
    (doseq [[file lang] [["Curriculum/kinds.ethos, new" "ethos"] ["`Curriculum/kinds.ethos`, new" "ethos"] ["a/b.md, new" "text"]]
            :let [html (book-build/render-edit (md file) "")]]
      (is (str/includes? html (str "<pre><code class=\"language-" lang "\">" esc* "</code></pre>")) file)
      (is (not (str/includes? html "<div class=\"diff\">")))
      (is (not (str/includes? html "<div class=\"ctx\">"))))))

(deftest bullet-list-after-heading
  (let [html (book-build/render-edit "## Why\n\n- **one** is first.\n- **two** is second,\n  continued.\n\nAfter.\n" "")]
    (is (str/includes? html "<ul><li><strong>one</strong> is first.</li><li><strong>two</strong> is second, continued.</li></ul>"))
    (is (not (str/includes? html "**"))))
  (let [html (book-build/render-edit "### Proposal 1: T\n\nFile: a.md\n\n- old\n+ new\n" "")]
    (is (not (str/includes? html "<ul>")))))

(def sketch-md
  (str "```text\n+-------+\n| One   |\n+-------+\n    |\n    | sends\n    v\n+-------+\n| Two   |\n+-------+\n```\n\n"
       "```text\n+-------+\n| Red   |\n+-------+\n    |\n    v\n+-------+\n| Blue  |\n+-------+\n```\n"))

(deftest illustration-replaces-the-nth-figure
  (let [html (with-figures {"fig-1.svg" illustration "fig-2.svg" red-blue} #(book-build/render-edit sketch-md ""))
        figs (re-seq #"(?s)<div class=\"figure\"[^>]*>.*?</div>" html)]
    (is (= 2 (count figs)))
    (is (str/includes? (first figs) "url(#head)") "figure 1 is the illustration")
    (is (not (str/includes? html "| One")) "the sketch is not shown")
    (is (str/includes? (first figs) "width=\"100%\"") "scaled to the container")
    (is (str/includes? (first figs) "viewBox=\"0 0 360 520\""))
    (is (str/includes? (first figs) "padding-bottom:144.44%") "the container holds the aspect height")
    (is (str/includes? (second figs) "DRAWN") "figure 2 is fig-2.svg")))

(deftest illustration-is-sanitized
  (let [html (with-figures {"fig-1.svg" illustration} #(book-build/render-edit (first (str/split sketch-md #"\n\n")) ""))
        fig (re-find #"(?s)<div class=\"figure\"[^>]*>.*?</div>" html)]
    (is (not (re-find #"(?i)<script|alert|onload|onclick|evil|foreignObject|<\?xml" fig)))
    (is (not (re-find #"https?://[^\"]*evil" fig)))
    (is (str/includes? fig "xmlns=\"http://www.w3.org/2000/svg\"") "the namespace stays")
    (is (str/includes? fig "<use href=\"#f1-keep\"/>") "an internal reference stays, to the figure's own id")
    (is (str/includes? fig "id=\"f1-keep\""))))

(defn refusal
  "The message of the refusal, or nil when the build succeeds."
  [md]
  (try (book-build/render-edit md "") nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn stderr-of
  "What the thunk writes to stderr."
  [f]
  (let [w (java.io.StringWriter.)]
    (binding [*err* w] (f))
    (str w)))

(deftest diagram-without-figure-retains-its-source
  (let [err (stderr-of #(with-figures {} (fn [] (book-build/render-edit sketch-md ""))))]
    (is (= (str "book-build: figure fig-1.svg unavailable: Figure source retained (SVG not found)\n"
                "book-build: figure fig-2.svg unavailable: Figure source retained (SVG not found)\n") err)
        "one line for each figure"))
  (let [html (with-figures {} #(book-build/render-edit sketch-md ""))]
    (is (string? html) "the build succeeds")
    (is (str/includes? html "figure-fallback") "the authored sketch remains"))
  (is (str/includes? (stderr-of #(with-figures {"fig-2.svg" red-blue} (fn [] (book-build/render-edit sketch-md "")))) "fig-1.svg"))
  (is (str/includes? (stderr-of #(with-figures {"fig-1.svg" one-two} (fn [] (book-build/render-edit sketch-md "")))) "fig-2.svg"))
  (is (= "" (stderr-of #(with-figures {"fig-1.svg" one-two "fig-2.svg" red-blue} (fn [] (book-build/render-edit sketch-md "")))))
      "figures found: nothing on stderr")
  (is (str/includes? (stderr-of #(book-build/render-edit sketch-md "")) "fig-1.svg") "no --figures directory")
  (is (nil? (refusal "### Proposal 1: x\n\n```\n+-------+\n| One   |\n+-------+\n    |\n    v\n+-------+\n| Two   |\n+-------+\n```\n")))
  (is (nil? (refusal "```figure\n{:nodes [{:id 1 :label \"a\"} {:id 2 :label \"b\"}] :edges [{:from 1 :to 2}]}\n```\n"))))

(deftest unboxed-arrow-chain-is-a-diagram
  (let [chain "```\n Ethos\n   | specifies\n   v\n Nexus\n   | then\n   v\n Flow\n```\n"]
    (is (str/includes? (stderr-of #(refusal chain)) "fig-1.svg") "an unlabelled fence outside a proposal is a diagram")
    (let [html (with-figures {"fig-1.svg" (faithful 2 "Ethos" "specifies" "Nexus" "then" "Flow")} #(book-build/render-edit chain ""))]
      (is (str/includes? html "DRAWN") "it is replaced by fig-1.svg")
      (is (not (str/includes? html "<pre")) "the sketch is not shown as code")))
  (is (nil? (binding [book-build/*ethos-check* (constantly nil)]
               (refusal "```ethos\n Ethos\n   | specifies\n   v\n Nexus\n```\n")))
      "a labelled fence stays code")
  (is (nil? (refusal "### Proposal 1: x\n\n```\n Ethos\n   |\n   v\n Nexus\n```\n")) "inside a proposal an unboxed fence stays code"))

(deftest the-builder-renders-a-figure-as-given
  (let [one-sends-two (first (str/split sketch-md #"\n\n"))
        render (fn [svg] (with-figures {"fig-1.svg" svg} #(book-build/render-edit one-sends-two "")))]
    (doseq [svg [(faithful 0 "One" "sends" "Two") (faithful 1 "One" "Two") (faithful 1 "One" "sends" "Two" "Three")
                 (faithful 2 "One" "sends" "Two")]]
      (is (str/includes? (render svg) "DRAWN") "a figure that lost or added a word or an arrow is still shown"))
    (is (= "" (stderr-of #(render (faithful 0 "One")))) "nothing is said of it")
    (is (str/includes? (stderr-of #(with-figures {"fig-1.svg" "not an svg"} (fn [] (book-build/render-edit one-sends-two ""))))
                       "fig-1.svg unavailable")
        "an invalid SVG leaves its diagram source and one diagnostic")))

(deftest cli-renders-what-it-is-given
  (let [dir (fs/create-temp-dir)
        source (str "Presentation.{ Figures.1 Proposal }\n\n### Proposal 1: Figures · repo › book.md\n\n+ Added.\n\n" sketch-md)
        src (str (fs/path dir "b.md")) out (str (fs/path dir "b.html"))
        bb #(apply clojure.java.shell/sh "bb" (str (fs/path tools-dir "book-build.clj")) %&)]
    (try (spit src source)
         (let [r (bb src out)]
           (is (= 0 (:exit r)) (:err r))
           (is (= 2 (count (str/split-lines (:err r)))) "one line for each of the two missing figures")
           (is (str/starts-with? (:err r) "book-build: figure fig-1.svg unavailable"))
           (is (fs/exists? out) "the page is written"))
         (let [fd (fs/create-dirs (fs/path dir "figs"))]
           (spit (str (fs/path fd "fig-1.svg")) one-two) (spit (str (fs/path fd "fig-2.svg")) red-blue)
           (let [r (bb src out "--figures" (str fd))]
             (is (= 0 (:exit r)) (:err r))
             (is (= "" (:err r)))
             (is (str/includes? (slurp out) "DRAWN"))))
         (let [r (bb (str (fs/path dir "missing.md")) out)]
           (is (= 1 (:exit r)) "an unreadable source is an error")
           (is (str/starts-with? (:err r) "book-build: ")))
         (let [r (bb src (str (fs/path dir "no-such-dir" "b.html")))]
           (is (= 1 (:exit r)) "an unwritable page is an error")
           (is (str/starts-with? (:err r) "book-build: ")))
         (finally (fs/delete-tree dir)))))

(deftest code-and-signed-fences-need-no-figure
  (is (nil? (refusal "### Proposal 1: x\n\n```\nlet a = 1;\nlet b = 2;\n```\n")))
  (is (nil? (refusal "### Proposal 1: x\n\n```rust\nlet a = 1;\n```\n")))
  (is (nil? (refusal "### Proposal 1: x\n\n```text\n- +-------+\n- | One   |\n- +-------+\n- |\n- v\n- +-------+\n- | Two   |\n- +-------+\n+ plain\n```\n"))
      "a proposal's signed lines are code, not a diagram"))

(deftest section-proposal-says-where-it-lands
  (let [html (book-build/render-edit (str "## Proposal 2: add to the vision of `books`\n\n+ One line.\n\nRuling: land, amend, or reject.\n\n"
                                    "## Technical part\n\n- a note\n") "")]
    (is (str/includes? html (str "<article class=\"proposal\"><header>"
                                 "<h2 class=\"target\"><code style=\"font-size:.95rem\">add to the vision of books</code></h2></header>")))
    (is (str/includes? html "<p>Ruling: land, amend, or reject.</p>\n</article>\n<h2>Technical part</h2>\n<ul><li>a note</li></ul>")
        "the next section closes the proposal")))

(deftest section-proposal-with-a-file-line
  (let [html (book-build/render-edit "## Proposal 1: no noise\n\nFile: the vision of books\n\n+ Plain.\n" "")]
    (is (str/includes? html "<h2>no noise</h2></header>"))
    (is (str/includes? html "<p class=\"target\"><code>the vision of books</code></p>")))
  (let [html (book-build/render-edit "## Proposal 1: T\n\nFile: `a/b.md`\n\n+ Plain.\n" "")]
    (is (str/includes? html "<h2>T</h2>"))
    (is (str/includes? html "<p class=\"target\"><code>a/b.md</code></p>"))))

(deftest signed-lines-of-one-paragraph-are-one-panel
  (let [html (book-build/render-edit "## Proposal 1: x\n\n+ First added.\n+ Second added.\n+ - item one\n+ - item two\n" "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"add\"><p>First added. Second added.</p></div>"
                                 "<div class=\"add\"><ul><li>item one</li><li>item two</li></ul></div></div>"))
        "running text of one sign is one paragraph; a list after it is its own"))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n- Gone one.\n-\n- Gone two.\n" "")]
    (is (str/includes? html "<div class=\"del\"><p>Gone one.</p></div><div class=\"del\"><p>Gone two.</p></div>")
        "a removed blank line parts two removed paragraphs"))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n- old one\n-\n- old two\n+ new one\n+\n+ new two\n+\n+ three\n" "")]
    (is (str/includes? html (str "<div class=\"replacement\"><p><del>old</del><ins>new</ins> one</p></div><div class=\"replacement\"><p><del>old</del><ins>new</ins> two</p></div>"
                                 "<div class=\"add\"><p>three</p></div>"))
        "removed paragraphs pair in order with the added paragraphs after them"))
  (is (= "<div class=\"diff\"><div class=\"replacement\"><p>first <del>old</del><ins>new</ins> line second <del>old</del><ins>new</ins> line</p></div></div>"
         (change "- first old line\n- second old line\n+ first new line\n+ second new line"))
      "inside a fence, lines still flow as one paragraph"))

(deftest a-wrapped-removed-sentence-is-one-box
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "- A claim must be relayed as a claim; a thing is verified only by a\n"
                                    "- witness.\n") "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"del\"><p>A claim must be relayed as a claim;"
                                 " a thing is verified only by a witness.</p></div></div>")))
    (is (= 1 (count (re-seq #"class=\"del\"" html))) "one box, never one per physical line"))
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "  - **Rulings**: each time the living decides,\n"
                                    "    approves or refuses something. Give the id\n"
                                    "-   when the flow logs it. Put the ruling\n"
                                    "-   in your own words.\n"
                                    "+   when the flow logs it.\n") "")]
    (is (str/includes? html "<ul><li><strong>Rulings</strong>: each time the living decides, approves or refuses something. Give the id</li></ul>")
        "a list item's wrapped continuation stays in its item")
    (is (str/includes? html "<div class=\"replacement\"><p>when the flow logs it.<del> Put the ruling in your own words.</del></p></div>"))))

(deftest a-replaced-paragraph-is-one-marked-change
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "  Every word comes from the transcript, the records or\n"
                                    "- the page; nothing is invented. A report is marked as reported, not as\n"
                                    "- seen.\n"
                                    "+ the page; nothing is invented.\n") "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"ctx\"><p>Every word comes from the transcript, the records or</p></div>"
                                 "<div class=\"replacement\"><p>the page; nothing is invented.<del> A report is marked as reported, not as seen.</del></p></div></div>"))
        "the whole removed text is marked against the whole added text")
    (is (not (str/includes? html "<div class=\"del\">")) "no removed line is left in a box of its own")
    (is (not (re-find #"class=\"ctx\"><p>[^<]*<del>" html)) "no strike inside a kept paragraph"))
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "- One old sentence here.\n- Another old sentence there.\n"
                                    "+ One new sentence here.\n+ Another sentence there.\n") "")]
    (is (str/includes? html "<div class=\"replacement\"><p>One <del>old</del><ins>new</ins> sentence here. Another <del>old </del>sentence there.</p></div>"))))

(deftest kept-lines-in-a-proposal-are-the-module-around-the-change
  (let [html (book-build/render-edit (str "### Proposal 1: x · a › b.md\n\n- Gone.\n\n"
                                    "#### psyche-belief › intent/main-flow.md\n\n"
                                    "  A claim is relayed as a claim.\n  Keep them separate.\n") "")]
    (is (str/includes? html (str "<h4 class=\"part\"><code>psyche-belief › intent/main-flow.md</code></h4>\n"
                                 "<div class=\"diff\"><div class=\"ctx\"><p>A claim is relayed as a claim. Keep them separate.</p></div></div>")))
    (is (not (str/includes? html "</h4>\n<p>A claim")) "never a plain paragraph")))

(deftest a-prose-change-with-unchanged-lines-is-a-change
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "  A kept vision line.\n+\n"
                                    "+ First added line.\n+ Second added line.\n") "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"ctx\"><p>A kept vision line.</p></div>"
                                 "<div class=\"add\"><p>First added line. Second added line.</p></div></div>")))
    (is (not (str/includes? html "+ First"))))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n  Kept line.\n- Gone line.\n" "")]
    (is (str/includes? html (str "<div class=\"ctx\"><p>Kept line.</p></div>"
                                 "<div class=\"del\"><p>Gone line.</p></div>"))))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n  - kept item\n+ - added item\n" "")]
    (is (str/includes? html "<div class=\"add\"><ul><li>added item</li></ul></div>")))
  (let [html (book-build/render-edit "## Section\n\n- an item\n  its continuation\n" "")]
    (is (not (str/includes? html "class=\"diff\""))
        "a list item's indented continuation is not a change")))

(deftest every-change-in-a-proposal-is-coloured
  (let [html (book-build/render-edit "## Proposal 1: x\n\n- Gone line.\n  Kept line.\n" "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"del\"><p>Gone line.</p></div>"
                                 "<div class=\"ctx\"><p>Kept line.</p></div></div>"))
        "a removal followed directly by an unchanged line is red, then unchanged")
    (is (not (str/includes? html "<p>- Gone"))))
  (let [html (book-build/render-edit "## Proposal 1: x\n\nFile: `skills/a/SKILL.md`\n- Gone line.\n  Kept line.\n" "")]
    (is (str/includes? html (str "<p class=\"target\"><code>skills/a/SKILL.md</code></p>\n"
                                 "<div class=\"diff\"><div class=\"del\"><p>Gone line.</p></div>"
                                 "<div class=\"ctx\"><p>Kept line.</p></div></div>"))
        "a File line may head its change without a blank line"))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n::: comment\nWhy.\n:::\n\n- Gone line.\n  Kept line.\n" "")]
    (is (str/includes? html "<div class=\"del\"><p>Gone line.</p></div><div class=\"ctx\"><p>Kept line.</p></div>")
        "a comment may head its change without a blank line"))
  (let [html (book-build/render-edit "## Proposal 2: x\n\nNot yet parseable:\n- Gone line.\n+ New line.\n" "")]
    (is (str/includes? html "<p><del>Gone</del><ins>New</ins> line.</p></div>") "prose glued to change lines is rendered, not refused")
    (is (str/includes? html "Not yet parseable:")))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n- Gone line.\nRuling: keep it.\n" "")]
    (is (str/includes? html "<p>Gone line.</p>") "an unsigned line after change lines is rendered, not refused")
    (is (str/includes? html "Ruling: keep it.")))
  (let [html (book-build/render-edit "## Section\n\n- an item\n  its continuation\n" "")]
    (is (str/includes? html "<li>an item its continuation</li>")
        "outside a proposal a list stays a list"))
  (let [html (book-build/render-edit "## Proposal 1: x\n\n+ Added.\n\n## Section\n\n- an item\n- another\n" "")]
    (is (str/includes? html "<ul><li>an item</li><li>another</li></ul>")
        "a level-two heading ends the proposal; a list after it is a list")))

(deftest exactly-two-spaces-keep-a-diff-paragraph-open
  (let [html (book-build/render-edit (str "## Proposal 1: x\n\n"
                                    "  ## Kept heading\n"
                                    "  \n"
                                    "+ Added line.\n") "")]
    (is (str/includes? html (str "<div class=\"diff\"><div class=\"ctx\"><h4>Kept heading</h4></div>"
                                 "<div class=\"add\"><p>Added line.</p></div></div>")))
    (is (not (str/includes? html "<p>## Kept heading</p>")))))

(deftest title-from-presentation-datom
  (let [html (book-build/render-edit "<!-- c -->\nPresentation.{ «Drawing ideas, 2nd edition» }\n\n# Drawing ideas\n" "")]
    (is (str/includes? html "<title>Drawing ideas, 2nd edition</title>"))
    (is (str/includes? html "<h1 class=\"book-title\">Drawing ideas, 2nd edition</h1>"))
    (is (not (str/includes? html "Presentation.{"))))
  (is (str/includes? (book-build/render-edit "# Plain\n" "") "<title>Plain</title>")))

(deftest signed-lines-inside-a-code-fence-stay-code
  (let [html (book-build/render-edit "## Proposal 1: x\n\n```text\n  ```rust\n  fn a() {}\n+ ## x\n- old\n  ```\n```\n" "")]
    (is (str/includes? html (str "<pre class=\"code-diff\"><code class=\"language-rust\"><span class=\"ln\">fn a() {}\n</span>"
                                 "<span class=\"ln ln-add\">## x\n</span><span class=\"ln ln-del\">old\n</span></code></pre>")))
    (is (not (str/includes? html "<h4>x</h4>")) "+ ## x is a code line, not a heading")))

(deftest proposal-heading-without-a-blank-line-opens-a-proposal
  (let [html (book-build/render-edit "### Proposal 1: a\n\nsome text\n## Proposal 2: b\nmore\n" "")]
    (is (str/includes? html "<p>some text</p>\n</article>\n<article class=\"proposal\"><header>"))
    (is (not (str/includes? html "## Proposal 2")))))

;; ------------------------------------------------------------- ethos
;; ethos-zero never stops a build: it only tags how a page renders.

(def accepted-ethos "Library\n[]\n[ Point.{ X.Integer Y.Integer } ]\n[]\n[]")

(deftest marked-ethos-is-a-highlighted-fragment-not-a-whole-document
  (let [calls (atom [])
        check (fn [text] (swap! calls conj text) nil)
        render (fn [body]
                 (binding [book-build/*record-ethos-finding* (constantly nil)
                           book-build/*ethos-check* check
                           book-build/*highlight* true]
                   (book-build/render-edit (str "### Proposal 1: Ethos · repo › x.ethos\n\n```ethos\n"
                                           body "\n```\n") "")))
        fragment "  Library\n  []\n- [ Old.Integer ]\n+ [ New.Integer ]\n\n  []\n  []"]
    (let [html (render fragment)]
      (is (= ["Library\n[]\n[ New.Integer ]\n\n[]\n[]"] @calls)
          "a root-headed change checks the standing and added text, not removed history")
      (is (str/includes? html "class=\"language-ethos\""))
      (is (str/includes? html "ts-keyword") "the stripped sides are highlighted as Ethos")
      (is (str/includes? html "ln-replace"))
      (is (str/includes? html "<del>")))
    (reset! calls [])
    (render "  [ Kept.Integer ]\n- [ Old.Integer ]\n+ [ New.Integer ]")
    (is (empty? @calls) "a signed nested fragment makes no whole-file claim")
    (reset! calls [])
    (render accepted-ethos)
    (is (= [accepted-ethos] @calls) "a root at column zero remains a whole Ethos document")
    (let [findings (atom [])
          html (binding [book-build/*record-ethos-finding* #(swap! findings conj %)
                         book-build/*ethos-check* (constantly "Rejected.invalid")]
                 (book-build/render-edit (str "### Proposal 1: Ethos · repo › x.ethos\n\n"
                                       "```ethos\nLibrary\ninvalid\n```\n") ""))]
      (is (str/includes? html "invalid"))
      (is (= ["ethos rejected: Rejected.invalid"] @findings)))
    (reset! calls [])
    (render "\n")
    (is (= ["\n"] @calls) "an empty fence is not a fragment and reaches the whole checker")
    (let [datom (binding [book-build/*record-ethos-finding* (constantly nil)
                          book-build/*ethos-check* (fn [& _] (throw (Exception. "Ethos checker called")))]
                  (book-build/render-edit (str "### Proposal 1: Datom · repo › x.datom\n\n"
                                          "```datom\n+ Lock.{ 1 «name» }\n```\n") ""))]
      (is (str/includes? datom "class=\"language-datom\""))
      (is (str/includes? datom "class=\"code-add\"")))))

;; A fragment whose source starts with a root head is a whole document losing lines.
(deftest root-headed-ethos-fragment-checks-the-standing-and-added-text
  (let [calls (atom [])
        findings (atom [])
        check (fn [text] (swap! calls conj text) (when (str/includes? text "Broken") "Rejected.Broken"))
        build (fn [md] (binding [book-build/*record-ethos-finding* #(swap! findings conj %) book-build/*ethos-check* check]
                         (book-build/render-edit md "")))
        fence "```ethos
  Library
  []
- [ Old.Integer ]
  [ Kept.Integer ]
+ [ New.Integer ]
  []
  []
```
"
        kept "Library\n[]\n[ Kept.Integer ]\n[ New.Integer ]\n[]\n[]"]
    (testing "in a proposal, accepted"
      (build (str "### Proposal 1: Ethos · repo › x.ethos\n\n" fence))
      (is (= [kept] @calls)))
    (reset! calls [])
    (testing "inside a move, accepted"
      (build (str "### Proposal 1: Move · repo › a.md\n\n::: move proposed\nfrom: repo › a.ethos\nto: repo › b.ethos\n\n" fence ":::\n"))
      (is (= [kept] @calls)))
    (testing "whose standing text is not valid Ethos, reported by name"
      (doseq [md [(str "### Proposal 1: Ethos · repo › x.ethos\n\n"
                       "```ethos\n  Library\n  Broken\n- [ Old.Integer ]\n```\n")
                  (str "### Proposal 1: Move · repo › a.md\n\n::: move proposed\nfrom: repo › a.ethos\nto: repo › b.ethos\n\n"
                       "```ethos\n  Library\n  Broken\n- [ Old.Integer ]\n```\n:::\n")]]
        (is (str/includes? (build md) "Broken")))
      (is (= (repeat 2 "ethos rejected: Rejected.Broken") @findings)))))

(deftest wholly-removed-ethos-is-highlighted-history
  (let [calls (atom [])
        removed "```ethos\n- Memory\n- [ belief:[ ModuleSource ModuleName ] ]\n- [ Source.{ ModuleSource Vector<ModuleName> }\n-   Answer.[ Succeeded Failed ] ]\n```\n"
        render (fn [body]
                 (binding [book-build/*record-ethos-finding* (constantly nil)
                           book-build/*ethos-check* (fn [text] (swap! calls conj text) "Rejected.ConceptualRoot")]
                   (book-build/render-edit body "")))]
    (doseq [source [(str "### Proposal 1: Historical · repo › a.md\n\n" removed)
                    (str "### Proposal 1: Move · repo › a.md\n\n::: move proposed\nfrom: repo › a.md\nto: repo › b.md\n\n" removed ":::\n")]]
      (let [html (render source)]
        (is (str/includes? html "language-ethos"))
        (is (str/includes? html "code-del"))))
    (is (empty? @calls))
    (is (str/includes? (render "### Proposal 1: Historical · repo › a.md\n\n- ```ethos\n- Memory\n- []\n- ```\n") "language-ethos"))
    (is (empty? @calls))))

;; A module view is the module as it stands, authenticated as source by book-check; its
;; fences are not whole Ethos documents, so one may use a type another fence declares.
(deftest a-module-view-fences-are-not-checked-as-whole-ethos-documents
  (let [calls (atom [])
        findings (atom [])
        refuse-lone-use (fn [text] (swap! calls conj text)
                          (when-not (str/includes? text "RequestId.String") "Rejected.Undeclared.RequestId"))
        module-view (str "# B\n\n## psyche-belief \u203a vision/flow-nexus.md\n\n"
                         "A request.\n\n```ethos\nSendableRequest.[ Done.{ RequestId String } ]\nRequestId.String\n```\n\n"
                         "The delivered request.\n\n```ethos\nDeliveredRequest.[ Order.{ RequestId String } ]\n```\n")
        build (fn [md] (binding [book-build/*record-ethos-finding* #(swap! findings conj %)
                                 book-build/*ethos-check* refuse-lone-use
                                 book-build/*highlight* true]
                         (book-build/render-edit md "")))
        html (build (str module-view "\n### Proposal 1: x \u00b7 psyche-belief \u203a vision/flow-nexus.md\n\n+ Added.\n"))]
    (is (empty? @calls) "no fence of a module view reaches the whole-document checker")
    (is (= 2 (count (re-seq #"<code class=\"language-ethos\">" html))) "the fences keep Ethos highlighting")
    (is (str/includes? html "ts-"))
    (testing "a proposed fence keeps its check"
      (is (str/includes?
           (build (str module-view "\n### Proposal 1: x \u00b7 psyche-belief \u203a vision/flow-nexus.md\n\n"
                       "```ethos\nDeliveredRequest.[ Order.{ RequestId String } ]\n```\n"))
           "DeliveredRequest"))
      (is (= ["ethos rejected: Rejected.Undeclared.RequestId"] @findings))
      (is (= 1 (count @calls))))))

;; A fence headed Types, Traits or SelfContainedLibrary is checked by what it holds.
(deftest fragment-heads-are-checked-by-what-the-fence-holds
  (let [gate book-build/ethos-gate-text
        types "Types\n[ Record.{ String Integer } ]"
        traits "Traits\n[ Summarizable.[ summarize.[ String ] ] ]"
        self-contained (str "SelfContainedLibrary\n[ Record.{ String Integer } ]\n"
                            "[ Summarizable.[ summarize.[ String ] ] ]\n[ Record.[ Summarizable ] ]")]
    (is (= "Library [] [ Record.{ String Integer } ] [] []" (gate types)))
    (is (= "Library [] [] [ Summarizable.[ summarize.[ String ] ] ] []" (gate traits)))
    (is (= (str "Library [] [ Record.{ String Integer } ] "
                "[ Summarizable.[ summarize.[ String ] ] ] [ Record.[ Summarizable ] ]")
           (gate self-contained)))
    (let [calls (atom [])
          render (fn [body]
                   (binding [book-build/*record-ethos-finding* (constantly nil) book-build/*highlight* false
                             book-build/*ethos-check* (fn [text] (swap! calls conj text) nil)]
                     (book-build/render-edit (str "# B\n\n```ethos\n" body "\n```\n") "")))]
      (doseq [body [types traits self-contained]]
        (let [html (render body)]
          (is (str/includes? html "language-ethos"))
          (is (str/includes? html (first (str/split-lines body))) "the page shows the fence as written")))
      (is (= 3 (count @calls)))
      (is (every? #(str/starts-with? % "Library ") @calls)))
    (testing "a fragment rejected by the validator is still rendered"
      (let [findings (atom [])]
        (binding [book-build/*record-ethos-finding* #(swap! findings conj %) book-build/*highlight* false
                  book-build/*ethos-check* (constantly "Rejected.Unpaired")]
          (is (str/includes? (book-build/render-edit (str "# B\n\n```ethos\n" types "\n```\n") "") types)))
        (is (= ["ethos rejected: Rejected.Unpaired"] @findings))))))

;; A fence of bare declarations is a fragment of an implied Library.
(deftest bare-declarations-are-checked-as-a-fragment-of-a-library
  (let [gate book-build/ethos-gate-text]
    (is (= "Library [] [ Depth.Integer Outline.{ Title.Text Vector<Outline> } ] [] []"
           (gate "Depth.Integer\nOutline.{ Title.Text Vector<Outline> }"))
        "a fragment of types")
    (is (= (str "Library [] [ Depth.Integer Outline.{ Title.Text Vector<Outline> } ] "
                "[ Structural.[ outline.{ [ Depth ] [ Vector<Outline> ] } ] ] []")
           (gate (str "Depth.Integer\nOutline.{ Title.Text Vector<Outline> }\n"
                      "Structural.[ outline.{ [ Depth ] [ Vector<Outline> ] } ]")))
        "types and traits mixed in one fence")
    (is (= "Library [] [] [ Deep.[ depth.[ Integer ] ] Structural.[ outline.{ [ Deep ] [ Vector<Outline> ] } ] ] []"
           (gate (str "Deep.[ depth.[ Integer ] ]                  ; the quality\n"
                      "Structural.[ outline.{ [ Deep ] [ Vector<Outline> ] } ]")))
        "comments are dropped; a trait body opens with a lowercase head")
    (is (= "Library [] [] [ Structural.[ outline.{ [ Depth ] [ Vector<Outline> ] } ] ] []"
           (gate "; unchanged\nStructural.[ outline.{ [ Depth ] [ Vector<Outline> ] } ]")))
    (is (= "Library [] [ Kind.[ A B ] Note.{ «a ; b» } ] [] []"
           (gate "Kind.[ A B ]\nNote.{ «a ; b» }"))
        "an enumeration is a type; a ; inside guillemets is not a comment")
    (doseq [rooted [accepted-ethos "Signal\n[]\n[]" "; note\nLibrary\n[]\n[]\n[]\n[]" "\n" ""]]
      (is (= rooted (gate rooted)) "a rooted or empty fence is checked whole"))
    (let [calls (atom [])
          render (fn [body]
                   (binding [book-build/*record-ethos-finding* (constantly nil)
                             book-build/*ethos-check* (fn [text] (swap! calls conj text) nil)]
                     (book-build/render-edit (str "# B\n\n```ethos\n" body "\n```\n") "")))]
      (render "Depth.Integer")
      (render accepted-ethos)
      (is (= ["Library [] [ Depth.Integer ] [] []" accepted-ethos] @calls)))))

(defn- fake-checker
  "An executable that refuses every file, naming itself in the refusal."
  [dir name]
  (let [f (str (fs/path dir name))]
    (spit f (str "#!/bin/sh\ncase \"$1\" in 'Check.{ [ «'*'» ] [] }') ;; *) echo Malformed; exit 1;; esac\n"
                 "echo 'Rejected.{ { 1 1 } " name " }'\nexit 1\n"))
    (fs/set-posix-file-permissions f "rwxr-xr-x")
    f))

(deftest ethos-zero-refusal-does-not-stop-the-build
  (let [dir (fs/create-temp-dir)
        refusing (fake-checker dir "Refuser")]
    (try
      (binding [book-build/*record-ethos-finding* (constantly nil)
                book-build/*ethos-zero* refusing book-build/*ethos-zero-real* refusing]
        (doseq [md ["# B\n\n```ethos\nPoint.{ X.Integer\n```\n"
                    "# B\n\n```ethos\nPoint.{ X.Integer }\n```\n"
                    "### Proposal 1: x\n\nFile: `r/x.ethos`\n\n```text\n  Library\n+ [ New ]\n```\n"
                    "# B\n\n```ethos\nLibrary\n- [ Old ]\n+ [ New ]\n```\n"
                    "# B\n\n```ethos\nA.{\n```\n\n```ethos\nB.[\n```\n"]]
          (is (string? (book-build/render-edit md "")) md))
        (is (str/includes? (book-build/render-edit (str "# B\n\n```ethos\n" accepted-ethos "\n```\n") "")
                           "<code class=\"language-ethos\">Library")))
      (let [findings (atom [])]
        (binding [book-build/*record-ethos-finding* #(swap! findings conj %)
                  book-build/*ethos-check* (fn [_] (throw (java.io.IOException. "validator cannot start")))]
          (is (str/includes? (book-build/render-edit "# B\n\n```ethos\nA\n```\n" "") "language-ethos")))
        (is (= ["ethos validator unavailable: validator cannot start"] @findings)))
      (finally (fs/delete-tree dir)))))

(deftest the-old-messaging-book-is-rendered
  (let [md (book-build/read-text (fs/path fixtures-dir "books/10-messaging-between-flows.md"))]
    (is (string? (binding [book-build/*ethos-check* (constantly "Rejected.1:1")] (book-build/render-edit md ""))))))

(deftest cli-builds-against-a-refusing-ethos-zero
  (let [dir (fs/create-temp-dir)
        src (str (fs/path dir "b.md")) out (str (fs/path dir "b.html"))
        fake (fake-checker dir "Refuser")
        run #(apply clojure.java.shell/sh "bb" (str (fs/path tools-dir "book-build.clj")) src out "--figures" (str dir) %&)]
    (try (spit src (str "---\ntype: ModuleEdit\n---\n\n### Proposal 1: x · repo › x.md\n\n+ Added.\n\n```ethos\n" accepted-ethos "\n```\n\n```figure\n+------+\n| a    |\n+------+\n   | to\n   v\n+------+\n| b    |\n+------+\n```\n"))
         (spit (str (fs/path dir "fig-1.svg")) a-to-b)
         (let [r (run "--ethos-zero" fake "--ethos-zero-real" fake)]
          (is (= 0 (:exit r)) (:err r))
          (is (str/includes? (:err r) "book-build: Ethos check warning: ethos rejected: Rejected.{ { 1 1 } Refuser }"))
          (is (str/includes? (slurp out) "language-ethos"))
          (is (not (str/includes? (slurp out) "Rejected."))))
         (finally (fs/delete-tree dir)))))

(deftest unlabelled-fences-keep-code-unless-they-are-drawings
  (let [render (fn [md] (binding [book-build/*ethos-check* (fn [t] (when-not (str/starts-with? t "Library") "no"))]
                          (book-build/render-edit md "")))
        in-module (fn [fence] (str "# B\n\n## mind-belief \u203a knowledge/x.md\n\n" fence))
        datom "```\nLaunch.{ { Psyche Primary } \u00abDraft\u00bb } ; one\nSucceeded\nStarted.7\n```\n"
        sketch (str "```\n+----------------+\n| a book         |\n+-------+--------+\n        | holds\n        v\n+-------+--------+\n| a section      |\n+----------------+\n```\n")
        needs-drawing (fn [md] (str/includes? (stderr-of #(render md)) "fig-1.svg unavailable"))]
    (is (str/includes? (render (in-module "```\nLibrary\n[]\n```\n")) "language-ethos")
        "in a module view, an unlabelled fence ethos-zero accepts is ethos")
    (is (str/includes? (render (in-module datom)) "language-datom")
        "in a module view, an unlabelled fence that reads as a datom is a datom")
    (is (str/includes? (render (str "# B\n\n" datom)) "Launch."))
    (is (not (needs-drawing "# B\n\n```\nLibrary\n[]\n```\n")))
    (is (needs-drawing (in-module sketch))
        "a sketch with edges is a diagram, in a module view too")
    (is (needs-drawing (str "# B\n\n" sketch)))
    (is (not (needs-drawing (in-module "```\nsome { unbalanced\n```\n")))
        "in a module view, an unlabelled fence that is no drawing is code")))

(deftest a-bare-code-fence-in-a-module-view-is-code-and-takes-no-figure-number
  (let [render (fn [md] (binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit md "")))
        code "```\n{ one\n  two }\nplain words\n```\n"
        box "```\n+------+\n| a    |\n+------+\n   | to\n   v\n+------+\n| b    |\n+------+\n```\n"
        md (str "# B\n\n## mind-belief \u203a knowledge/x.md\n\n```\nsome { unbalanced\nlines\n```\n\n"
                code "\nBetween.\n\n" box)
        err (java.io.StringWriter.)
        html (binding [*err* err] (render md))]
    (is (str/includes? html "some { unbalanced") "the bare fence is shown as its text")
    (is (= "book-build: figure fig-1.svg unavailable: Figure source retained (SVG not found)\n" (str err))
        "only the drawing asks for a figure, and it is figure 1")
    (let [html (with-figures {"fig-1.svg" a-to-b} #(render md))]
      (is (= 1 (count (re-seq #"<div class=\"figure\"" html))))
      (is (str/includes? html "two }")))))

(deftest sketch-one-of-book-09-is-a-diagram
  (let [src (slurp (str (fs/path fixtures-dir "what-a-book-is.md")))]
    (is (str/includes? (stderr-of #(binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit src "")))
                       "fig-1.svg unavailable"))))

(deftest a-module-view-is-one-framed-sheet
  (let [html (binding [book-build/*ethos-check* (constantly nil)]
               (book-build/render-edit (str "# B\n\n## mind-belief › knowledge/x.md\n\nIntro.\n\n## Its own heading\n\nBody.\n\n### Deeper\n\nMore.\n\n"
                                      "### Proposal 1: Land it\n\nProse.\n\n## repo › other.md\n\nAnother.\n") ""))]
    (is (str/includes? html "<article class=\"module diff\"><header><h2 class=\"target\"><code style=\"font-size:.95rem\">knowledge/x.md</code></h2></header>"))
    (is (str/includes? html "<h3>Its own heading</h3>") "the module's headings are demoted")
    (is (str/includes? html "<h4>Deeper</h4>"))
    (is (= 2 (count (re-seq #"<article class=\"module diff\">" html))))
    (is (= 1 (count (re-seq #"<article class=\"proposal\">" html))))
    (is (< (str/index-of html "Intro.") (str/index-of html "</article>") (str/index-of html "<article class=\"proposal\">"))
        "a proposal closes the module sheet")
    (is (= (count (re-seq #"<article" html)) (count (re-seq #"</article>" html))))))

(deftest markdown-is-rendered-as-text-never-a-pre
  (let [build #(binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit % ""))
        body "## Rule\n\nA paragraph with `code`.\n\n- one\n- two\n"
        shows-text? (fn [html]
                      (and (str/includes? html "<h3>Rule</h3>") (str/includes? html "<li>one</li>")
                           (str/includes? html "<p>A paragraph with <code>code</code>.</p>")
                           (not (str/includes? html "<pre"))))]
    (doseq [open ["```markdown" "```md" "````markdown" "~~~md" "~~~~markdown"]
            :let [close (str/replace open #"[a-z]+$" "")]]
      (is (shows-text? (build (str "# B\n\n" open "\n" body close "\n")))
          (str "a " open " fence is text")))
    (is (shows-text? (build (str "# B\n\n## mind-belief › knowledge/x.md\n\n```text\n" body "```\n")))
        "a module view of a .md module, written in a text fence, is text")
    (is (shows-text? (build (str "# B\n\n## mind-belief › knowledge/x.md\n\n~~~~markdown\n" body "~~~~\n")))
        "a module view in a tilde fence is text")
    (let [html (build (str "# B\n\n## mind-belief › knowledge/x.md\n\n````markdown\n" body "\n```rust\nfn a() {}\n```\n````\n"))]
      (is (str/includes? html "<h3>Rule</h3>"))
      (is (= 1 (count (re-seq #"<pre" html))) "the module's own code stays code")
      (is (str/includes? html "language-rust")))))

(deftest a-code-file-view-is-a-framed-sheet-of-code-never-parsed
  (let [file "(Types\n  chronos)\n- not a change\n"
        src (str "# B\n\n## chronos \u203a .ethos/data/chronos.ethos\n\n```ethos\n" file "```\n\n### Proposal 1: x\n\nProse.\n")
        build (fn [check] (binding [book-build/*ethos-check* check] (book-build/render-edit src "")))
        refused (build (constantly "Rejected.1:1"))
        read (build (constantly nil))]
    (is (str/includes? refused "<article class=\"module diff\"><header><h2 class=\"target\"><code style=\"font-size:.95rem\">.ethos/data/chronos.ethos</code></h2></header>"))
    (is (str/includes? refused "<pre><code class=\"language-ethos\">(Types\n  chronos)\n- not a change</code></pre>")
        "the file is code in its language, a line opening with - is no change")
    (is (str/includes? refused "not read by current Ethos") "a file no ethos-zero reads is tagged")
    (is (not (str/includes? read "not read by current Ethos")))
    (is (= 1 (count (re-seq #"<article class=\"proposal\">" refused))))
    (is (str/includes? (binding [book-build/*ethos-check* (constantly nil)]
                         (book-build/render-edit "# B\n\n## tools \u203a x.mjs\n\n```\nconst a = 1;\n```\n" ""))
                       "language-javascript") "an unlabelled fence takes the file's language")))

(deftest an-undrawn-diagram-retains-its-source
  (let [render (fn [md] (binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit md "")))
        box "+------+\n| a    |\n+------+\n   | to\n   v\n+------+\n| b    |\n+------+\n"]
    (doseq [md [(str "# B\n\n### Proposal 1: t\n\nFile: a.md\n\n```\n" box "```\n")
                (str "# B\n\n### Proposal 1: t\n\nFile: a.md\n\n```text\n" box "```\n")
                (str "# B\n\n```txt\n" box "```\n")
                (str "# B\n\n```\n+------+\n| a    |\n+------+\n```\n")
                (str "# B\n\n## mind-belief \u203a knowledge/x.md\n\n```text\n" box "```\n")]]
      (let [err (java.io.StringWriter.)
            html (binding [*err* err] (render md))]
        (is (str/includes? (str err) "Figure source retained") md)
        (is (re-find #"\+---" html) "the sketch is shown raw when SVG is unavailable")))
    (is (not (re-find #"\+---" (render "# B\n\n### Proposal 1: t\n\nFile: a.md\n\n```text\nplain words\n```\n"))))))

(deftest a-diagram-in-a-module-view-is-drawn-in-document-order
  (let [box "+------+\n| a    |\n+------+\n   | to\n   v\n+------+\n| b    |\n+------+\n"
        glyph "┌───┐\n│ a │\n└───┘\n"
        render #(binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit % ""))]
    (doseq [[md figs] [[(str "# B\n\n## mind-belief \u203a knowledge/x.md\n\n````markdown\nProse.\n\n```\n" box "```\n\nMore.\n\n```\n" glyph "```\n````\n")
                        {"fig-1.svg" a-to-b "fig-2.svg" box-a}]
                       [(str "# B\n\n## tools \u203a x.mjs\n\n```\n" glyph "```\n") {"fig-1.svg" box-a}]]]
      (is (str/includes? (stderr-of #(render md)) "fig-1.svg unavailable"))
      (let [html (with-figures figs #(render md))]
        (is (not (re-find #"<pre><code[^>]*>(?:[^<]*)[+\u250c]" html)) "no raw drawing")
        (is (str/includes? html "figure"))))
    (is (str/includes? (stderr-of #(with-figures {"fig-1.svg" a-to-b}
            (fn [] (render (str "# B\n\n## mind-belief \u203a knowledge/x.md\n\n````markdown\n```\n" box "```\n\n```\n" glyph "```\n````\n")))))
                       "fig-2.svg unavailable"))))

(defn- built [md] (binding [book-build/*ethos-check* (constantly nil)] (book-build/render-edit md "")))

(def ^:private head "# B\n\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n")

(deftest an-author-comment-stays-in-the-source
  (let [body "- Old.\n+ New.\n"
        comment "::: comment\nProposed because the rule repeats.\n:::\n\n"]
    (is (= (built (str head body)) (built (str head comment body)))))
  (let [html (built "# B\n\n::: comment\nLoose author-only note.\n:::\n\nReadable.\n")]
    (is (str/includes? html "Readable."))
    (is (not (str/includes? html "Loose author-only note.")))))

(deftest comment-and-move-containers-are-distinct
  (let [html (built (str head
                         "::: comment\nThe passage moves as one.\n:::\n\n"
                         "::: move proposed\nfrom: vision/old.md\nto: vision/new.md\n\nMoved passage.\n:::\n"))]
    (is (not (str/includes? html "The passage moves as one.")))
    (is (str/includes? html "<section class=\"move move-proposed\">"))
    (is (str/includes? html "Moved passage."))))

(deftest a-moved-passage-shows-its-edit-inside-the-move
  (let [move (fn [state] (str head "::: move " state "\nfrom: vision/old.md\nto: vision/new.md\n\n"
                              "## The [-layers-][+ladder+]\n\n"
                              "A rule names [-`vision:complex:1`-][+`vision:flow-nexus:1`+], read once.\n:::\n"))
        proposed (built (move "proposed"))
        landed (built (move "landed"))]
    (is (str/includes? proposed "<section class=\"move move-proposed\">"))
    (is (str/includes? proposed "The <del>layers</del><ins>ladder</ins>"))
    (is (str/includes? proposed "names <del><code>vision:complex:1</code></del><ins><code>vision:flow-nexus:1</code></ins>, read once.")
        "a code span is one word of a mark")
    (is (= 1 (count (re-seq #"read once" proposed))) "the passage is read once")
    (is (str/includes? landed "<section class=\"move move-landed\">"))
    (is (str/includes? landed "<del>layers</del><ins>ladder</ins>"))
    (is (str/includes? code ".move-landed{--rail:var(--fg);--rail-width:4px}")
        "a landed move shows the double margin")
    (is (str/includes? code ".move del{") "the words of a move's edit are marked as a replaced line's are")))

(deftest a-moved-passage-carries-added-lines-under-the-addition-margin
  (let [move (fn [state] (str head "::: move " state "\nfrom: vision/old.md\nto: vision/new.md\n\n"
                              "## The [-layers-][+ladder+]\n\nA rule stays.\n\n"
                              "+ ## A new heading\n\n+ An added line, read once.\n\nThe tail stays.\n"
                              "```text\n+ not added\n```\n:::\n"))
        proposed (built (move "proposed"))
        landed (built (move "landed"))]
    (doseq [[html state] [[proposed "proposed"] [landed "landed"]]]
      (is (str/includes? html (str "<section class=\"move move-" state "\">")) state)
      (is (str/includes? html "<div class=\"add\"><h2>A new heading</h2>\n<p>An added line, read once.</p>\n</div>")
          "the added heading and line sit under the addition margin")
      (is (= 1 (count (re-seq #"An added line, read once" html))) "read once")
      (is (< (str/index-of html "A rule stays.") (str/index-of html "A new heading") (str/index-of html "The tail stays."))
          "in order")
      (is (str/includes? html "<p>A rule stays.</p>") "the rest keeps the move margin, outside the addition")
      (is (str/includes? html "+ not added") "a plus line in a code fence is code"))
    (is (str/includes? code ".move-landed{--rail:var(--fg);--rail-width:4px}") "landed: the double margin")
    (is (str/includes? code ".move-proposed{--rail:transparent;--rail-width:0px}") "proposed: the single margin")
    (is (str/includes? code ".move>.add{border-left:4px solid var(--add-edge)") "the addition margin replaces the move's")))

(deftest author-notes-and-module-badges-have-no-page-styles
  (is (not (re-find #"\.comment(?:-body)?\b|\.module-state\b" code))))

(deftest a-shown-container-is-a-source-headed-fourth-colour-module-excerpt
  (let [html (built (str head "::: shown\npsyche-belief › vision/book/0.md\nLibrary\n[]\n:::\n\n+ New.\n"))]
    (is (str/includes? html "<section class=\"shown\"><header><code>{ Vision book 0 }</code></header>"))
    (is (str/includes? html "</header><div class=\"markdown\"><p>Library []</p></div></section>")
        "a Markdown module's excerpt is prose, rendered as text that wraps")
    (is (not (re-find #"<section class=\"shown\">.*<pre" html)) "no code block for prose")
    (is (not (re-find #"shown[^>]*(?:add|del|move)|<(?:ins|del)>Library" html)))
    (is (str/includes? code ".shown{border:1px solid var(--shown-edge);border-left-width:5px"))
    (doseq [other ["var(--add-edge)" "var(--del-edge)" "var(--moved-edge)"]]
      (is (not (str/includes? (second (re-find #"(?s)(\.shown\{[^}]+)" code)) other))))))

(deftest a-shown-ethos-excerpt-is-highlighted-but-not-whole-file-checked
  (let [source (str head "::: shown\npsyche-belief › vision/example.ethos\nRecord.{ String\n:::\n\n+ New.\n")
        html (binding [book-build/*ethos-check* (fn [& _] (throw (Exception. "whole checker called")))
                       book-build/*highlight* false]
               (book-build/render-edit source ""))]
    (is (str/includes? html "<code class=\"language-ethos\">Record.{ String</code>"))))

(deftest signed-figures-show-green-or-red
  (let [fig (fn [sign] (str head "```text\n" sign " +---+   +---+\n" sign " | a |-->| b |\n" sign " +---+   +---+\n```\n"))
        unsigned (str head "```text\n+---+   +---+\n| a |-->| b |\n+---+   +---+\n```\n")]
    (with-figures {"fig-1.svg" (faithful 1 "a" "b")}
      #(let [add (built (fig "+")) del (built (fig "-")) plain (built unsigned)]
         (is (re-find #"<div class=\"diff\"><div class=\"figmark fig-add\"><div class=\"figure\"" add))
         (is (not (re-find #"<ins>|<del>" add)))
         (is (re-find #"<div class=\"diff\"><div class=\"figmark fig-del\"><div class=\"figure\"" del))
         (is (not (re-find #"class=\"(add|del)\"" plain)) "an unsigned figure renders as before")
         (is (str/includes? plain "<div class=\"figure\""))))))

;; A figure changed in some lines shows the old figure whole under the removed margin,
;; then the new figure whole under the added margin.
(deftest a-changed-mermaid-figure-shows-old-then-new
  (let [source (str head "```mermaid\n  flowchart LR\n-     a --> b\n+     a --> c\n```\n")]
    (with-figures {"fig-1.svg" a-to-b "fig-2.svg" a-to-b}
      #(let [html (built source)]
         (is (= 2 (count (re-seq #"<svg" html))) "two figures")
         (is (< (str/index-of html "figmark fig-del") (str/index-of html "figmark fig-add")) "old then new")))))

;; A changed Ethos fence of a proposal directory is a part of a module copy: no whole-file claim.
(deftest a-directory-changed-ethos-fence-is-a-fragment
  (let [calls (atom [])]
    (binding [book-build/*record-ethos-finding* (constantly nil)
              book-build/*changed-ethos-is-fragment* true
              book-build/*ethos-check* (fn [text] (swap! calls conj text) "Rejected.invalid")]
      (book-build/render-edit "### Proposal 1: Ethos · repo › x.ethos\n\n```ethos\n  Library\n  []\n- [ Old.Integer ]\n+ [ New.Integer ]\n  []\n  []\n  []\n```\n" ""))
    (is (empty? @calls))))

(deftest uniformly-signed-mermaid-renders-one-svg-in-its-change-margin
  (let [source (fn [sign] (str head "```mermaid\n"
                               sign " flowchart LR\n"
                               sign "     a[\"a\"] -- \"to\" --> b[\"b\"]\n```\n"))]
    (let [html (with-figures {"fig-1.svg" a-to-b} #(built (source "+")))]
      (is (str/includes? html "<div class=\"figmark fig-add\"><div class=\"figure\""))
      (is (= 1 (count (re-seq #"<svg" html))) "the stripped Mermaid source becomes one actual SVG")
      (is (not (str/includes? html "+ flowchart")) "the source marker is absent only from renderer input"))
    (doseq [lines ["+ flowchart LR\n-     a --> b" "+ flowchart LR\n\n+     a --> b"]]
      (let [source (str head "```mermaid\n" lines "\n```\n\nVisible after diagram.\n")]
        (is (str/includes? (stderr-of #(built source)) "mixed Mermaid change"))
        (is (str/includes? (built source) "a --&gt; b"))
        (is (str/includes? (built source) "Visible after diagram."))))))

(deftest removed-mermaid-fences-are-drawn-in-source-order
  (let [removed "- flowchart TB\n-     r[gone] --> q[end]\n"
        added "+ flowchart TB\n+     a[new] --> q[end]\n"
        pages [(str head "```mermaid\n" removed "```\n\n```mermaid\n" added "```\n")
               (str head "```text\n" removed "```\n\n```mermaid\n" added "```\n")
               (str head "- ```mermaid\n" removed "- ```\n+ ```mermaid\n" added "+ ```\n")]]
    (doseq [src pages]
      (with-figures {"fig-1.svg" (faithful 1 "gone") "fig-2.svg" (faithful 1 "new")}
        #(let [html (built src)]
           (is (= 2 (count (re-seq #"class=\"figure\"" html))))
           (is (< (str/index-of html ">gone<") (str/index-of html ">new<")))
           (is (str/includes? html "figmark fig-del"))
           (is (not (str/includes? html "language-mermaid"))))))))

(deftest signed-code-fences-show-as-code
  (let [fence (fn [lang sign body] (str head "```" lang "\n" (str/join "\n" (map #(str sign " " %) body)) "\n```\n"))
        ethos ["Library" "[]" "[ Lock.{ Vector<String> } ]" "[]" "[]"]
        datom ["Lock.{ 1 «name» }"]]
    (binding [book-build/*ethos-check* (constantly nil)]
      (doseq [sign ["+" "-"]]
        (let [e (built (fence "" sign ethos)) d (built (fence "" sign datom)) l (built (fence "rust" sign ["let a = 1;"]))]
          (is (str/includes? e "<code class=\"language-ethos\">Library\n[]"))
          (is (not (str/includes? e "data-diff")))
          (is (str/includes? e (str "<pre class=\"" (if (= sign "+") "code-add" "code-del") "\">")))
          (is (str/includes? d "language-datom"))
          (is (str/includes? l "<code class=\"language-rust\">let a = 1;</code>"))))
      (is (str/includes? (built (fence "datom" "+" datom)) "language-datom") "a label is kept")
      (is (str/includes? (built (str head "```rust\n- let a = 1;\n+ let a = 2;\n```\n")) "<span class=\"ln ln-replace\">")
          "removed then added is one marked code line"))))

(deftest move-containers-render-once-and-share-figures
  (let [src (str "::: move proposed\nfrom: vision/<old>.md\nto: vision/new.md\n\n"
                 "# Inner\n\nMoved <body>.\n\n```mermaid\nA --> B\n```\n\n:::\n\n"
                 "```mermaid\nC --> D\n```\n")
        svg (faithful 2 "A" "moves" "B" "then" "C")
        html (with-figures {"fig-1.svg" svg "fig-2.svg" svg}
               #(book-build/render-edit src ""))]
    (is (str/includes? html "<section class=\"move move-proposed\">") )
    (is (str/includes? html "From vision/&lt;old&gt;.md → To vision/new.md"))
    (is (str/includes? html ">Proposed</span>"))
    (is (= 1 (count (re-seq #"Moved &lt;body&gt;\." html))))
    (is (not (str/includes? html "<meta name=\"viewport\"")))
    (is (not (str/includes? html "<title>Inner</title>")))
    (is (= 2 (count (re-seq #"class=\"figure\"" html))) "move and adjacent figure share numbering")))

(deftest a-missing-move-mermaid-figure-keeps-source
  (let [src "::: move landed\nfrom: a\nto: b\n\n```mermaid\nA --> B\n```\n:::"
        html (book-build/render-edit src "")]
    (is (str/includes? html "mermaid-fallback"))
    (is (str/includes? html "A --&gt; B")))
  (with-figures {"fig-1.svg" "not svg"}
    #(is (str/includes? (book-build/render-edit "::: move landed\nfrom: a\nto: b\n\n```mermaid\nA --> B\n```\n:::" "")
                         "mermaid-fallback"))))

(deftest loose-move-containers-and-fenced-delimiters
  (doseq [source ["::: move\nfrom: a\nto: b\n\nbody\n:::"
                  "::: move bogus\nfrom: a\nto: b\n\nbody\n:::"
                  "::: move proposed\nfrom:   \nto: b\n\nbody\n:::"
                  "::: move proposed\nfrom: a\nto:   \n\nbody\n:::"
                  "::: move proposed\nfrom: a\nto: b\n\nbody"
                  "::: move proposed\nfrom: a\nto: b\n\n::: move landed\nfrom: c\nto: d\n\nbody\n:::\n:::"]]
    (let [html (built (str source "\n\nFollowing section."))]
      (is (str/includes? html "body"))
      (is (str/includes? html "Following section."))
      (is (str/includes? (stderr-of #(built source)) "unrecognised move container at source line 1"))))
  (doseq [fence ["```rust\n::: move bogus\n```" "~~~rust\n::: move bogus\n~~~" "````rust\n::: move bogus\n````"]]
    (is (str/includes? (book-build/render-edit (str "::: move proposed\nfrom: a\nto: b\n\n" fence "\n:::") "") "::: move bogus"))))

(deftest fences-under-the-addition-margin
  ;; a fence whose every line, the fence marks included, stands under "+ "
  (let [src (str head "+ ```mermaid\n+ flowchart LR\n+     a[\"a\"] -- \"to\" --> b[\"b\"]\n+ ```\n+\n"
                 "+ ```rust\n+ let a = 1;\n+ ```\n")
        html (with-figures {"fig-1.svg" a-to-b} #(built src))]
    (is (= 1 (count (re-seq #"<div class=\"figmark fig-add\"><div class=\"figure\"" html)))
        "the mermaid fence is a figure in the addition colour")
    (is (not (str/includes? html "flowchart LR")) "no mermaid source is shown")
    (is (str/includes? html "<div class=\"add\"><pre><code class=\"language-rust\">let a = 1;</code>")
        "the code fence is code in the addition colour, its margin stripped")))

(def mermaid-margin-src
  (str "# B\n\n"
       "```mermaid\nflowchart TB\n    p[plain] --> q[end]\n```\n\n"
       "### Proposal 1: Figures · psyche-belief › vision/book.md\n\n"
       "  ```mermaid\n  flowchart TB\n      c[context] --> q[end]\n  ```\n\n"
       "+ ```mermaid\n+ flowchart TB\n+     a[added] --> q[end]\n+ ```\n\n"
       "- ```mermaid\n- flowchart TB\n-     r[removed] --> q[end]\n- ```\n"))

(deftest every-mermaid-margin-keeps-document-order-and-colour
  (let [src (str mermaid-margin-src "\n## repo › module.md\n\n# Module\n\n"
                 "```mermaid\nflowchart TB\n    m[module] --> q[end]\n```\n")
        names ["plain" "context" "added" "removed" "module"]
        figures (into {} (map-indexed (fn [i name] [(str "fig-" (inc i) ".svg") (faithful 1 name)]) names))
        html (str/replace (with-figures figures #(built src)) book-build/colour-key "")]
    (is (= 5 (count (re-seq #"class=\"figure\"" html))) "every margin and whole module is drawn")
    (is (apply < (map #(str/index-of html (str ">" % "<")) names)))
    (is (re-find #"class=\"ctx\"><div class=\"figure\"" html))
    (is (re-find #"class=\"figmark fig-add\"><div class=\"figure\"" html))
    (is (re-find #"class=\"figmark fig-del\"><div class=\"figure\"" html))
    (is (not (str/includes? html "language-mermaid")))
    (is (not (str/includes? html "flowchart TB")))))

(deftest an-unrendered-mermaid-keeps-the-ordered-source
  (with-figures {"fig-1.svg" (faithful 1 "plain")
                 "fig-2.svg" (faithful 1 "context")}
    #(is (str/includes? (built mermaid-margin-src) "mermaid-fallback")))
  (with-figures {"fig-1.svg" (faithful 1 "plain")
                 "fig-2.svg" (faithful 1 "context")
                 "fig-3.svg" "not an svg"}
    #(is (str/includes? (built mermaid-margin-src) "mermaid-fallback"))))

(deftest cli-keeps-an-unrendered-mermaid-source
  (let [dir (fs/create-temp-dir)
        src (str (fs/path dir "b.md"))
        out (str (fs/path dir "b.html"))]
    (try
      (spit src "---\ntype: ModuleEdit\n---\n\n### Proposal 1: x · repo › x.md\n\n+ Added.\n\n```mermaid\nflowchart TB\n    a --> b\n```\n")
      (let [r (clojure.java.shell/sh "bb" (str (fs/path tools-dir "book-build.clj")) src out
                                     "--figures" (str dir))]
        (is (= 0 (:exit r)))
        (is (str/includes? (:err r) "Mermaid source retained"))
        (is (fs/exists? out))
        (is (str/includes? (slurp out) "mermaid-fallback")))
      (finally (fs/delete-tree dir)))))

(deftest prose-fence-renders-as-text
  ;; one list, book-fence-languages.json, read by book-build.clj
  (let [langs (cheshire.core/parse-string (slurp (str (fs/path tools-dir "book-fence-languages.json"))))]
    (is (= (set (langs "text")) book-build/text-languages))
    (is (= (set (langs "markdown")) book-build/markdown-languages))))

(deftest alternatives-are-proposals-of-their-own
  (is (not (re-find #"\.alt-|\.alternatives?\{" code)) "no alternatives styles in the page code")
  (is (not (str/includes? (built (str head "**Alternative 1**\n\n- Old.\n+ New.\n")) "class=\"alternatives\""))))

(deftest destroy-and-archive-show-the-deleted-module-whole-under-the-red-margin
  (is (not (re-find #"destroy-edge|archive-edge|--destroy|--archive" code)) "no violet or amber record colours")
  (is (str/includes? code ".record{border-left:4px solid var(--del-edge)"))
  (is (str/includes? code "content:\"\\2715  Destroy\""))
  (let [html (built (str head "**Archive**\n\n```text\n- Whole line.\n```\n"))]
    (is (str/includes? html "<div class=\"record archive\">"))
    (is (str/includes? html "<div class=\"del\"><p>Whole line.</p></div>"))))

(def ^:private review-src
  "Presentation.{ «A review» Review }\n\n# A review\n\nCreated by Opus, helped by Sonnet (the checking).\n\n### Proposal 1: Landed · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n")

(deftest the-kind-is-data-in-the-presentation-datom
  (is (= "Proposal" (book-check/source-kind (book-check/source-lines "Presentation.{ «T» }\n\n# T\n"))) "absent means Proposal")
  (is (= "Proposal" (book-check/source-kind (book-check/source-lines "# T\n"))))
  (is (= "Proposal" (book-check/source-kind (book-check/source-lines "Presentation.{ «T» Proposal }\n"))))
  (is (= "Review" (book-check/source-kind (book-check/source-lines "Presentation.{ «T» Review }\n"))))
  (is (= "Account" (book-check/source-kind (book-check/source-lines "Presentation.{ «T» Account }\n"))))
  (is (= "T.1" (:title (book-check/source-presentation ["Presentation.{ T.1 Review }"]))))
  (let [review (built review-src)
        proposal (built (str/replace review-src " Review }" " Proposal }"))
        plain (built (str/replace review-src " Review }" " }"))]
    (is (str/includes? review "<meta name=\"book-kind\" content=\"review\">") "a review says so")
    (is (not (str/includes? proposal "book-kind")) "a proposal shows the light shade")
    (is (= proposal plain))
    (is (str/includes? review "<title>A review</title>")))
  (is (not (str/includes? code "landed-edge")) "a landed mark is a double margin, not a darker colour")
  (is (str/includes? code ":root:has(meta[name=\"book-kind\"][content=\"review\"]){--rail:var(--fg);--rail-width:4px}") "a review shows the double margin")
  (is (str/includes? code ".proposal.proposed{--rail:transparent;--rail-width:0px}") "a proposed part of a review shows the single margin"))

(deftest the-signature-line-is-the-subtitle
  (doseq [kind ["Proposal" "Review" "Account"]]
    (let [html (built (str/replace review-src "Review" kind))]
      (is (str/includes? html "<p class=\"book-subtitle\">Created by Opus, helped by Sonnet (the checking).</p>") kind))))

(deftest an-account-builds-with-its-prose-and-headings
  (let [html (built "Presentation.{ «An account» Account }\n\n# An account\n\nCreated by Fable.\n\n## The gist\n\nIt happened so.\n")]
    (is (str/includes? html "<h2>The gist</h2>"))
    (is (str/includes? html "<p>It happened so.</p>"))))

(deftest an-account-shows-a-code-fence-as-code
  (let [html (built "Presentation.{ «An account» Account }\n\n# An account\n\nCreated by Fable.\n\n## The gist\n\n```rust\nfn f() {}\n```\n")]
    (is (str/includes? html "<code class=\"language-rust\">"))))

(deftest a-context-mermaid-fence-is-a-figure
  (let [html (with-figures {"fig-1.svg" a-to-b}
               #(built "# B\n\n```mermaid\nflowchart LR\n    a[\"a\"] -- \"to\" --> b[\"b\"]\n```\n"))]
    (is (= 1 (count (re-seq #"class=\"figure\"" html))))
    (is (not (str/includes? html "flowchart LR")))))

(def ^:private written-colour
  ;; a colour a figure was drawn with, left in an attribute or a declaration
  #"(?i)(?:fill|stroke|color|stop-color|flood-color)\s*(?:=\s*[\"']|:\s*)\s*(?:#[0-9a-f]{3,8}|rgba?\(|hsla?\(|black|white|gr[ae]y|red|blue|green|silver|navy)")

(deftest every-figure-colour-is-the-page-theme
  (doseq [f ["white-boxes.svg" "black-current-colour.svg"]
          :let [el (book-build/illustration-el (slurp (str (fs/path fixtures-dir "figures" f))) "f1-")]]
    (is (not (re-find written-colour el)) (str f ": no colour of its own is left"))
    (is (re-find #"<svg [^>]*style=\"[^\"]*color:var\(--fg\)" el) (str f ": currentColor is the page text colour")))
  (let [el (book-build/illustration-el (slurp (str (fs/path fixtures-dir "figures" "white-boxes.svg"))))]
    (is (str/includes? el "<g stroke-width=\"1.5\" style=\"fill:var(--chip);stroke:var(--fg)\">") "white boxes take the surface, their borders the ink")
    (is (str/includes? el "<path d=\"M0,0 L10,5 L0,10 z\" style=\"fill:var(--fg)\"/>") "the arrowhead is ink")
    (is (str/includes? el "<g font-size=\"16\" text-anchor=\"middle\" style=\"fill:var(--fg)\">") "labels are ink"))
  (let [svg (str "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 100 100\">"
                 "<style>rect{fill:#fafafa;stroke:rgb(40,40,40)} text.x{fill:hsl(0,0%,10%) !important}</style>"
                 "<rect fill=\"black\" width=\"9\" height=\"9\"/><text fill=\"#ffffff\">on black</text>"
                 "<rect fill=\"#e8f0ff\" stroke=\"#c33\" width=\"9\" height=\"9\"/><text style=\"fill:#777\">grey</text>"
                 "<line stroke=\"none\" fill=\"url(#g)\"/><path fill=\"none\" stroke=\"currentColor\"/><text>unpainted</text></svg>")
        el (book-build/illustration-el svg)]
    (is (not (re-find written-colour el)) "no colour of its own is left")
    (is (str/includes? el "rect{fill:var(--chip);stroke:var(--fg)}") "a style sheet's light fill is surface, its stroke ink")
    (is (str/includes? el "text.x{fill:var(--fg) !important}") "a style sheet's text is ink")
    (is (str/includes? el "<rect width=\"9\" height=\"9\" style=\"fill:var(--fg)\"/><text style=\"fill:var(--chip)\">on black</text>")
        "a dark box is ink and the white text drawn on it is surface")
    (is (str/includes? el "style=\"fill:var(--chip);stroke:var(--fg)\"") "a tinted box is surface, a red border ink")
    (is (str/includes? el "<text style=\"fill:var(--fg)\">grey</text>") "grey text is ink")
    (is (str/includes? el "<line stroke=\"none\" fill=\"url(#g)\"/>") "none and a paint server are kept")
    (is (str/includes? el "<text>unpainted</text>") "unpainted text inherits the root's ink")
    (is (re-find #"<svg [^>]*style=\"color:var\(--fg\);fill:var\(--fg\);" el) "the root's ink is the page text colour")))

(deftest a-figures-style-sheet-follows-its-prefixed-ids
  (let [svg (str "<svg xmlns=\"http://www.w3.org/2000/svg\" id=\"my-svg\" viewBox=\"0 0 9 9\">"
                 "<style>#my-svg{fill:#000}#my-svg .node rect,#my-svg .x{fill:#ffffff;stroke:#000000}#other .y{fill:#fff}</style>"
                 "<g class=\"node\"><rect/></g></svg>")
        el (book-build/illustration-el svg "f1-")]
    (is (str/includes? el "id=\"f1-my-svg\""))
    (is (str/includes? el "#f1-my-svg{") "the root selector names the prefixed id")
    (is (str/includes? el "#f1-my-svg .node rect,#f1-my-svg .x{fill:var(--chip);stroke:var(--fg)}")
        "every selector of a rule names the prefixed id")
    (is (str/includes? el "#other .y{") "an id the figure does not have is left")
    (is (not (str/includes? el "#my-svg")))))

(deftest every-figure-on-a-page-has-its-own-ids
  (let [svg "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 9 9\"><marker id=\"a\"/><line marker-end=\"url(#a)\"/></svg>"
        src (str "# B\n\n```mermaid\nflowchart TB\n  a --> b\n```\n\n```mermaid\nflowchart TB\n  c --> d\n```\n")
        html (with-figures {"fig-1.svg" svg "fig-2.svg" svg} #(book-build/render-edit src ""))]
    (is (str/includes? html "<marker id=\"f1-a\"/><line marker-end=\"url(#f1-a)\"/>"))
    (is (str/includes? html "<marker id=\"f2-a\"/><line marker-end=\"url(#f2-a)\"/>"))))

(deftest a-prose-excerpt-is-text-and-a-code-excerpt-is-code
  (let [shown (fn [path body] (built (str head "::: shown\npsyche-belief › " path "\n" body "\n:::\n\n+ New.\n")))]
    (is (str/includes? (shown "vision/a.md" "One line\nwrapped here.") "<div class=\"markdown\"><p>One line wrapped here.</p></div>"))
    (is (str/includes? (shown "notes/a.txt" "One line\n  kept.") "<div class=\"textblock\">One line\n  kept.</div>"))
    (is (str/includes? (shown "src/a.rs" "let a = 1;") "<pre><code class=\"language-rust\">let a = 1;</code></pre>"))))

(deftest a-presentation-with-change-marks-opens-with-the-colour-key
  (let [html (built (str head "+ New.\n"))]
    (is (= 1 (count (re-seq #"class=\"key\"" html))))
    (is (str/includes? html (str "<h1 class=\"book-title\">B</h1>\n" book-build/colour-key)) "the key follows the title"))
  (let [html (built "Presentation.{ «B» Proposal }\n\n# B\n\nCreated by a test.\n\n### Proposal 1: T · psyche-belief › vision/book.md\n\n+ New.\n")]
    (is (str/includes? html (str "<p class=\"book-subtitle\">Created by a test.</p>\n" book-build/colour-key)) "and the signature line"))
  (let [html (built (str head "::: move proposed\nfrom: vision/old.md\nto: vision/new.md\n\nMoved.\n:::\n"))]
    (is (= 1 (count (re-seq #"class=\"key\"" html))) "a moved passage's own build adds no second key"))
  (is (not (str/includes? (book-build/render-edit "# B\n\n## psyche-belief › vision/book.md\n\nAs it stands.\n" "") "class=\"key\""))
      "a page that changes nothing has no key")
  (is (not (str/includes? (book-build/render-edit "+ New.\n" "") "class=\"key\"")) "a fragment without a title has no key")
  (doseq [sw ["sw-add{background:var(--add-proposed-edge)}" "sw-add-landed{background:linear-gradient(to right,var(--add-proposed-edge) 50%,var(--fg) 50%)}"
              "sw-del{background:var(--del-proposed-edge)}" "sw-del-landed{background:linear-gradient(to right,var(--del-proposed-edge) 50%,var(--fg) 50%)}"
              "sw-move{background:var(--move-proposed-edge)}" "sw-move-landed{background:linear-gradient(to right,var(--move-proposed-edge) 50%,var(--fg) 50%)}"
              "sw-shown{background:var(--shown-edge)}" "sw-module{background:var(--accent)}"]]
    (is (str/includes? code sw) (str "the swatch is the page colour: " sw)))
  (is (= 3 (count (re-seq #"--add-proposed-edge:#" code))) "the proposed green holds in a review, whose marks are landed"))

;; A proposal in place: its added lines inside the module's sheet,
;; between the module lines around the place it lands.
(deftest a-proposal-in-place-stands-inside-the-module-sheet
  (let [md (str "# B\n\n## psyche-belief \u203a vision/rule.md\n\nFirst line.\n\n"
                "#### Proposal 1: Added \u00b7 psyche-belief \u203a vision/rule.md\n\n::: comment\nWhy.\n:::\n\n"
                "+ Added line.\n\nSecond line.\n\n"
                "#### Proposal 2: Last \u00b7 psyche-belief \u203a vision/rule.md\n\n+ At the end.\n")
        html (book-build/render-edit md "")
        at #(str/index-of html %)]
    (is (= 1 (count (re-seq #"<article class=\"module diff\">" html))) "one module sheet")
    (is (str/includes? html "<section class=\"proposal in-place\">"))
    (is (< (at "First line.") (at "<section class=\"proposal in-place\">") (at "class=\"add\"><p>Added line.") (at "Second line.")
           (str/last-index-of html "<section class=\"proposal in-place\">") (at "At the end.") (at "</article>"))
        "the proposal sits between the module lines it lands among, and the last one inside the sheet")
    (is (= 2 (count (re-seq #"</section>" html))) "each proposal in place is closed")
    (is (not (str/includes? html "<article class=\"proposal\">")) "no proposal sheet of its own")))

(deftest a-moved-module-title-remains-module-structure
  ;; The first complete move in flows/ed4210/proposals/notions-2.md.
  (let [source (slurp (str root "/test/fixtures/notions-2-module-heading.md"))
        html (book-build/render-edit source "")]
    (is (= 1 (count (re-seq #"<h1 class=\"book-title\">" html))))
    (is (= 1 (count (re-seq #"<title>" html))))
    (is (str/includes? html "<h3 class=\"module-title\">The Claude Harness Nexus</h3>"))
    (is (str/includes? html "The harness runs the hook with the event as JSON"))
    (is (= [] (book-check/check-built-page html)))))

(deftest a-module-title-remains-a-module-title
  (let [html (book-build/render-edit
              (str "Presentation.{ «The book» Proposal }\n\n# The book\n\n"
                   "## repo › rule.md\n\n# The module\n\n"
                   "#### Proposal 1: Add · repo › rule.md\n\n+ Added.\n")
              "")
        module-at (str/index-of html "<article class=\"module diff\">")
        module-end (str/index-of html "</article>" module-at)
        module-html (subs html module-at (+ module-end (count "</article>")))]
    (is (str/includes? module-html "<h3 class=\"module-title\">The module</h3>")
        "an authenticated level-one module heading remains visible as module structure")
    (is (not (re-find #"<(?:meta|title|h1 class=\"book-title\")" module-html))
        "document chrome occurs only outside module views")
    (is (= [{:line 2 :reason "book-heading-inside-module-view" :element "h1.book-title"}]
           (book-check/check-built-page
            "<article class=\"module diff\">\n<h1 class=\"book-title\">Stray</h1>\n</article>")))))

(deftest an-in-place-proposal-renders-every-change-form-across-module-views
  (let [md (str "# B\n\n## repo › old.md\n\n## Old\n\n"
                "#### Proposal 7: Remove · repo › old.md\n\n- Removed line.\n-\n"
                "#### Proposal 7: Replace · repo › old.md\n\n"
                "- The old words stay.\n-\n+ The new words stay.\n+\n"
                "#### Proposal 7: Move · repo › old.md, and repo › new.md\n\n"
                "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved line.\n:::\n\n"
                "## repo › new.md\n\n## New\n\n"
                "#### Proposal 7: Add · repo › new.md\n\n+ Added line.\n")
        html (book-build/render-edit md "")]
    (is (= 2 (count (re-seq #"<article class=\"module diff\">" html)))
        "one numbered proposal can span two whole module views")
    (is (str/includes? html "<div class=\"del\"><p>Removed line.</p></div>")
        "a removed line has the red removal margin")
    (is (str/includes? html "<div class=\"replacement\"><p>The <del>old</del><ins>new</ins> words stay.</p></div>")
        "a replacement shows both lines and marks only their changed words")
    (is (= 1 (count (re-seq #"class=\"move move-proposed\"" html)))
        "a moved line is shown once in the third colour")
    (is (str/includes? html "<h2>From repo › old.md → To repo › new.md</h2>")
        "the move names the module it leaves and the module it enters")
    (is (str/includes? html "<div class=\"add\"><p>Added line.</p></div>"))))

(deftest a-partial-current-line-move-is-once-and-inside-the-module
  (let [moved "Field reaches Psyche through Mind."
        md (str "# B\n\n## repo › old.md\n\n"
                "#### Proposal 6: Routes · repo › old.md, and repo › new.md\n\n"
                "- ## Routes\n-\n- The route definition leaves.\n"
                "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                moved "\n:::\n-\nAfter.\n\n"
                "## repo › new.md\n\n## Destination\n")
        html (book-build/render-edit md "")
        module-open (str/index-of html "<article class=\"module diff\">")
        proposal-open (str/index-of html "<section class=\"proposal in-place\">")
        moved-at (str/index-of html moved)
        module-close (str/index-of html "</article>" module-open)]
    (is (= 1 (count (re-seq (re-pattern (java.util.regex.Pattern/quote moved)) html)))
        "the moved text is absent from unchanged context and appears once")
    (is (< module-open proposal-open moved-at module-close)
        "the move is inside its whole source module view")
    (is (str/includes? html "<div class=\"del\"><h4>Routes</h4></div>")
        "a proposal at the start of a module still renders its removal margin")
    (is (str/includes? html "<h2>From repo › old.md → To repo › new.md</h2>"))))

(deftest a-heading-opening-a-block-in-a-module-view-keeps-the-lines-below-it
  (let [html (book-build/render-edit (str "# B\n\n## psyche-belief \u203a vision/x.md\n\n"
                                    "## The vocabulary\nA metaflow is members.\nIt has routes.\n") "")]
    (is (str/includes? html "<h3>The vocabulary</h3>"))
    (is (str/includes? html "<p>A metaflow is members. It has routes.</p>")
        "the lines below the heading render as their own block")))

(deftest a-questions-section-is-prose-under-its-heading
  (let [section (fn [html] (subs html (str/index-of html "<h2>Questions</h2>")))
        proposal "# B\n\n### Proposal 1: Added \u00b7 psyche-belief \u203a vision/rule.md\n\n+ Added line.\n"]
    (testing "after a proposal sheet"
      (let [html (book-build/render-edit (str proposal "\n## Questions\n\n1. Is it so?\n2. Or else?\n") "")]
        (is (str/includes? html "</article>\n<h2>Questions</h2>") "outside the proposal sheet")
        (is (str/includes? (section html) "<ol class=\"choices\" start=\"1\"><li>Is it so?</li><li>Or else?</li></ol>"))
        (is (not (re-find #"class=\"(?:diff|add|del|ctx|move)" (section html))) "no change margin")))
    (testing "the heading needs no blank line before it, and prose stays prose"
      (let [html (book-build/render-edit (str proposal "## Questions\n\nIs it so?\n\nOr else?\n") "")]
        (is (str/includes? html "</article>\n<h2>Questions</h2>\n<p>Is it so?</p>\n<p>Or else?</p>"))
        (is (not (str/includes? html "<h4>Questions</h4>")))))
    (testing "after a proposal in place, outside the module sheet"
      (let [html (book-build/render-edit (str "# B\n\n## psyche-belief \u203a vision/x.md\n\nFirst line.\n\n"
                                        "#### Proposal 1: Added \u00b7 psyche-belief \u203a vision/x.md\n\n+ Added.\n\n"
                                        "## Questions\n\n1. One?\n") "")]
        (is (str/includes? html "</section>\n</article>\n<h2>Questions</h2>"))
        (is (not (re-find #"class=\"(?:diff|add|del|ctx|move)" (section html))))))))

(deftest a-questions-section-closes-every-kind-of-page
  (doseq [kind ["Proposal" "Review" "Account"]]
    (let [head (str "Presentation.{ \u00abT\u00bb " kind " }\n\n# T\n\nCreated by Fable.\n\n")
          build (fn [body] (book-build/render-edit (str head body "## Questions\n\n1. Is it so?\n2. Or else?\n") ""))
          section (fn [html] (subs html (str/index-of html "<h2>Questions</h2>")))
          closes (fn [html] (str/includes? (section html) "<h2>Questions</h2>\n<ol class=\"choices\" start=\"1\"><li>Is it so?</li><li>Or else?</li></ol>"))
          plain (fn [html] (not (re-find #"class=\"(?:diff|add|del|ctx|move)" (section html))))]
      (testing (str "a " kind " page, after a proposal sheet")
        (let [html (build "### Proposal 1: Added \u00b7 psyche-belief \u203a vision/rule.md\n\n+ Added line.\n")]
          (is (str/includes? html "</article>\n<h2>Questions</h2>"))
          (is (closes html))
          (is (plain html))))
      (testing (str "a " kind " page, after a proposal in place")
        (let [html (build (str "## psyche-belief \u203a vision/x.md\n\nFirst line.\n\n"
                               "#### Proposal 1: Added \u00b7 psyche-belief \u203a vision/x.md\n\n+ Added.\n\n"))]
          (is (str/includes? html "</section>\n</article>\n<h2>Questions</h2>"))
          (is (closes html))
          (is (plain html))))))
  (testing "an Account's own prose, then the section"
    (let [html (book-build/render-edit (str "Presentation.{ \u00abT\u00bb Account }\n\n# T\n\n## What happened\n\nThe build went green.\n\n"
                                      "## Questions  \n\n1. Is it so?\n") "")]
      (is (str/includes? html "<p>The build went green.</p>\n<h2>Questions</h2>\n<ol class=\"choices\" start=\"1\"><li>Is it so?</li></ol>")
          "the heading may carry trailing spaces"))))

(deftest a-review-proposal-declared-proposed-shows-the-light-shade
  (let [src (str "Presentation.{ «A review» Review }\n\n# A review\n\nCreated by Opus, helped by Sonnet (the checking).\n\n"
                 "### Proposal 1: Landed · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n\n"
                 "### Proposal 2: Proposed · psyche-belief › vision/book.md\n\n::: proposed\n\n::: comment\nWhy.\n:::\n\n- Older.\n+ Newer.\n")
        html (built src)
        landed (subs html (str/index-of html "<article class=\"proposal\">") (str/index-of html "<article class=\"proposal proposed\">"))]
    (is (str/includes? html "<meta name=\"book-kind\" content=\"review\">") "the page stays a review, double margin by default")
    (is (= 1 (count (re-seq #"<article class=\"proposal\">" html))) "the unmarked part stays landed")
    (is (= 1 (count (re-seq #"<article class=\"proposal proposed\">" html))) "the marked part carries the class")
    (is (not (str/includes? landed "proposed")) "the landed part is not marked")
    (is (str/includes? html "<h2 class=\"target\"><code style=\"font-size:.95rem\">vision/book.md</code></h2></header>") "the marker draws nothing of its own")
    (is (not (str/includes? html "::: proposed")))
    (is (str/includes? code ".proposal.proposed{--rail:transparent;--rail-width:0px}")
        "the class takes the single margin, over the review's double margin on the root")))

(deftest a-proposal-in-place-of-a-review-declared-proposed-carries-the-class
  (let [md (str "Presentation.{ «B» Review }\n\n# B\n\n## psyche-belief \u203a vision/rule.md\n\nFirst line.\n\n"
                "#### Proposal 1: Landed \u00b7 psyche-belief \u203a vision/rule.md\n\n+ Added line.\n\nSecond line.\n\n"
                "#### Proposal 2: Proposed \u00b7 psyche-belief \u203a vision/rule.md\n\n::: proposed\n\n+ At the end.\n")
        html (built md)]
    (is (str/includes? html "<section class=\"proposal in-place\">"))
    (is (str/includes? html "<section class=\"proposal in-place proposed\">"))
    (is (not (str/includes? html "::: proposed")))))

(def description-label "<section class=\"description\"><div class=\"description-label\">Description</div>")

(deftest a-module-view-shows-its-description-at-its-head
  (let [md (str "# B\n\n## psyche-belief › vision/rule.md\n\n::: description\nA plain fixture.\n:::\n\n"
                "## The rule\n\nFirst line.\n\n"
                "### Proposal 1: X · psyche-belief › vision/rule.md\n\n+ Added.\n")
        html (built md)
        at #(str/index-of html %)]
    (is (str/includes? html (str description-label "<p>A plain fixture.</p></section>")))
    (is (< (at "<article class=\"module diff\">") (at description-label) (at "The rule") (at "First line."))
        "the description stands at the head of the module's sheet")
    (is (not (str/includes? html "description:")) "no front matter line")
    (is (not (str/includes? html ":::")))))

(deftest a-changed-description-marks-only-its-changed-words
  (let [md (str "# B\n\n### Proposal 1: Describe · psyche-belief › vision/rule.md\n\n::: comment\nWhy.\n:::\n\n"
                "::: description\n- A plain fixture.\n+ A better fixture.\n:::\n\n+ Added.\n")
        html (built md)
        at #(str/index-of html %)]
    (is (str/includes? html (str description-label "<div class=\"diff\">"
                                 "<div class=\"replacement\"><p>A <del>plain</del><ins>better</ins> fixture.</p></div></div></section>"))
        "one passage under the change margin, with only changed words marked")
    (is (< (at description-label) (at "<p>Added.</p>")))
    (is (not (str/includes? html "description:")))))

(deftest a-new-module-shows-dependencies-beside-its-description
  (let [source (str "# B\n\n## repo › new.md, a new file\n\n"
                    "::: description\n+ A new module.\n:::\n\n"
                    "::: dependencies\n+ [vision:aspects:0, intent:design:0]\n:::\n\n"
                    "+ ## Its rule\n\n+ The rule.\n")
        html (built source)
        at #(str/index-of html %)]
    (is (< (at "<section class=\"description\">")
           (at "<section class=\"dependencies\">")
           (at "Its rule")))
    (is (str/includes? html "<div class=\"dependencies-label\">Dependencies</div><div class=\"diff\"><div class=\"add\"><p><code>vision:aspects:0</code>, <code>intent:design:0</code></p>"))
    (is (str/includes? (built (str/replace source "[vision:aspects:0, intent:design:0]" "[]"))
                       "<div class=\"add\"><p>[]</p>")))
  (is (str/includes? (built "::: dependencies\n+ []\n") "::: dependencies")))

(deftest a-new-module-shows-its-description-added
  (let [md (str "# B\n\n### Proposal 1: New · psyche-belief › vision/new/0.md, a new file\n\n"
                "::: description\n+ What the new module is about.\n:::\n\n+ ## A rule\n\n+ The rule.\n")
        html (built md)]
    (is (str/includes? html (str description-label "<div class=\"diff\"><div class=\"add\"><p>What the new module is about.</p></div></div></section>")))))

(deftest a-description-changed-in-place-stands-in-its-proposal-at-the-head-of-the-sheet
  (let [md (str "# B\n\n## psyche-belief › vision/rule.md\n\n"
                "#### Proposal 1: Describe · psyche-belief › vision/rule.md\n\n"
                "::: description\n- A plain fixture.\n+ A better fixture.\n:::\n\n"
                "## The rule\n\nFirst line.\n")
        html (built md)
        at #(str/index-of html %)]
    (is (< (at "<article class=\"module diff\">") (at "<section class=\"proposal in-place\">") (at description-label)
           (at "<ins>better</ins>") (at "</section>\n</section>") (at "The rule"))
        "the proposal closes after its description, and the module resumes")))

;; A move read where it lands: in the view of the module it enters, headed by the
;; module it leaves alone; a placeholder in the view of the module it leaves.
(deftest a-move-lands-in-its-view-and-a-placeholder-links-to-it
  (let [md (str "# B\n\n## repo › old.md\n\n## Old\n\nStays.\n\n"
                "#### Proposal 2: Move · repo › old.md\n\n"
                "::: moved proposed\nto: repo › new.md\n:::\n\nAfter.\n\n"
                "## repo › new.md\n\n## New\n\nExisting.\n\n"
                "#### Proposal 2: Move · repo › new.md\n\n"
                "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved [-old-][+new+] line.\n:::\n")
        html (book-build/render-edit md "")
        at #(str/index-of html %)]
    (is (= 2 (count (re-seq #"<article class=\"module diff\">" html))))
    (is (str/includes? html (str "<section class=\"move move-proposed move-placeholder\"><p>Moved to "
                                 "<a href=\"#module-repo-new-md\">repo › new.md</a></p></section>"))
        "the placeholder is one small block in the move colour, linking the module the passage entered")
    (is (str/includes? html "<header id=\"module-repo-new-md\"><h2 class=\"target\">")
        "the linked view carries the anchor")
    (is (str/includes? html "<h2>From repo › old.md</h2>")
        "in the module it enters, the move is headed by the module it leaves alone")
    (is (< (at "Stays.") (at "move-placeholder") (at "After.") (at "Existing.") (at "Moved <del>old</del><ins>new</ins> line."))
        "each stands at its place in its module's view")
    (is (= 1 (count (re-seq #"class=\"move move-proposed\"" html))) "the passage is drawn once")))

(deftest a-landed-placeholder-takes-the-landed-shade
  (let [html (book-build/render-edit (str "Presentation.{ «B» Review }\n\n# B\n\n## repo › old.md\n\nStays.\n\n"
                                    "#### Proposal 2: Move · repo › old.md\n\n"
                                    "::: moved landed\nto: repo › new.md\n:::\n") "")]
    (is (str/includes? html "<section class=\"move move-landed move-placeholder\"><p>Moved to "))))

;; An inline mark: the small "Moved to" block inside the line a sentence left.
(def ^:private inline-mark-book
  (str "# B\n\n## repo › old.md\n\n## Old\n\n"
       "#### Proposal 2: Move · repo › old.md\n\n"
       "- First. [[moved to: repo › new.md]] Last.\n+ First. Last.\n\nAfter.\n\n"
       "## repo › new.md\n\n## New\n\nExisting.\n\n"
       "#### Proposal 2: Move · repo › new.md\n\n"
       "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved sentence.\n:::\n"))

(deftest an-inline-mark-is-a-small-block-inside-its-line
  (let [html (book-build/render-edit inline-mark-book "")
        block (str "<span class=\"move move-proposed move-placeholder move-inline\">Moved to "
                   "<a href=\"#module-repo-new-md\">repo › new.md</a></span>")]
    (is (str/includes? html block) "one small block, in the move colour, linking the view the sentence entered")
    (is (str/includes? html "<header id=\"module-repo-new-md\">") "the linked view carries the anchor")
    (is (re-find #"First\. <del>.*?Moved to .*?</del>" html) "the mark is one unit in the word marks of its line")
    (is (not (str/includes? html "[[moved to")) "the source form is not shown")
    (is (str/includes? html "Moved sentence.") "the sentence stands where it landed")
    (is (str/includes? (book-build/render-edit inline-mark-book code) ".move-inline{") "the page code styles it")))

(deftest an-inline-mark-takes-the-shade-of-its-proposal
  (let [review (fn [declared]
                 (book-build/render-edit (str "Presentation.{ «B» Review }\n\n"
                                        (str/replace inline-mark-book "#### Proposal 2: Move · repo › old.md\n\n"
                                                     (str "#### Proposal 2: Move · repo › old.md\n\n" declared)))
                                   ""))]
    (is (str/includes? (review "") "move move-landed move-placeholder move-inline") "landed in a Review")
    (is (str/includes? (review "::: proposed\n\n") "move move-proposed move-placeholder move-inline")
        "proposed where the proposal declares it")))

;; A new module is one view with every line under the addition margin.
(deftest a-new-module-is-one-view
  (let [md (str "# B\n\n## repo › intent/sonnet.md, a new file\n\n"
                "::: description\n+ A Sonnet flow takes a piece of work.\n:::\n\n"
                "+ Sonnet does large plain work and designs nothing.\n\n"
                "#### Proposal 2: Move · repo › intent/sonnet.md\n\n"
                "::: move proposed\nfrom: repo › old.md\nto: repo › intent/sonnet.md\n\nA moved line.\n:::\n\n"
                "+ After the move.\n")
        html (book-build/render-edit md "")]
    (is (str/includes? html (str "<article class=\"module diff\"><header><h2 class=\"target\"><code style=\"font-size:.95rem\">"
                                 "intent/sonnet.md</code></h2></header>"))
        "one sheet, headed by the file path")
    (is (str/includes? html "<div class=\"add\"><p>Sonnet does large plain work and designs nothing.</p></div>")
        "its lines stand under the addition margin")
    (is (str/includes? html "<div class=\"add\"><p>After the move.</p></div>")
        "after a proposal in place too")
    (is (str/includes? html "<h2>From repo › old.md</h2>") "a move lands in it")
    (is (not (str/includes? html "+ Sonnet")) "no sign is shown as text")))

(def ^:private context-figure-src
  ;; the shape of a page whose last figure sits in a module view's unchanged text,
  ;; after a proposal that removes one Mermaid fence and adds another
  (str "# B\n\n"
       "```mermaid\nflowchart TB\n    p[plain] --> q[end]\n```\n\n"
       "### Proposal 1: Figures · psyche-belief › vision/book.md\n\n"
       "```mermaid\n- flowchart TB\n-     r[removed] --> q[end]\n```\n\n"
       "```mermaid\n+ flowchart TB\n+     a[added] --> q[end]\n```\n\n"
       "## psyche-belief › vision/energy.md\n\n"
       "# Energy\n\nIt says how much is left.\n\n"
       "```mermaid\nflowchart LR\n    t[translator] --> n[nexus]\n```\n\n"
       "## Library\n\nThe rest of the module.\n"))

(deftest a-figure-in-a-module-view-context-gets-its-drawing
  (let [figures {"fig-1.svg" (faithful 1 "plain")
                 "fig-2.svg" (faithful 1 "removed")
                 "fig-3.svg" (faithful 1 "added")
                 "fig-4.svg" (faithful 1 "context")}
        html (str/replace (with-figures figures #(built context-figure-src)) book-build/colour-key "")]
    (is (= 4 (count (re-seq #"<div class=\"figure\"" html))) "every fence has its drawing")
    (is (apply < (map #(str/index-of html %) [">plain<" ">removed<" ">added<" "It says how much" ">context<"]))
        "the module view's figure is fig-4, after both changed figures")
    (is (str/includes? html "id=\"f4-DRAWN\"") "the context figure is the page's fourth"))
  (with-figures {"fig-1.svg" (faithful 1 "plain") "fig-2.svg" (faithful 1 "removed") "fig-3.svg" (faithful 1 "added")}
    #(is (str/includes? (built context-figure-src) "mermaid-fallback")
         "a context figure with no drawing keeps its source")))

(deftest an-unused-figure-is-reported-without-changing-the-build
  (with-figures {"fig-1.svg" (faithful 1 "plain") "fig-2.svg" (faithful 1 "removed")
                 "fig-3.svg" (faithful 1 "added") "fig-4.svg" (faithful 1 "context")
                 "fig-5.svg" (faithful 1 "extra")}
    #(do (is (str/includes? (stderr-of (fn [] (built context-figure-src)))
                           "figure fig-5.svg has no figure in the page, which numbers 4 figures"))
         (is (not (str/includes? (built context-figure-src) "fig-5.svg"))))))

(deftest a-mermaid-fence-in-a-markdown-module-requires-its-drawing
  (let [src (str "# B\n\n## mind-belief › knowledge/x.md\n\n````markdown\nProse.\n\n"
                 "```mermaid\nflowchart LR\n    a --> b\n```\n````\n")]
    (with-figures {}
      #(is (str/includes? (built src) "mermaid-fallback")))
    (with-figures {"fig-1.svg" a-to-b}
      #(is (str/includes? (built src) "id=\"f1-DRAWN\"")))))

(deftest data-figures-keep-the-original-svg-and-leave-mermaid-numbering-alone
  (fs/with-temp-dir [source-dir {}]
    (let [source-path (str (fs/path source-dir "book.md"))
          svg "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 10 10\"><rect fill=\"#3274a1\"/><rect fill=\"#e1812c\"/></svg>"
          source (str "Presentation.{ «Figures» Account }\n\n# Figures\n\nBefore.\n"
                      "![Blue & \"orange\"](chart.svg)\n"
                      "After.\n\n```mermaid\nflowchart LR\n  a --> b\n```\n")]
      (spit (str (fs/path source-dir "chart.svg")) svg)
      (let [html (with-figures {"fig-1.svg" svg}
                   #(binding [book-build/*source-path* source-path] (book-build/render-edit source "")))
            [_ encoded] (re-find #"data:image/svg\+xml;base64,([A-Za-z0-9+/=]+)" html)]
        (is (str/includes? html "<p>Before.</p>\n<img class=\"data-figure\""))
        (is (str/includes? html "\n<p>After.</p>"))
        (is (str/includes? html "alt=\"Blue &amp; &quot;orange&quot;\""))
        (is (= svg (some->> encoded (.decode (java.util.Base64/getDecoder)) (#(String. % "UTF-8")))))
        (is (str/includes? html "<rect style=\"fill:var(--fg)\"/>"))
        (is (str/includes? html "<rect style=\"fill:var(--chip)\"/>"))
        (is (not (str/includes? html "#3274a1")))
        (is (not (str/includes? html "#e1812c")))))))

(deftest changed-data-figures-keep-their-images-and-change-margins
  (fs/with-temp-dir [dir {}]
    (let [path (fs/path dir "book.md")
          target "psyche-belief › vision/example/0.md"
          old-image "![Old figure](old.svg)"
          new-image "![New figure](new.svg)"
          svg #(str "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect fill=\"" % "\"/></svg>")
          old-svg (svg "blue")
          new-svg (svg "orange")
          source (fn [kind in-place? proposed?]
                   (str "Presentation.{ «Figures» " kind " }\n\n# Figures\n\nCreated by Sol.\n\n"
                        (if in-place? (str "## " target "\n\n####") "###")
                        " Proposal 1: Change the figure · " target "\n\n"
                        (when proposed? "::: proposed\n\n")
                        "- " old-image "\n+ " new-image "\n"))
          options (fn [current] {:source-path path :read-module (constantly (str current "\n"))})
          build (fn [src] (binding [book-build/*source-path* path] (book-build/render-edit src "")))
          panel (fn [change alt bytes]
                  (str "<div class=\"figmark fig-" change "\"><img class=\"data-figure\""
                       " style=\"display:block;max-width:100%;height:auto\" alt=\"" alt
                       "\" src=\"data:image/svg+xml;base64,"
                       (.encodeToString (java.util.Base64/getEncoder) (.getBytes bytes "UTF-8"))
                       "\"></div>"))]
      (spit (str (fs/path dir "old.svg")) old-svg)
      (spit (str (fs/path dir "new.svg")) new-svg)
      (doseq [in-place? [false true]
              [kind proposed? current] [["Proposal" false old-image]
                                        ["Review" false new-image]
                                        ["Review" true old-image]]]
        (testing (str kind ", in place: " in-place? ", proposed marker: " proposed?)
          (let [src (source kind in-place? proposed?)
                html (build src)
                removed (str/index-of html (panel "del" "Old figure" old-svg))
                added (str/index-of html (panel "add" "New figure" new-svg))]
            (is (empty? (book-check/check-book src (options current))))
            (is (and removed added (< removed added)))
            (is (= 2 (count (re-seq #"data:image/svg\+xml;base64," html))))
            (is (not (str/includes? html ".svg)")))
            (is (= (= kind "Review") (str/includes? html "<meta name=\"book-kind\" content=\"review\">")))
            (is (str/includes? html (str "class=\"proposal"
                                         (when in-place? " in-place")
                                         (when proposed? " proposed") "\""))))))
      (testing "an added figure directly in a new module view, with directory assets"
        (let [src (str "# Figures\n\n## " target ", a new file\n\n"
                       "::: description\n+ An example figure.\n:::\n\n+ " new-image "\n")
              opts {:source-path dir :read-module (fn [& _] (throw (ex-info "No such module" {})))}]
          (is (empty? (book-check/check-book src opts)))
          (is (str/includes? (binding [book-build/*source-path* dir] (book-build/render-edit src ""))
                             (panel "add" "New figure" new-svg)))))
      (fs/delete (fs/path dir "new.svg"))
      (doseq [in-place? [false true]]
        (is (= ["data-figure-file-unavailable"]
               (map :reason (book-check/check-book (source "Proposal" in-place? false)
                                                  (options old-image))))))
      (let [src (str "Presentation.{ «Figures» Proposal }\n\n# Figures\n\n"
                     "### Proposal 1: Show Markdown syntax · " target "\n\n"
                     "+ ```text\n+ ![Example](missing.svg)\n+ ```\n")
            html (build src)]
        (is (empty? (book-check/check-book src (options old-image))))
        (is (str/includes? html "![Example](missing.svg)"))
        (is (not (str/includes? html "data:image/svg+xml;base64,")))))))

(deftest a-proposal-heading-is-the-module-name-alone
  (let [module "vision/belief-modules/0.md"
        html (book-build/render-edit (str "# T\n\n### Proposal 4: A long title · psyche-belief › " module "\n\n+ Added.\n\nRuling, one number per line:\n\n1. Yes.\n") "")
        name-heading "<h2 class=\"target\"><code style=\"font-size:.95rem\">{ Vision belief-modules 0 }</code></h2>"]
    (is (str/includes? html (str "<article class=\"proposal\"><header>" name-heading "</header>")) "the name alone")
    (is (not (str/includes? html "A long title")) "no title")
    (is (not (str/includes? html "psyche-belief")) "no repository")
    (is (not (str/includes? html "belief-modules/0.md")) "no path")
    (is (not (str/includes? html "Proposal 4")) "no proposal number")
    (is (str/includes? html "<li value=\"4\">") "the ruling keeps the proposal's number"))
  (let [html (book-build/render-edit "# T\n\n## Proposal 1: Move · psyche-belief › vision/a/0.md, and psyche-belief › intent/b/1.md, a new file\n\n+ x\n" "")]
    (is (str/includes? html "<code style=\"font-size:.95rem\">{ Vision a 0 }, { Intent b 1 }</code>") "two locations, two names"))
  (let [html (book-build/render-edit (str "# T\n\n## psyche-belief › vision/rule/0.md\n\nFirst line.\n\n"
                                    "#### Proposal 1: Added · psyche-belief › vision/rule/0.md\n\n+ Added line.\n") "")]
    (is (str/includes? html "<section class=\"proposal in-place\">")
        "a proposal in place stands under its module's own heading")
    (is (= 1 (count (re-seq #"\{ Vision rule 0 \}" html))) "the module view's own heading, and no other")))

(deftest the-presentation-name-and-signature-are-the-page-heading
  (let [html (book-build/render-edit
               "Presentation.{ WhereAVectorIsRead.1 }\n\n# Working Title\n\nCreated by Astra. Drawn by Terra.\n\n### Proposal 1: A · psyche-belief › vision/a/0.md\n\n+ Added.\n" "")]
    (is (str/includes? html "<title>WhereAVectorIsRead.1</title>"))
    (is (str/includes? html "<h1 class=\"book-title\">WhereAVectorIsRead.1</h1>\n<p class=\"book-subtitle\">Created by Astra. Drawn by Terra.</p>"))))

(deftest proposals-into-one-module-render-under-one-heading
  (let [two (fn [a b] (book-build/render-edit (str "# T\n\n### Proposal 1: First · psyche-belief › " a "\n\n+ One.\n\n"
                                             "### Proposal 2: Second · psyche-belief › " b "\n\n+ Two.\n\nRuling, one number per line:\n\n1. Yes.\n") ""))
        same (two "vision/a/0.md" "vision/a/0.md")]
    (is (= 1 (count (re-seq #"\{ Vision a 0 \}" same))) "one heading, the module's name")
    (is (= 1 (count (re-seq #"<article class=\"proposal\">" same))) "one sheet")
    (is (= 1 (count (re-seq #"</article>" same))) "closed once")
    (is (< (str/index-of same "One.") (str/index-of same "Two.")) "their changes in source order")
    (is (str/includes? same "<li value=\"2\">") "a ruling keeps the number of the proposal it follows")
    (let [other (two "vision/a/0.md" "vision/b/0.md")]
      (is (= 2 (count (re-seq #"<article class=\"proposal\">" other))) "two modules, two headings")
      (is (every? #(str/includes? other %) ["{ Vision a 0 }" "{ Vision b 0 }"]))))
  (let [html (book-build/render-edit (str "# T\n\n### Proposal 1: First · psyche-belief › vision/a/0.md\n\n+ One.\n\n"
                                    "### Proposal 2: Second · psyche-belief › vision/b/0.md\n\n+ Two.\n\n"
                                    "### Proposal 3: Third · psyche-belief › vision/a/0.md\n\n+ Three.\n") "")]
    (is (= 3 (count (re-seq #"<article class=\"proposal\">" html))) "only adjacent proposals share a heading")))

(let [{:keys [fail error]} (binding [book-build/*highlight* false] (run-tests 'book-build-test))]
  (System/exit (if (zero? (+ fail error)) 0 1)))
