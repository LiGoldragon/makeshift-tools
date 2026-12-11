;; Tests for book-check.clj. Run: bb test/book-check-test.clj
;; Ported from book-check.test.mjs.
(ns book-check-test
  (:require [clojure.test :refer [deftest is testing run-tests]]
            [clojure.string :as str]
            [clojure.java.shell :refer [sh]]
            [babashka.fs :as fs]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str (fs/path root "book-check.clj")))
(def program (str (fs/path root "book-check.clj")))
(def check book-check/check-book)
(defn reasons
  ([source] (mapv :reason (check source)))
  ([source opts] (mapv :reason (check source opts))))
(defn rep [s n] (apply str (repeat n s)))
(defn same! [a b] (when-not (= a b) (throw (AssertionError. (str a " != " b)))))
(defn throwing [& _] (throw (Exception. "unavailable")))

(def good "# A book\n## Proposal 1: psyche-belief › vision/example.md\n+ Use the supported route.\n")
(def after-title (str/join "\n" (rest (str/split good #"\n"))))
(def after-title* (str after-title "\n"))

(deftest review-can-show-authenticated-whole-modules-without-proposals
  (let [module "---\ndescription: A complete module.\n---\n\n# Its heading\n\nIts body.\n"
        source (str "Presentation.{ «Modules» Review }\n\n# Modules\n\n"
                    "## repo › first.md\n\n::: description\nA complete module.\n:::\n\n# Its heading\n\nIts body.\n\n"
                    "## repo › second.md\n\n::: description\nA complete module.\n:::\n\n# Its heading\n\nIts body.\n")
        opts {:read-module (fn [_ _] module)}]
    (is (= [] (check source opts)))
    (is (= [] (check (str source "\n## Questions\n\nWhat should change?\n") opts)))
    (is (= ["missing-proposal"] (reasons (str/replace source " Review }" " Proposal }") opts)))
    (is (= ["context-module-differs" "context-module-differs"]
           (reasons (str/replace source "Its body." "Changed body.") opts)))
    (is (= ["module-description-differs" "module-description-differs"]
           (reasons (str/replace source "A complete module." "Changed description.") opts)))
    (is (= ["context-module-unavailable" "context-module-unavailable"]
           (reasons source {:read-module throwing})))
    (is (= ["context-module-differs" "context-module-differs"]
           (reasons (str/replace source "# Its heading\n\n" "") opts)))
    (is (= ["missing-proposal"] (reasons "Presentation.{ «Empty» Review }\n\n# Empty\n")))))

(deftest heading-carries-the-location
  (is (= [] (check good)))
  (is (= [] (check "### Proposal 2: The Library · signal-chronos › ethos/library.ethos, a new file\n+ Added.\n")))
  (is (= [] (check "## Proposal 3: chronos › ethos/memory.ethos, a new file\n+ Added.\n")))
  (is (= [] (check "### Proposal 4: Move · psyche-belief › vision/old.md, and psyche-belief › vision/new.md\n+ Moved.\n")))
  (is (= [] (check "### Proposal 5: Move · psyche-belief › vision/old.md, and psyche-belief › vision/new.md, a new file\n::: description\n+ What the new module is about.\n:::\n\n+ Moved.\n")))
  (is (= [] (check "### Proposal 6: Move · psyche-belief › vision/old.md, and psyche-belief › vision/new.md, a deleted file\n+ Moved.\n"))))

(deftest proposal-heading-location-pair-is-exact
  (doseq [heading ["### Proposal 1: Move · psyche-belief › vision/old.md, psyche-belief › vision/new.md"
                   "### Proposal 1: Move · psyche-belief › vision/old.md, and bad path"
                   "### Proposal 1: Move · psyche-belief › vision/old.md, and psyche-belief › vision/new.md, and psyche-belief › vision/third.md"
                   "### Proposal 1: Move · psyche-belief › vision/old.md, a new file, and psyche-belief › vision/new.md"]]
    (is (some #{"proposal-heading-without-location"}
              (reasons (str heading "\n+ Changed.\n"))) heading)))

(deftest heading-without-a-location-refuses
  (is (= ["proposal-heading-without-location" "missing-proposal" "text-outside-proposal-without-module"]
         (reasons "## Proposal 1: The Library\n+ Added.\n")))
  (is (= ["proposal-heading-without-location" "missing-proposal" "text-outside-proposal-without-module"]
         (reasons "## Proposal\n+ Added.\n")))
  (is (= ["proposal-heading-without-location" "text-outside-proposal-without-module"]
         (reasons (str good "## Proposal 2: psyche-belief skills/x.md\n+ Added.\n")))))

(deftest file-line-in-body-refuses
  (is (= ["file-line-in-body"] (reasons (str/replace good "+ Use" "File: skills/example.md\n+ Use"))))
  (is (= ["file-line-in-body"] (reasons (str good "```text\nFile: example.md\n+ New.\n```\n"))))
  (is (= [] (check (str good "```rust\nFile: literal code\n```\n"))))
  (is (= [] (check (str good "<!-- File: hidden.md -->\n")))))

(deftest located-proposal-with-a-change
  (is (= ["missing-proposal" "text-outside-proposal-without-module" "text-outside-proposal-without-module"]
         (reasons "# A book\nText.\n+ Added.\n")))
  (is (= ["no-change-in-proposal" "context-module-unavailable"]
         (reasons (str good "## Proposal 2: flows › a/b.md\nOnly prose.\n"))))
  (is (= [] (check (str good "## Proposal 2: flows › a/b.md\n**Archive** the record.\n"))))
  (is (= [] (check (str good "## Proposal 2: flows › a/b.md\n**Destroy** a sentence.\n"))))
  (is (= [] (check "## Proposal 1: chronos › src/lib.rs\n```rust\n+ fn f() {}\n```\n")))
  (is (= ["no-change-in-proposal" "context-module-unavailable" "heading-outside-proposal-without-module" "text-outside-proposal-without-module"]
         (reasons "## Proposal 1: flows › a.md\nText.\n## Elsewhere\n+ Added.\n"))))

(deftest heading-inside-code-or-comment-opens-no-proposal
  (is (= ["text-outside-proposal-without-module" "missing-proposal"]
         (reasons "```text\n## Proposal 1: a › b.md\n+ x\n```\n")))
  (is (= ["missing-proposal"] (reasons "<!--\n## Proposal 1: a › b.md\n+ x\n-->\n"))))

(deftest code-and-comment-width-do-not-block-publication
  (is (= [] (check (str good "```text\n" (rep "p" 100) "\n```\n"))))
  (is (= [] (check (str good "~~~clojure\n" (rep "x" 160) "\n~~~\n"))))
  (is (= [] (check (str good "```rust\n" (rep "x" 200) "\n```\n"))))
  (is (= [] (check (str good "```clojure\n- " (rep "x" 190) "\n+ " (rep "y" 180) "\n```\n"))))
  (is (= [] (check (str "## Proposal 1: Wide comment · psyche-belief › vision/example.md\n\n"
                         "::: comment\n" (rep "reason " 40) "\n:::\n\n+ Changed.\n")))))

(deftest mermaid-change-signs-and-width
  (let [fence (fn [body] (str good "```mermaid\n" body "\n```\n"))]
    (is (= [] (check (fence (str "+ flowchart LR\n+     a[\"" (rep "x" 70) "\"] --> b")))))
    (is (= [] (check (fence (str "- flowchart LR\n-     a[\"" (rep "x" 70) "\"] --> b")))))
    (is (= ["mixed-mermaid-change"] (reasons (fence "+ flowchart LR\n-     a --> b"))))
    (is (= [] (check (fence "  flowchart LR\n-     a --> b\n+     a --> c"))) "a changed figure: context, old and new lines")
    (is (= [] (check (fence "  flowchart LR\n+     a --> c"))) "a figure with a line added")
    (is (= ["mixed-mermaid-change"] (reasons (fence "+ flowchart LR\n\n+     a --> b")))
        "a bare blank is unmarked; write the sign alone for an intentional blank")
    (is (= [] (check (fence (str "flowchart LR\n    a[\"" (rep "x" 170) "\"] --> b"))))
        "an unmarked whole Mermaid fence keeps its authored width")))

(deftest ethos-whole-documents-and-marked-fragments-are-distinct
  (let [fence (fn [body] (str good "```ethos\n" body "\n```\n"))]
    (is (= [] (reasons (fence "  Library\n  []\n- [ Old.Integer ]\n+ [ New.Integer ]\n\n  []\n  []")))
        "added, removed, context and bare blank lines form one coherent fragment")
    (is (= ["malformed-ethos-change-fragment"]
           (filterv #{"malformed-ethos-change-fragment"}
                    (reasons (fence "+ Library\n[]"))))
        "a root-at-zero line cannot be mixed into a signed fragment")
    (is (= ["ethos-change-changes-nothing"]
           (filterv #{"ethos-change-changes-nothing"}
                    (reasons (fence "  Library\n  []"))))
        "context alone is named as a change that changes nothing")
    (is (empty? (filterv #{"malformed-ethos-change-fragment" "ethos-change-changes-nothing"}
                         (reasons (fence "Library\n[]\n[]\n[]"))))
        "a column-zero root remains a whole Ethos document")
    (is (empty? (filterv #{"malformed-ethos-change-fragment" "ethos-change-changes-nothing"}
                         (reasons (fence "\n"))))
        "an empty or all-blank fence never becomes a fragment")))

(deftest shorter-fence-does-not-close-code
  (is (= "unclosed-code-fence" (:reason (last (check (str good "````rust\n```\n")))))))

(deftest quotes-advise-outside-code
  (let [source (str good "\n## Questions\n\n> his words\n")]
    (is (= [] (check source)))
    (is (= [{:line 7 :reason "quote-block-in-book" :severity :advisory}]
           (book-check/check-findings source))))
  (is (= [] (check (str good "```rust\n> code\n```\n")))))

(deftest executable-succeeds-only-for-valid-source
  (let [dir (fs/create-temp-dir {:prefix "book-check-"})
        file (str (fs/path dir "book.md"))
        run (fn [& args] (apply sh "bb" program args))]
    (try
      (spit file good)
      (let [r (run file)]
        (is (= 0 (:exit r))) (is (= "" (:err r)))
        (is (true? (get (cheshire.core/parse-string (:out r)) "checked")))
        (is (= good (slurp file))))
      (spit file "---\ntype: Plain\n---\n> A quotation.\n")
      (let [{:keys [exit out err]} (run file)
            result (cheshire.core/parse-string out true)]
        (is (zero? exit))
        (is (= "" err))
        (is (true? (:checked result)))
        (is (= [{:line 4 :reason "quote-block-in-book" :severity "advisory"}]
               (:advisories result))))
      (spit file "---\ntype: Plain\n---\n> A quotation.\n```rust\n")
      (let [{:keys [exit out err]} (run file)
            result (cheshire.core/parse-string (first (str/split-lines err)) true)]
        (is (= 1 exit))
        (is (= "" out))
        (is (= [{:line 5 :reason "unclosed-code-fence"}] (:errors result)))
        (is (= ["quote-block-in-book"] (mapv :reason (:advisories result)))))
      (spit file "## Proposal 1: a › b.md\nFile: b.md\n+ Added.\n")
      (let [r (run file)] (is (= 1 (:exit r))) (is (= "" (:out r))))
      (let [r (run file file)] (is (= 2 (:exit r))) (is (= "" (:out r))))
      (finally (fs/delete-tree dir)))))

(def plain-header "---\ntype: Plain\n---\n")

(deftest plain-emphasis-advisories-follow-markdown-context
  (let [source (str plain-header
                    "# **Title\n\n"
                    "A trailing *marker is open and also **this.\n\n"
                    "Escaped \\*\\* markers; `*code **here` and ``literal `* and **``.\n\n"
                    "**bold *nested***; *italic **nested***; ***both***; word_name; 2 * 3.\n"
                    "A *split\nline pair* works.\n\n"
                    "* Item\n***\n\n"
                    "````text\n**literal\n```\n**still literal\n````\n\n"
                    "<!-- **private -->\n"
                    "::: comment\n**private\n:::\n"
                    "[a link](https://example.org/**no-lint) and *fine*.\n\n"
                    "| cell** | *next cell |\n| --- | --- |\n")
        findings (book-check/check-findings source)
        observed (mapv (juxt :line :column :marker) findings)]
    (is (= [[4 3 "**"] [6 12 "*"] [6 37 "**"] [29 7 "**"] [29 12 "*"]] observed))
    (is (every? #(= [:advisory "unpaired-emphasis"] ((juxt :severity :reason) %)) findings))
    (is (empty? (check source)) "`check-book` returns blockers only")))

(deftest module-edit-emphasis-advises-for-markdown-prose-not-code
  (let [source (str "---\ntype: ModuleEdit\n---\n\n"
                    "### Proposal 1: a › b.md\n\n"
                    "+ A **split\n+ match** over lines.\n\n"
                    "+ Another *open.\n\n"
                    "+ ```text\n+ **literal\n+ ```\n")
        findings (book-check/check-findings source)]
    (is (= [{:line 10 :column 11 :reason "unpaired-emphasis" :severity :advisory :marker "*"}]
           findings))
    (is (empty? (check source)))))

(deftest explicit-plain-checks-markdown-without-proposal-structure
  (let [source (str "---\ndescription: Notes for the book.\ntype: \"Plain\" # declared\n---\n"
                    "# Notes\n\nA normal paragraph with `~~` and `━━━`, and ~~some words~~ in a sentence.\n"
                    "~~Old wording~~ remains an inline example.\n\n"
                    "## Proposal headings can be examples\n\n- One\n+ Two\n1. Three\n\n"
                    "~~~text\n~~Literal fenced example~~\n━━━━━━\n~~~\n\n"
                    "```markdown\n---\ntype: Unknown\n---\n## Fenced heading\n```\n")]
    (is (= [] (check source {:read-module throwing :dependency-names throwing})))
    (is (= [] (check (str/replace source "\n" "\r\n"))))))

(deftest unsupported-structural-rows-are-not-made-plain
  (doseq [row ["~~Unpaired prose" "  ~~" "━━━━━━"]]
    (is (= [{:line 5 :reason "unsupported-legacy-structural-row"}]
           (check (str plain-header "# Notes\n" row "\n")))
        row)
    (is (some #{"missing-proposal"} (reasons (str "# Notes\n" row "\n"))) row)))

(deftest plain-keeps-non-proposal-lint
  (doseq [[body reason] [["~~~text\nLiteral without a close.\n" "unclosed-code-fence"]
                         ["~~~text\n## Prose presented as code\n~~~\n" "markdown-in-code-block"]
                         ["::: comment\nUnclosed author note.\n" "unclosed-comment-container"]
                         ["![](https://example.invalid/chart.svg)\n" "data-figure-sibling-svg-required"]]]
    (is (= [{:line 4 :reason reason}]
           (check (str plain-header body) {:source-path (fs/path root "page.md")}))))
  (is (= [] (check (str plain-header "::: comment\n~~Hidden~~\n━━━━━━\n:::\n\nVisible prose.\n")))))

(deftest only-an-exact-leading-plain-discriminator-selects-plain
  (doseq [[header line reason]
          [["type:\n" 2 "malformed-page-type"]
           ["type Plain\n" 2 "malformed-page-type"]
           ["type: [Plain]\n" 2 "malformed-page-type"]
           ["type: Plain\n  trailing value\n" 2 "malformed-page-type"]
           ["type: Plain\n\"type\": Plain\n" 3 "duplicate-page-type"]
           ["type: Future\n" 2 "unrecognized-page-type"]]]
    (is (= [{:line line :reason reason}]
           (check (str "---\n" header "---\n\nStandalone prose.\n"))) header))
  (is (= [{:line 1 :reason "unclosed-page-front-matter"}]
         (check "---\ndescription: Notes.\ntype: Plain\n")))
  (doseq [source ["Presentation.{ Notes.1 }\n\n# Notes\n\nStandalone prose.\n"
                  "---\ntype: ModuleEdit\n---\n\nStandalone prose.\n"
                  "# Notes\n\n```yaml\n---\ntype: Plain\n---\n```\n\nStandalone prose.\n"]]
    (is (some #{"missing-proposal"} (reasons source)) source))
  (is (= [] (check good)))
  (is (= ["no-change-in-proposal"] (reasons (str/replace good "+ Use the supported route.\n" "")))))

(def new-module-header "---\ntype: NewModule\nmodule: vision:flow-nexus:0\n---\n")

(deftest explicit-new-module-checks-the-whole-markdown-source
  (let [source (str new-module-header
                    "# The Flow Nexus\n\nWhole prose.\n\n"
                    "## Proposal headings can be ordinary headings\n\n- One\n+ Two\n\n"
                    "~~~text\n~~Literal example~~\n━━━━━━\n~~~\n\n"
                    "```yaml\n---\ntype: Plain\nmodule: bogus\n---\n```\n")]
    (is (= [] (check source {:read-module throwing :dependency-names throwing})))
    (is (= [] (check (str/replace source "\n" "\r\n")))))
  (doseq [[body reason] [["━━━━━━\n" "unsupported-legacy-structural-row"]
                         ["~~~text\nNo closing fence.\n" "unclosed-code-fence"]
                         ["~~~text\n## Markdown as code\n~~~\n" "markdown-in-code-block"]
                         ["::: comment\nUnclosed author note.\n" "unclosed-comment-container"]
                         ["![](https://example.invalid/chart.svg)\n" "data-figure-sibling-svg-required"]]]
    (is (= [{:line 6 :reason reason}]
           (check (str new-module-header "\n" body) {:source-path (fs/path root "page.md")})) body)))

(deftest declared-markdown-renders-a-leading-strike
  (let [dir (fs/create-temp-dir {:prefix "book-leading-strike-"})
        input (str (fs/path dir "proposal.md"))
        artifact (str (fs/path dir "proposal.html"))
        builder (str (fs/path root "book-build.clj"))]
    (try
      (doseq [header [plain-header new-module-header]]
        (spit input (str header "# A proposal page\n\n~~An entire struck paragraph.~~\n\n"
                         "~~A struck part.~~ Standing prose.\n"))
        (let [checked (sh "bb" program input)
              built (sh "bb" builder input artifact)]
          (is (= 0 (:exit checked)))
          (is (= 0 (:exit built)))
          (is (str/includes? (slurp artifact) "<p><s>An entire struck paragraph.</s></p>"))
          (is (str/includes? (slurp artifact) "<p><s>A struck part.</s> Standing prose.</p>")))
        (let [quote-source (str header "> A quotation.\n")]
          (is (= [] (check quote-source)))
          (is (= [{:line (count (str/split-lines quote-source))
                   :reason "quote-block-in-book" :severity :advisory}]
                 (book-check/check-findings quote-source)))))
      (finally (fs/delete-tree dir)))))

(deftest new-module-requires-one-typed-module-identity-in-its-front-matter
  (doseq [[fields line reason]
          [["" 2 "missing-page-module"]
           ["module: vision:flow-nexus\n" 3 "invalid-page-module"]
           ["module: vision/flow-nexus/0.md\n" 3 "invalid-page-module"]
           ["module: unknown:flow-nexus:0\n" 3 "invalid-page-module"]
           ["module: Vision:flow-nexus:0\n" 3 "invalid-page-module"]
           ["module: [vision:flow-nexus:0]\n" 3 "invalid-page-module"]
           ["module: vision:flow-nexus:0\n  extra\n" 3 "invalid-page-module"]
           ["module: vision:flow-nexus:0\nmodule: vision:other:0\n" 4 "duplicate-page-module"]
           ["module: vision:flow-nexus:0\n\"module\": vision:flow-nexus:0\n" 4 "duplicate-page-module"]]]
    (is (= [{:line line :reason reason}]
           (check (str "---\ntype: NewModule\n" fields "---\n\nmodule: vision:ignored:0\n"))) fields))
  (is (= [] (check (str "---\nmodule: 'vision:flowNexus:0-1' # identity\ntype: NewModule\n---\n\nProse.\n")))))

(deftest historical-books
  (let [read #(slurp (str (fs/path root "test/fixtures/books" %)))]
    (is (seq (check (read "02-chronos-golden-example-2.md"))))
    (is (seq (check (read "50-lean-flows.md"))))
    (is (some #{"file-line-in-body"} (reasons (read "01-chronos-golden-example.md"))))))

(deftest outside-proposals-only-whole-current-modules-pass
  (let [body "## The rule\n\nUse the actual module.\n\n> Literal source quotation.\n"
        read-module (fn [repo file]
                      (same! "field-belief" repo) (same! "compensation/example.md" file)
                      (str "---\ndescription: A fixture.\ndependencies: []\n---\n\n" body))
        heading (str "## field-belief › compensation/example.md\n\n" "::: description\nA fixture.\n:::\n\n")
        proposal "## Proposal 1: psyche-belief › vision/example.md\n+ A proposal.\n"
        opts {:read-module read-module}]
    (is (= [] (check (str "# A book\n" heading body "\n" proposal) opts)))
    (is (= [] (check (str heading "```markdown\n" (str/trim body) "\n```\n\n" proposal) opts)))
    (is (= "context-module-differs" (:reason (first (check (str heading "The rule means something else.\n\n" proposal) opts)))))
    (is (= "context-module-differs" (:reason (first (check (str heading body "\nMy own conclusion.\n\n" proposal) opts)))))
    (is (= "context-module-unavailable" (:reason (first (check (str heading body proposal) {:read-module throwing})))))
    (is (seq (check (str "## tools › brief.md\nProse.\n" proposal) opts)))
    (is (seq (check (str "## field-belief › ../secret.md\nProse.\n" proposal) opts)))
    (is (some #(= "heading-outside-proposal-without-module" %)
              (reasons (str "# A book\nA paraphrase.\n## What vision says\nMore prose.\n" proposal))))))

(deftest module-view-headings-use-level-two
  (let [module "Module line.\n\n### Nested › section\n\nMore module text.\n"
        opts {:read-module (fn [& _] module)}
        proposal "## Proposal 1: repo › x.md\n+ Add a line.\n"]
    (is (= [] (check (str "# A book\n\n## repo › x.md\n\n" module "\n" proposal) opts)))
    (doseq [level ["#" "###" "####" "######"]]
      (is (some #{"heading-outside-proposal-without-module"}
                (reasons (str "# A book\n\n" level " repo › x.md\n\n" module "\n" proposal) opts)) level))
    (is (some #{"heading-outside-proposal-without-module"}
              (reasons "# repo › x.md\n\n## Proposal 1: repo › x.md\n+ Add a line.\n"))
        "a level-one module path is not a book title")))

(deftest built-page-headings-stay-in-their-context
  (is (= [] (book-check/check-built-page
             (str "<h1 class=\"book-title\">Book</h1>\n"
                  "<article class=\"module diff\">\n"
                  "<h3 class=\"module-title\">The module</h3>\n"
                  "</article>")))
      "a module's authenticated level-one heading is legitimate module structure")
  (is (= [{:line 3 :reason "book-heading-inside-module-view" :element "h1.book-title"}]
         (book-check/check-built-page
          (str "<h1 class=\"book-title\">Book</h1>\n"
               "<article class=\"module diff\">\n"
               "<h1 class=\"book-title\">Stray</h1>\n"
               "</article>")))
      "a document head inside a module is refused at its exact line"))

(deftest markdown-in-a-plain-code-block
  (let [proposal "## Proposal 1: psyche-belief › vision/example.md\n+ A proposal.\n"
        md "## Rule\n\nText.\n"]
    (doseq [label ["" "text" "txt" "prose"]]
      (is (some #{"markdown-in-code-block"} (reasons (str proposal "```" label "\n" md "```\n"))) label))
    (is (not (some #{"markdown-in-code-block"} (reasons (str proposal "```markdown\n" md "```\n")))))
    (is (not (some #{"markdown-in-code-block"} (reasons (str proposal "~~~~md\n" md "~~~~\n")))))
    (is (not (some #{"markdown-in-code-block"} (reasons (str proposal "```sh\n# a comment\n```\n")))))
    (is (not (some #{"markdown-in-code-block"} (reasons (str proposal "```text\n+ ## Rule\n```\n"))))
        "a change is not a code block")))

(deftest a-view-of-any-file-matches-it-to-the-character
  (let [file "(Types\n  chronos)\n\n## not a heading\n"
        read-module (fn [repo p]
                      (same! "chronos" repo) (same! ".ethos/data/chronos.ethos" p)
                      file)
        opts {:read-module read-module}
        proposal "## Proposal 1: chronos › .ethos/data/chronos.ethos\n- (Types\n"
        heading "## chronos › .ethos/data/chronos.ethos\n\n"]
    (is (= [] (check (str "# B\n" heading "```ethos\n" (str/trimr file) "\n```\n\n" proposal) opts)))
    (is (= [] (check (str "# B\n" heading "````\n" (str/trimr file) "\n````\n\n" proposal) opts)))
    (is (= "context-module-differs"
           (:reason (first (check (str "# B\n" heading "```ethos\n" (str/trimr (str/replace file "chronos" "kronos")) "\n```\n\n" proposal) opts)))))
    (is (= "context-module-unavailable"
           (:reason (first (check (str "# B\n" heading "```ethos\n" (str/trimr file) "\n```\n\n" proposal) {:read-module throwing})))))
    (is (seq (check (str "# B\n## chronos › ../x.ethos\n```ethos\nx\n```\n" proposal) opts)))
    (is (seq (check (str "# B\n## chronos › /etc/passwd\n```ethos\nx\n```\n" proposal) opts)))
    (is (seq (check (str "# B\n## psyche-belief › src/x.rs\n```rust\nx\n```\n" proposal) opts))
        "context repositories hold only authored modules")))

(deftest a-module-view-with-cross-referencing-ethos-fences-is-authenticated-as-source
  (let [body (str "A request.\n\n```ethos\nSendableRequest.[ Done.{ RequestId String } ]\n"
                  "RequestId.String\n```\n\nThe delivered request.\n\n"
                  "```ethos\nDeliveredRequest.[ Order.{ RequestId String } ]\n```\n")
        read-module (fn [repo p]
                      (same! "psyche-belief" repo) (same! "vision/flow-nexus.md" p)
                      (str "---\ndescription: A fixture.\ndependencies: []\n---\n\n" body))
        opts {:read-module read-module}
        heading (str "## psyche-belief › vision/flow-nexus.md\n\n" "::: description\nA fixture.\n:::\n\n")
        proposal "## Proposal 1: psyche-belief › vision/example.md\n+ A proposal.\n"]
    (is (= [] (check (str "# A book\n\n" heading body "\n" proposal) opts))
        "the second fence uses a type only the first declares")
    (is (= "context-module-differs"
           (:reason (first (check (str "# A book\n\n" heading (str/replace body "RequestId.String" "RequestId.Integer")
                                       "\n" proposal) opts))))
        "a view that differs from the module is refused")))

(deftest a-module-view-accepts-every-version-file-name
  (doseq [version ["0.md" "0-1.md" "all.md"]]
    (let [path (str "vision/flow-nexus/" version)
          body "A rule.\n"
          read-module (fn [repo p]
                        (same! "psyche-belief" repo) (same! path p)
                        (str "---\ndescription: A fixture.\ndependencies: []\n---\n\n" body))
          opts {:read-module read-module}
          source (str "# A book\n\n## psyche-belief › " path "\n\n::: description\nA fixture.\n:::\n\n" body
                      "\n## Proposal 1: psyche-belief › " path "\n+ A proposal.\n")]
      (is (= [] (check source opts)) (str "a module view of " path)))))

(deftest removal-only-or-deleted-file-passes
  (is (= [] (reasons "# A book\n## Proposal 1: chronos › a.ethos\n- Old line.\n")))
  (is (= [] (reasons "# A book\n## Proposal 1: chronos › a.ethos, a deleted file\nIt goes.\n")))
  (is (some #{"no-change-in-proposal"} (reasons "# A book\n## Proposal 1: chronos › a.ethos\nText only.\n"))))

(deftest unlabelled-diagram-fence-outside-a-section
  (let [fig "```\n┌───┐   draws   ┌───┐\n│ a │ ───────▶ │ b │\n└───┘          └───┘\n```\n"
        ascii "```\n+---+\n| a |\n+---+\n  |\n  v\n+---+\n| b |\n+---+\n```\n"]
    (is (= [] (reasons (str "# A book\n" fig after-title*))))
    (is (= [] (reasons (str "# A book\n" ascii after-title*))))
    (is (= ["text-outside-proposal-without-module"]
           (reasons (str "# A book\n```\nJust some prose here.\n```\n" after-title*))))))

(def located "### Proposal 1: Replace · psyche-belief › vision/book.md\n")

(deftest comment-comes-first-once
  (is (= [] (check (str located "::: comment\nWhy it is proposed.\n:::\n\n- Old.\n+ New.\n"))))
  (is (= ["comment-after-change"] (reasons (str located "- Old.\n+ New.\n\n::: comment\nToo late.\n:::\n"))))
  (is (= ["second-comment-in-proposal"] (reasons (str located "::: comment\nOne.\n:::\n\n::: comment\nTwo.\n:::\n\n+ New.\n"))))
  (is (= ["comment-outside-proposal" "missing-proposal"] (reasons "::: comment\nLoose.\n:::\n")))
  (is (= ["comment-container-required"] (reasons (str located "**Comment** Legacy.\n\n+ New.\n")))))

(deftest each-alternative-is-its-own-proposal
  (is (= [] (check (str located "- Old.\n+ One.\n\n"
                        "### Proposal 2: Replace, another way · psyche-belief › vision/book.md\n\n- Old.\n+ Two.\n"))))
  (is (= [] (check (str located "::: comment\nA lone proposal.\n:::\n\n- Old.\n+ One.\n")))))

(deftest proposal-prose-is-authenticated-as-one-module-paragraph
  (let [module (str "---\ndescription: fixture\ndependencies: []\n---\n\n"
                    "First paragraph wraps\nacross two lines.\n\nSecond paragraph.\n")
        opts {:read-module (fn [repo path]
                             (same! "psyche-belief" repo)
                             (same! "vision/book.md" path)
                             module)}]
    (is (= [] (check (str located "First paragraph wraps across two lines.\n\n+ New.\n") opts))
        "layout whitespace alone is normalized")
    (is (= ["proposal-module-text-absent"]
           (reasons (str located "First paragraph wraps Second paragraph.\n\n+ New.\n") opts))
        "paragraphs are not assembled across their boundary")
    (is (= ["proposal-module-text-absent"]
           (reasons (str located "First paragraph wraps across two lines. Extra.\n\n+ New.\n") opts))
        "the paragraph is not accepted as a substring")
    (is (= [] (check (str located "::: comment\nAuthor explanation.\n:::\n\n+ New.\n") opts)))))

(deftest shown-is-an-exact-contiguous-current-module-excerpt
  (let [module "First line.\nSecond line.\n\n- A real list item.\nLast line.\n"
        opts {:read-module (fn [repo path]
                             (same! "psyche-belief" repo)
                             (same! "vision/book.md" path)
                             module)}
        source (fn [body] (str located "::: shown\npsyche-belief › vision/book.md\n" body "\n:::\n\n+ New.\n"))]
    (is (= [] (check (source "First line.\nSecond line.") opts)))
    (is (= [] (check (source "- A real list item.\nLast line.") opts))
        "an exact module list is current text, not a coloured change")
    (is (= ["shown-module-text-absent"] (reasons (source "First line.\nInvented.") opts)))
    (is (= [] (check (source "line.\nSecond line.") opts))
        "an excerpt may begin partway through its first line, at a word")
    (is (= ["shown-module-text-absent"] (reasons (source "irst line.\nSecond line.") opts))
        "a partial word is not an excerpt")
    (is (= ["shown-module-text-absent"] (reasons (source "+ Current change.") opts)))
    (is (= ["shown-location-invalid"]
           (reasons (str located "::: shown\nnot a location\nFirst line.\n:::\n\n+ New.\n") opts)))
    (is (= ["shown-excerpt-empty"]
           (reasons (str located "::: shown\npsyche-belief › vision/book.md\n:::\n\n+ New.\n") opts)))))

(deftest a-bare-plus-is-a-blank-added-line
  (is (= [] (check (str located "+ First added paragraph.\n+\n+ Second added paragraph.\n"))))
  (is (= [] (check (str located "+ ```rust\n+ a\n+\n+ b\n+ ```\n")))))

(def sig "Created by Opus.\n")

(deftest the-presentation-kind
  (let [proposal "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n"]
    (doseq [kind ["" " Proposal" " Review" " Account"]]
      (is (= [] (check (str "Presentation.{ «T»" kind " }\n\n# T\n\n" proposal))) kind))
    (is (= ["presentation-kind-unknown"] (reasons (str "Presentation.{ «T» Essay }\n\n# T\n\n" proposal))))
    (is (= ["missing-proposal"] (reasons "Presentation.{ «T» Review }\n\n# T\n\n")) "a review shows landed changes")))

(deftest an-account-holds-prose-and-headings
  (let [account "Presentation.{ «T» Account }\n\n# T\n\nCreated by Fable.\n\n## The gist\n\nIt happened so.\n\n### What followed\n\nMore prose.\n"]
    (is (= [] (check account)) "no missing-proposal either")
    (is (= [] (check (str account "\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n"))))
    (is (= ["no-change-in-proposal" "proposal-module-text-absent"]
           (reasons (str account "\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\nOnly prose.\n")
                    {:read-module (fn [& _] "Existing paragraph.")}))
        "a proposal inside an account is checked as a proposal")
    (is (= ["missing-proposal" "text-outside-proposal-without-module"]
           (reasons "# T\n\nProse in a proposal book.\n")))
    (is (= ["missing-proposal" "text-outside-proposal-without-module"]
           (reasons "Presentation.{ «T» Review }\n\n# T\n\nProse in a review.\n")))))

(deftest an-account-accepts-code-fences
  (let [account "Presentation.{ «T» Account }\n\n# T\n\nCreated by Fable.\n\n## The gist\n\n"]
    (is (= [] (check (str account "```rust\nfn f() {}\n```\n"))) "labelled code in an account")
    (is (= [] (check (str account "```clojure\n(+ 1 2)\n```\n\nProse after.\n"))))
    (is (= ["missing-proposal" "text-outside-proposal-without-module"]
           (reasons "Presentation.{ «T» Review }\n\n# T\n\n```rust\nfn f() {}\n```\n"))
        "other kinds are unchanged")))

(deftest the-signature-line-is-accepted-for-every-kind
  (doseq [kind ["" " Review" " Account"]]
    (is (= [] (check (str "Presentation.{ «T»" kind " }\n\n# T\n\n" sig "\n" after-title*)))
        (str "signature under kind" kind)))
  (is (= ["text-outside-proposal-without-module"]
         (reasons (str "# T\n\n" sig "\nOther prose.\n\n" after-title*)))
      "only the paragraph that opens Created by"))

(deftest a-legacy-signature-requires-only-a-valid-creator
  (let [source (fn [signature]
                 (str "Presentation.{ WhereAVectorIsRead.1 }\n\n# WhereAVectorIsRead.1\n\n"
                      signature "\n\n" after-title*))]
    (is (= [] (reasons (source "Created by Fable. Drawn by Sonnet."))))
    (is (= [] (reasons (source "Created by Fable. Drawn by the visualizer."))))
    (is (= ["subtitle-not-creator"] (reasons (source "Created by Nobody. Drawn by Fable."))))))

(deftest mermaid-figures
  (let [mermaid (str "```mermaid\nflowchart LR\n    a[\"x\"] -- \"to\" --> b[\"b\"]\n```\n")
        long-mermaid (str "```mermaid\nflowchart LR\n    a[\"" (rep "x" 80) "\"] -- \"to\" --> b[\"b\"]\n```\n")]
    (is (= [] (reasons (str "# T\n\n" mermaid "\n" after-title*))) "a context figure outside a proposal")
    (is (= [] (reasons (str good "\n" mermaid))) "Mermaid figure")
    (is (= [] (reasons (str located "- Old.\n+ New.\n\n" (str/replace mermaid #"(?m)^" "+ ")))))
    (is (= [] (reasons (str "### Proposal 1: A · psyche-belief › vision/book.md\n\n"
                            (str/replace mermaid #"(?m)^(.)" "+ $1")))) "a signed opener is a fence and its change")
    (is (= [] (reasons (str good long-mermaid))) "wide Mermaid")
    (is (= [] (reasons (str good "```rust\n" (rep "x" 180) "\n```\n")))
        "wide code publishes")
    (is (= [] (reasons (str good "+ ```rust\n+ " (rep "x" 180) "\n+ ```\n")))
        "wide code nested in a diff fence publishes")))

(deftest proposal-fences-name-their-language
  (is (= ["fence-language-required"]
         (reasons "### Proposal 1: Code · repo › x.md\n+ Added.\n\n```\nplain text\n```\n")))
  (is (= ["fence-language-required"]
         (reasons "### Proposal 1: Code · repo › x.md\n+ Added.\n\n```\n+ added\n```\n")))
  (is (= ["fence-language-required"]
         (reasons "### Proposal 1: Code · repo › x.md\n+ Added.\n\n```\n- removed\n```\n")))
  (is (= []
         (reasons "### Proposal 1: Code · repo › x.md\n+ Added.\n\n```text\nplain text\n```\n"))))

(deftest removed-bare-fences-preserve-the-authenticated-module
  (let [module "---\ndescription: Signal.\n---\n\n## Input and output\n\n```\nSignal\n[]\n```\n"
        source (str "# Signal\n\n## repo › vision/signal/0.md\n\n"
                    "::: description\nSignal.\n:::\n\n"
                    "#### Proposal 1: Signal · repo › vision/signal/0.md\n\n"
                    "::: comment\nReplace the declaration.\n:::\n\n"
                    "- ## Input and output\n\n- ```\n- Signal\n- []\n- ```\n\n+ A value.\n")
        opts {:read-module (fn [_ _] module)}]
    (is (= [] (check source opts)))
    (is (= ["context-module-differs"]
           (reasons (str/replace source "- ```\n- Signal" "- ```ethos\n- Signal") opts))
        "giving the removed fence a language changes the authenticated module")
    (is (= ["fence-language-required"]
           (reasons (str source "\n+ ```\n+ added\n+ ```\n") opts)))
    (is (= []
           (check (str source "\n+ ```text\n+ added\n+ ```\n") opts)))))

;; A proposal in place: inside a module view, at the place its added lines land.
(def in-place-module
  "---\ndescription: A fixture.\n---\n\n## The rule\n\nFirst line.\n\nSecond line.\n\n- a bullet\n")
(def in-place-opts
  {:read-module (fn [repo file] (same! "psyche-belief" repo) (same! "vision/rule.md" file) in-place-module)})
(defn bare-in-place-book [& view]
  (str "# A book\n\n## psyche-belief › vision/rule.md\n\n" (apply str view)))
(defn in-place-book [& view]
  (apply bare-in-place-book "::: description\nA fixture.\n:::\n\n" view))
(def in-place-p1
  (str "#### Proposal 1: Added · psyche-belief › vision/rule.md\n\n::: comment\nWhy.\n:::\n\n"
       "+ Added line.\n\n```mermaid\n+ flowchart TB\n+     a --> b\n```\n\n"))

(deftest a-proposal-stands-in-place-inside-its-module-view
  (testing "the view without its in-place proposals is the module as it stands"
    (is (= [] (check (in-place-book "## The rule\n\nFirst line.\n\n" in-place-p1 "Second line.\n\n- a bullet\n") in-place-opts)))
    (is (= [] (check (in-place-book "## The rule\n\nFirst line.\n\nSecond line.\n\n- a bullet\n\n" in-place-p1) in-place-opts))
        "at the module's end")
    (is (= [] (check (in-place-book "## The rule\n\n" in-place-p1
                                    "#### Proposal 2: psyche-belief › vision/rule.md\n\n+ Another.\n\n"
                                    "First line.\n\nSecond line.\n\n- a bullet\n") in-place-opts))
        "two proposals at one place, the second without a comment"))
  (testing "the unmarked lines are authenticated"
    (is (= ["context-module-differs"]
           (reasons (in-place-book "## The rule\n\nFirst line.\n\n" in-place-p1 "Second line, changed.\n\n- a bullet\n") in-place-opts)))
    (is (= ["context-module-differs"]
           (reasons (in-place-book "## The rule\n\nFirst line.\n" in-place-p1 "Second line.\n\n- a bullet\n") in-place-opts))
        "the heading stands after a blank line, as a paragraph boundary"))
  (testing "its form"
    (is (= ["in-place-proposal-elsewhere"]
           (reasons (in-place-book "## The rule\n\n#### Proposal 1: X · psyche-belief › vision/other.md\n\n+ A.\n\n"
                                   "First line.\n\nSecond line.\n\n- a bullet\n") in-place-opts)))
    (is (= ["no-change-in-proposal"]
           (reasons (in-place-book "## The rule\n\n#### Proposal 1: X · psyche-belief › vision/rule.md\n\n::: comment\nWhy.\n:::\n\n"
                                   "First line.\n\nSecond line.\n\n- a bullet\n") in-place-opts)))
    (is (= ["comment-after-change"]
           (reasons (in-place-book "## The rule\n\n#### Proposal 1: X · psyche-belief › vision/rule.md\n\n+ A.\n\n::: comment\nWhy.\n:::\n\n"
                                   "First line.\n\nSecond line.\n\n- a bullet\n") in-place-opts)))
    (is (= ["mixed-mermaid-change"]
           (reasons (in-place-book "## The rule\n\n#### Proposal 1: X · psyche-belief › vision/rule.md\n\n```mermaid\n+ flowchart TB\n\n+     a --> b\n```\n\n"
                                   "First line.\n\nSecond line.\n\n- a bullet\n") in-place-opts)))
    (is (some #{"in-place-proposal-outside-module-view"}
              (reasons "# A book\n\n#### Proposal 1: X · psyche-belief › vision/rule.md\n\n+ A.\n")))))

(deftest in-place-removal-replacement-move-and-many-module-views
  (let [modules {"old.md" "## Old\n\nThe old words stay.\n\nMoved line.\n"
                 "new.md" "## New\n"}
        opts {:read-module (fn [repo path]
                             (same! "repo" repo)
                             (get modules path))}
        source (str "# B\n\n## repo › old.md\n\n## Old\n\n"
                    "#### Proposal 7: Replace · repo › old.md\n\n"
                    "- The old words stay.\n-\n+ The new words stay.\n+\n"
                    "#### Proposal 7: Move · repo › old.md, and repo › new.md\n\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved line.\n:::\n\n"
                    "## repo › new.md\n\n## New\n\n"
                    "#### Proposal 7: Add · repo › new.md\n\n+ Added at the destination.\n")]
    (is (= [] (check source opts))
        "one proposal number can carry edits in two authenticated module views")
    (is (some #{"malformed-in-place-move"}
              (reasons (str/replace source "to: repo › new.md" "to: repo › elsewhere.md") opts))
        "a move heading, source view and from/to locations must agree")))

(deftest an-in-place-move-can-leave-the-end-of-a-current-line
  (let [module (str "## Routes\n\n"
                    "The route definition leaves. Field reaches Psyche through Mind.\n\n"
                    "After.\n")
        opts {:read-module (fn [_ _] module)}
        source (str "# B\n\n## repo › old.md\n\n"
                    "#### Proposal 6: Routes · repo › old.md, and repo › new.md\n\n"
                    "- ## Routes\n-\n- The route definition leaves.\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                    "Field reaches Psyche through Mind.\n:::\n"
                    "-\nAfter.\n")]
    (is (= [] (check source opts))
        "adjacency says the moved text followed the removed text on one current source line")
    (is (some #{"context-module-differs"}
              (reasons (str/replace source "- The route definition leaves.\n:::"
                                    "- The route definition leaves.\n\n:::") opts))
        "a blank before the move says it was a whole source line")))

;; A moved passage edited on its way: written once, its changed words marked in place.
(def edited-move
  (str "### Proposal 1: Move · repo › old.md, and repo › new.md\n\n"
       "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
       "A rule moves with its [-whole-][+one+] subject, [+read once,+] and names [-`vision:complex:1`-][+`vision:flow-nexus:1`+].\n"
       ":::\n"))

(deftest a-move-carries-its-edit-in-word-marks
  (is (= [] (check edited-move)) "removed and added words inside a proposed move")
  (is (= [] (check (str/replace edited-move "::: move proposed" "::: move landed"))) "and inside a landed one")
  (is (= [] (check (str "### Proposal 1: Move · repo › old.md, and repo › new.md\n\n"
                        "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nUnchanged.\n:::\n")))
      "a move with no edit")
  (is (= [] (check (str/replace edited-move "A rule moves" "```clojure\n(get [-1 0] 0)\n```\n\nA rule moves")))
      "a fenced line in a move carries no marks")
  (is (= [] (check (str/replace edited-move "A rule moves" "Code `[-x` is code. A rule moves")))
      "a code span carries no marks")
  (is (= ["unclosed-word-mark"] (reasons (str/replace edited-move "`+]." "`."))))
  (is (= ["nested-word-mark"] (reasons (str/replace edited-move "[+read once,+]" "[+read once,")))
      "a mark left open before another closes after it")
  (is (= ["empty-word-mark"] (reasons (str/replace edited-move "[-whole-]" "[- -]"))))
  (is (= ["nested-word-mark"] (reasons (str/replace edited-move "[-whole-]" "[-whole [+all+]-]"))))
  (is (= [7] (mapv :line (check (str/replace edited-move "`+]." "`.")))) "the line of the fault"))

(deftest an-in-place-move-is-the-source-text-with-its-edit-undone
  (let [module "## Rules\n\nA rule moves with its whole subject, and stays.\n"
        opts {:read-module (fn [_ _] module)}
        source (str "# B\n\n## repo › old.md\n\n## Rules\n\n"
                    "#### Proposal 1: Move · repo › old.md, and repo › new.md\n\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                    "A rule moves with its [-whole-][+one+] subject, [+read once,+] and [+still +]stays.\n:::\n")]
    (is (= [] (check source opts)) "removed words kept and added words left out are the module as it stands")
    (is (some #{"context-module-differs"} (reasons (str/replace source "[-whole-]" "[+whole+]") opts))
        "a word the module holds is not marked added")
    (is (some #{"unclosed-word-mark"} (reasons (str/replace source "[+still +]" "[+still ") opts)))))

;; A line added to a moved passage, a heading among them.
(def added-move
  (str "### Proposal 1: Move · repo › old.md, and repo › new.md\n\n"
       "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
       "## Rules\n\nA rule moves.\n\n+ ## Added heading\n\n+ An added line.\n\nThe tail.\n"
       ":::\n"))

(deftest a-move-carries-added-lines
  (is (= [] (check added-move)) "an added heading and an added line, proposed")
  (is (= [] (check (str/replace added-move "::: move proposed" "::: move landed"))) "and landed")
  (is (= [] (check (str/replace added-move "A rule moves.\n" "A rule moves.\n\n```text\n+ code\n```\n")))
      "a plus line in a code fence is code")
  (is (= ["empty-added-move-line"] (reasons (str/replace added-move "+ ## Added heading\n\n+ An added line." "+ ")))
      "an added line with nothing after it")
  (is (= ["empty-added-move-line"] (reasons (str/replace added-move "+ ## Added heading\n\n+ An added line." "+")))
      "a bare plus alone")
  (is (= [] (check (str/replace added-move "+ ## Added heading\n\n+ An added line." "+ First.\n+\n+ Second.")))
      "a bare plus is a blank line inside an addition"))

(deftest an-in-place-move-leaves-its-added-lines-out-of-the-comparison
  (let [module "## Rules\n\nA rule moves.\n\nThe tail.\n"
        opts {:read-module (fn [_ _] module)}
        source (str "# B\n\n## repo › old.md\n\n## Rules\n\n"
                    "#### Proposal 1: Move · repo › old.md, and repo › new.md\n\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                    "A rule moves.\n\n+ ## Added heading\n\n+ An added line.\n\nThe tail.\n:::\n")]
    (is (= [] (check source opts)) "the module as it stands, the added lines left out")
    (is (some #{"context-module-differs"} (reasons (str/replace source "The tail." "The end.") opts))
        "the passage still has to match")
    (is (some #{"empty-added-move-line"} (reasons (str/replace source "+ ## Added heading\n\n+ An added line." "+") opts)))))

;; The closing Questions section of a Proposal book: plain prose after the last proposal, to the end.
(def with-comment-proposal
  (str located "::: comment\nWhy it is proposed.\n:::\n\n- Old.\n+ New.\n"))
(def questions "\n## Questions\n\n1. Is it so?\n2. Or else?\n")

(deftest a-questions-section-closes-a-proposal-book
  (testing "accepted after a proposal that has a comment, with no second-comment error"
    (is (= [] (check (str with-comment-proposal questions))))
    (is (= [] (check (str with-comment-proposal "## Questions\nIs it so?\n"))) "no blank line before the heading, prose only")
    (is (= [] (check (str with-comment-proposal "\n## Proposal 2: Replace again · psyche-belief › vision/book.md\n\n- Old.\n+ Newer.\n"
                          questions)))
        "after the last of several proposals"))
  (testing "after a proposal in place"
    (is (= [] (check (in-place-book "## The rule\n\nFirst line.\n\n" in-place-p1 "Second line.\n\n- a bullet\n\n## Questions\n\n1. Is it so?\n")
                     in-place-opts))))
  (testing "a book without the section stays as it is"
    (is (= [] (check with-comment-proposal))))
  (testing "heading and place"
    (is (= ["missing-proposal" "questions-without-proposal"]
           (reasons "# A book\n\n## Questions\n\n1. Is it so?\n"))
        "a Questions section follows a proposal")
    (is (some #{"heading-outside-proposal-without-module"}
              (reasons (str with-comment-proposal "\n### Questions\n\n1. Is it so?\n")))
        "only the exact level-two heading is the section")
    (is (some #{"heading-outside-proposal-without-module"}
              (reasons (str with-comment-proposal "\n## Questions for you\n\n1. Is it so?\n")))))
  (testing "nothing else follows or sits in it"
    (let [refused (fn [more] (reasons (str with-comment-proposal questions more)))]
      (is (= ["heading-after-questions"] (refused "\n## Another\n")))
      (is (= ["heading-after-questions"] (refused "\n### Another\n")))
      (is (= ["heading-after-questions"] (refused "\n## Questions\n\n1. Again?\n")))
      (is (= "proposal-after-questions"
             (first (refused "\n### Proposal 3: Late · psyche-belief › vision/book.md\n\n- Old.\n+ Late.\n")))
          "a proposal after it names its own error first")
      (is (= ["comment-in-questions"] (refused "\n::: comment\nWhy.\n:::\n")))
      (is (= ["shown-in-questions"] (refused "\n::: shown\npsyche-belief › vision/book.md\nText.\n:::\n")))
      (is (= ["move-in-questions"] (refused "\n::: move proposed\nfrom: a › b.md\nto: c › d.md\n\nText.\n:::\n")))
      (is (= ["change-in-questions"] (refused "\n+ An added line.\n")))
      (is (= ["change-in-questions"] (refused "\n- A removed line.\n")))
      (is (= ["change-in-questions"] (refused "\n+\n")))
      (is (= ["code-fence-in-questions"] (refused "\n```text\ncode\n```\n")))))
  (testing "the heading may carry trailing spaces"
    (is (= [] (check (str with-comment-proposal "\n## Questions  \n\n1. Is it so?\n"))))))

;; Every kind of page may close with the section: Proposal, Review and Account, in either form.
(def ^:private head (fn [kind] (str "Presentation.{ «T» " kind " }\n\n# T\n\nCreated by Fable.\n\n")))

(deftest a-questions-section-closes-every-kind-of-page
  (doseq [kind ["Proposal" "Review" "Account"]]
    (testing (str "a " kind " page")
      (is (= [] (check (str (head kind) with-comment-proposal questions))) "after a proposal")
      (is (= [] (check (str (head kind) "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n"
                            "## Questions\nIs it so?\n")))
          "with no blank line before the heading")
      (is (= [] (check (str (head kind) "## psyche-belief › vision/rule.md\n\n::: description\nA fixture.\n:::\n\n## The rule\n\nFirst line.\n\n"
                            (if (= kind "Review")
                              (str/replace in-place-p1 "\n\n::: comment" "\n\n::: proposed\n\n::: comment")
                              in-place-p1)
                            "Second line.\n\n- a bullet\n" questions)
                       in-place-opts))
          "after a proposal in place, closing its module view")
      (is (= ["heading-after-questions"]
             (reasons (str (head kind) with-comment-proposal questions "\n## Another\n")))
          "it runs to the end of the source")
      (is (= ["change-in-questions"]
             (reasons (str (head kind) with-comment-proposal questions "\n+ An added line.\n")))
          "it holds plain prose")))
  (testing "a Review proposal declared proposed, then the section"
    (is (= [] (check (str (head "Review") "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: proposed\n\n- Old.\n+ New.\n"
                          questions)))))
  (testing "an Account closes its own prose with it, proposals or none"
    (is (= [] (check (str "Presentation.{ «An account» Account }\n\n# An account\n\n## Questions\n\nProse.\n"))))
    (is (= [] (check (str (head "Account") "## What happened\n\nThe build went green.\n" questions))))
    (is (= ["heading-after-questions"]
           (reasons (str (head "Account") "## What happened\n\nProse.\n" questions "\n## Later\n\nMore.\n")))))
  (testing "a Proposal or Review page asks its questions of a proposal"
    (is (= ["missing-proposal" "questions-without-proposal"] (reasons (str (head "Review") questions))))))

(deftest executable-checks-the-questions-form
  (let [file (str (fs/create-temp-file {:suffix ".md"}))]
    (spit file (str "# A book\n\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: comment\nWhy.\n:::\n\n- Old.\n+ New.\n"
                    "\n## Questions\n\n1. Is it so?\n\n## Another\n"))
    (let [{:keys [exit err]} (sh "bb" program file)]
      (is (= 1 exit))
      (is (str/includes? err "heading-after-questions")))))

(def ^:private review-head "Presentation.{ «T» Review }\n\n# T\n\n")
(def ^:private marked "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: proposed\n\n::: comment\nWhy.\n:::\n\n- Old.\n+ New.\n")

(deftest a-review-proposal-declares-itself-proposed
  (testing "the first nonblank line under the heading of a proposal of a Review"
    (is (= [] (check (str review-head marked))))
    (is (= [] (check (str review-head "### Proposal 1: Landed · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n\n" marked)))
        "landed and proposed parts in one review")
    (is (= [] (check (str review-head "### Proposal 1: Replace · psyche-belief › vision/book.md\n::: proposed\n- Old.\n+ New.\n")))
        "with no comment and no blank line"))
  (testing "refused where it is not a Review's proposal heading's first line"
    (is (= ["proposed-outside-review"] (reasons (str "# T\n\n" marked))) "a Proposal page")
    (is (= ["proposed-outside-review"] (reasons (str "Presentation.{ «T» Proposal }\n\n# T\n\n" marked))))
    (is (= ["proposed-outside-review"] (reasons (str "Presentation.{ «T» Account }\n\n# T\n\nCreated by Fable.\n\n" marked))))
    (is (= ["missing-proposal" "proposed-outside-proposal"] (reasons (str review-head "::: proposed\n"))))
    (is (= ["proposed-not-first-in-proposal"]
           (reasons (str review-head "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: comment\nWhy.\n:::\n\n::: proposed\n\n- Old.\n+ New.\n"))))
    (is (= ["proposed-not-first-in-proposal"]
           (reasons (str review-head "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n- Old.\n::: proposed\n+ New.\n"))))
    (is (= ["proposed-not-first-in-proposal"]
           (reasons (str review-head "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: proposed\n::: proposed\n- Old.\n+ New.\n"))) "twice")
    (is (= ["malformed-proposed-marker"]
           (reasons (str review-head "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n::: proposed now\n- Old.\n+ New.\n")))))
  (testing "a Proposal book's Questions refuse it too"
    (is (= ["proposed-in-questions"]
           (reasons (str "# T\n\n" "### Proposal 1: Replace · psyche-belief › vision/book.md\n\n- Old.\n+ New.\n" "\n## Questions\n\n::: proposed\n")))))
  (testing "in place, the marker is the first nonblank line under the in-place heading"
    (let [view (fn [kind marker]
                 (str "Presentation.{ «T»" kind " }\n\n# T\n\n## psyche-belief › vision/rule.md\n\n::: description\nA fixture.\n:::\n\n## The rule\n\nFirst line.\n\n"
                      "#### Proposal 1: Added · psyche-belief › vision/rule.md\n\n" marker
                      "::: comment\nWhy.\n:::\n\n+ Added line.\n\nSecond line.\n\n- a bullet\n"))
          module in-place-opts]
      (is (= [] (check (view " Review" "::: proposed\n\n") module)))
      (is (some #{"context-module-differs"} (reasons (view " Review" "") module))
          "a landed addition must exist in the module; the unchanged source is refused")
      (is (= ["proposed-outside-review"] (reasons (view "" "::: proposed\n\n") module)))
      (is (= ["proposed-outside-review"] (reasons (view " Proposal" "::: proposed\n\n") module))))))

;; A module's description: a `::: description` container at the head of its
;; module view or proposal, never front matter.
(def description-body "## The rule\n\nFirst line.\n\nSecond line.\n\n- a bullet\n")
(def description-proposal "### Proposal 1: X · psyche-belief › vision/rule.md\n\n+ Added.\n")
(defn description-view [& view]
  (str (apply bare-in-place-book view) "\n" description-proposal))
(defn description-proposal-book [& body]
  (str "# A book\n\n### Proposal 1: Describe · psyche-belief › vision/rule.md\n\n" (apply str body)))

(deftest a-module-view-shows-its-description-as-it-stands
  (testing "authenticated against the module's front matter"
    (is (= [] (check (description-view "::: description\nA fixture.\n:::\n\n" description-body) in-place-opts)))
    (is (= [] (check (description-view "::: description\nA\nfixture.\n:::\n\n" description-body) in-place-opts))
        "hard-wrapped, it is one text")
    (is (= ["module-view-without-description"] (reasons (description-view description-body) in-place-opts))
        "a module that has a description shows it")
    (is (= [] (check (description-view description-body) {:read-module (fn [_ _] description-body)}))
        "a module with no description has none to show")
    (is (= ["module-description-differs"]
           (reasons (description-view "::: description\nAnother fixture.\n:::\n\n" description-body) in-place-opts)))
    (is (= ["module-description-differs"]
           (reasons (description-view "::: description\nA fixture.\n:::\n\n" description-body)
                    {:read-module (fn [_ _] description-body)}))
        "a module with no description has none to show")
    (is (= ["context-module-unavailable"]
           (reasons (description-view "::: description\nA fixture.\n:::\n\n" description-body) {:read-module throwing}))))
  (testing "its form"
    (is (= ["description-change-outside-proposal"]
           (reasons (description-view "::: description\n- A fixture.\n+ A better one.\n:::\n\n" description-body) in-place-opts)))
    (is (some #{"description-not-at-head"}
              (reasons (description-view "## The rule\n\n::: description\nA fixture.\n:::\n\nFirst line.\n\nSecond line.\n\n- a bullet\n") in-place-opts)))
    (is (= ["unclosed-description-container"]
           (reasons (str "# A book\n\n## psyche-belief › vision/rule.md\n\n::: description\nA fixture.\n" description-body "\n" description-proposal) in-place-opts)))
    (is (= ["empty-description-container"]
           (reasons (description-view "::: description\n\n:::\n\n" description-body) in-place-opts)))))

(deftest raw-front-matter-is-refused
  (is (= ["front-matter-in-module-view" "description-as-front-matter"]
         (reasons (description-view "---\ndescription: A fixture.\n---\n\n" description-body) in-place-opts)))
  (is (= ["description-as-front-matter" "description-as-front-matter"]
         (reasons (description-proposal-book "- description: Old.\n+ description: New.\n"))))
  (is (= ["description-as-front-matter"]
         (reasons (str "# A book\n\n## psyche-belief › vision/rule.md\n\n::: description\nA fixture.\n:::\n\n## The rule\n\n"
                       "#### Proposal 1: X · psyche-belief › vision/rule.md\n\n+ description: New.\n\n"
                       "First line.\n\nSecond line.\n\n- a bullet\n")
                  in-place-opts))
      "in place too")
  (is (= [] (check "# A book\n\n### Proposal 1: Y · repo › ci.yaml\n\n+ description: A job.\n"))
      "a YAML file's own key is its text")
  (is (= [] (check (description-proposal-book "```text\n+ description: Quoted.\n```\n")))
      "a line in a code fence is code"))

(deftest a-proposal-changes-or-creates-a-description
  (testing "changed: removed lines then added lines, at the head"
    (is (= [] (check (description-proposal-book "::: comment\nWhy.\n:::\n\n::: description\n- Old words.\n+ New words.\n:::\n\n+ Added.\n")
                     {:read-module throwing})))
    (is (= [] (check (description-proposal-book "::: description\n- Old\n- words.\n\n+ New\n+ words.\n:::\n")
                     {:read-module throwing}))
        "a changed description is a change of its own"))
  (testing "a new module shown whole"
    (is (= [] (check (str "# A book\n\n### Proposal 1: New · psyche-belief › vision/new/0.md, a new file\n\n"
                          "::: description\n+ What the new module is about.\n:::\n\n+ ## A rule\n\n+ The rule.\n")
                     {:read-module throwing}))))
  (testing "a new Markdown module without a description is refused"
    (is (= ["new-module-without-description"]
           (reasons "# A book\n\n### Proposal 1: New · psyche-belief › vision/new/0.md, a new file\n\n+ ## A rule\n\n+ The rule.\n")))
    (is (= ["new-module-without-description"]
           (reasons "### Proposal 1: Move · psyche-belief › vision/old.md, and psyche-belief › vision/new.md, a new file\n+ Moved.\n")))
    (is (= [] (check "# A book\n\n### Proposal 1: New · psyche-belief › ethos/new.ethos, a new file\n\n+ Added.\n"))
        "a module that is not Markdown has no front matter"))
  (testing "as it stands, it is the module's"
    (is (= [] (check (description-proposal-book "::: description\nA fixture.\n:::\n\n+ Added.\n") in-place-opts)))
    (is (= ["module-description-differs"]
           (reasons (description-proposal-book "::: description\nAnother.\n:::\n\n+ Added.\n") in-place-opts)))
    (is (= ["description-without-module"]
           (reasons (str "# A book\n\n### Proposal 1: Move · psyche-belief › vision/rule.md, and psyche-belief › vision/new.md\n\n"
                         "::: description\nA fixture.\n:::\n\n+ Moved.\n")))))
  (testing "in place, at the head of its module view"
    (let [view (fn [description]
                 (str "# A book\n\n## psyche-belief › vision/rule.md\n\n"
                      "#### Proposal 1: Describe · psyche-belief › vision/rule.md\n\n::: comment\nWhy.\n:::\n\n"
                      "::: description\n" description ":::\n\n" description-body))]
      (is (= [] (check (view "- A fixture.\n+ A better fixture.\n") in-place-opts)))
      (is (= ["module-description-differs"] (reasons (view "- A plain fixture.\n+ A better fixture.\n") in-place-opts))
          "its removed text is the description as it stands")
      (is (= ["module-description-differs"] (reasons (view "+ A better fixture.\n") in-place-opts))
          "a module that has a description shows it removed")
      (is (= ["no-change-in-proposal" "in-place-description-unchanged"] (reasons (view "A fixture.\n") in-place-opts)))
      (is (some #{"description-not-at-head"}
                (reasons (str "# A book\n\n## psyche-belief › vision/rule.md\n\n## The rule\n\n"
                              "#### Proposal 1: D · psyche-belief › vision/rule.md\n\n::: description\n- A fixture.\n+ B.\n:::\n\n"
                              "First line.\n\nSecond line.\n\n- a bullet\n")
                         in-place-opts)))))
  (testing "malformed forms are refused"
    (doseq [[body reason] [["::: description\n+ New.\n- Old.\n:::\n" "malformed-description"]
                           ["::: description\n- Old.\nNew.\n:::\n" "malformed-description"]
                           ["::: description\n  Context.\n:::\n" "malformed-description"]
                           ["::: description\n-\n+\n:::\n" "malformed-description"]
                           ["::: description\n- Same.\n+ Same.\n:::\n" "description-change-changes-nothing"]
                           ["::: description\n:::\n" "empty-description-container"]
                           ["::: description now\n- Old.\n+ New.\n" "malformed-description-container"]
                           ["::: description\n- Old.\n+ New.\n" "unclosed-description-container"]
                           ["+ Added.\n\n::: description\n- Old.\n+ New.\n:::\n" "description-not-at-head"]
                           ["Module text.\n\n::: description\n- Old.\n+ New.\n:::\n" "description-not-at-head"]
                           ["::: description\n- Old.\n+ New.\n:::\n\n::: description\n- Old.\n+ New.\n:::\n" "second-description-in-proposal"]
                           ["::: comment\nWhy.\n::: description\n:::\n\n+ A.\n" "nested-container"]]]
      (is (some #{reason} (reasons (description-proposal-book body) {:read-module throwing})) body))
    (is (some #{"description-outside-proposal"} (reasons "# A book\n\n::: description\nText.\n:::\n")))
    (is (= ["description-in-questions"]
           (reasons (str (description-proposal-book "+ Added.\n") "\n## Questions\n\n::: description\n"))))))

(deftest landed-in-place-reviews-authenticate-the-added-side
  (let [review (fn [body] (str "Presentation.{ «B» Review }\n\n# B\n\n## repo › a.md\n\n"
                              "#### Proposal 1: Edit · repo › a.md\n\n" body))
        body "- Old.\n+ New.\n"
        opts {:read-module (fn [_ _] "New.\n")}]
    (is (= [] (check (review body) opts)))
    (is (some #{"context-module-differs"}
              (reasons (review body) {:read-module (fn [_ _] "Old.\n")})))
    (is (= [] (check (review (str "::: proposed\n\n" body))
                     {:read-module (fn [_ _] "Old.\n")})))
    (is (= [] (check (review "```rust\n- fn old() {}\n+ fn new() {}\n```\n")
                     {:read-module (fn [_ _] "```rust\nfn new() {}\n```\n")})))
    (is (= [] (check (review "::: description\n- Old description.\n+ New description.\n:::\n\n- Old.\n+ New.\n")
                     {:read-module (fn [_ _] "---\ndescription: New description.\n---\nNew.\n")})))
    (is (= [] (check (review "::: proposed\n\n::: description\n- Old description.\n+ New description.\n:::\n\n- Old.\n+ New.\n")
                     {:read-module (fn [_ _] "---\ndescription: Old description.\n---\nOld.\n")})))))

(deftest in-place-replacements-preserve-source-blank-lines
  (doseq [kind ["Proposal" "Review"]
          gap ["\n\n" "\n\n\n"]
          [change old new] [["- Old.\n+ New." "Old." "New."]
                            ["```rust\n- fn old() {}\n+ fn new() {}\n```"
                             "```rust\nfn old() {}\n```" "```rust\nfn new() {}\n```"]
                            ["- ```rust\n- fn old() {}\n- ```\n+ ```rust\n+ fn new() {}\n+ ```"
                             "```rust\nfn old() {}\n```" "```rust\nfn new() {}\n```"]]]
    (let [source (str "Presentation.{ «B» " kind " }\n\n# B\n\n## repo › a.md\n\n"
                      "Before.\n\n#### Proposal 1: Edit · repo › a.md\n\n"
                      "::: comment\nWhy.\n:::\n\n" change gap "After.\n")
          module (str "Before.\n\n" (if (= kind "Review") new old) gap "After.\n")]
      (is (= [] (check source {:read-module (fn [_ _] module)}))
          (str kind " preserves " (dec (count gap)) " blank lines"))
      (is (some #{"context-module-differs"}
                (reasons source {:read-module (fn [_ _] (str/replace module gap "\n"))}))
          "authentication still detects missing source spacing"))))

;; A move read where it lands: written in the view of the module it enters, a
;; placeholder standing in the view of the module it leaves.
(def ^:private move-modules
  {"old.md" "## Old\n\nStays.\n\nMoved line.\n\nAfter.\n"
   "new.md" "## New\n\nExisting.\n"})

(defn- modules-opts [modules]
  {:read-module (fn [repo path] (same! "repo" repo) (or (get modules path) (throw (Exception. "absent"))))})

(def ^:private source-view
  (str "## repo › old.md\n\n## Old\n\nStays.\n\n"
       "#### Proposal 2: Move · repo › old.md\n\n"
       "::: comment\nIt belongs with the new rule.\n:::\n\n"
       "::: moved proposed\nto: repo › new.md\n:::\n\nAfter.\n\n"))

(def ^:private entering-view
  (str "## repo › new.md\n\n## New\n\nExisting.\n\n"
       "#### Proposal 2: Move · repo › new.md\n\n"
       "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved line.\n:::\n"))

(deftest a-move-is-written-where-it-lands-and-its-placeholder-where-it-left
  (let [opts (modules-opts move-modules)]
    (is (= [] (check (str "# B\n\n" source-view entering-view) opts))
        "the placeholder stands for the passage in the module it leaves, as it stands")
    (is (= [] (check (str "# B\n\n" entering-view "\n" source-view) opts))
        "the placeholder may come before or after the move on the page")
    (is (= [] (check (str "# B\n\n" (str/replace source-view "#### Proposal 2: Move · repo › old.md"
                                                 "#### Proposal 2: Move · repo › old.md, and repo › new.md")
                          (str/replace entering-view "#### Proposal 2: Move · repo › new.md"
                                       "#### Proposal 2: Move · repo › old.md, and repo › new.md"))
                     opts))
        "either heading may name both modules")
    (is (= ["move-without-placeholder"]
           (reasons (str "# B\n\n" (str/replace source-view #"(?s)#### Proposal 2.*?:::\n\n::: moved.*?:::\n\n" "")
                         entering-view)
                    (modules-opts (assoc move-modules "old.md" "## Old\n\nStays.\n\nAfter.\n"))))
        "with both modules on the page, a move has its placeholder")
    (is (= ["context-module-differs" "moved-without-move"]
           (sort (reasons (str "# B\n\n" source-view
                               (str/replace entering-view #"(?s)#### Proposal 2.*" ""))
                          opts)))
        "a placeholder without its move stands for nothing")
    (is (= ["context-module-differs" "move-without-placeholder" "moved-without-move"]
           (sort (reasons (str "# B\n\n" (str/replace source-view "Proposal 2" "Proposal 3") entering-view) opts)))
        "a placeholder pairs with its move by the proposal number")
    (is (= ["context-module-differs"]
           (reasons (str "# B\n\n" source-view (str/replace entering-view "Moved line." "Another line.")) opts))
        "the passage the placeholder stands for is authenticated in the module it leaves")
    (is (= ["malformed-moved-placeholder" "move-without-placeholder"]
           (reasons (str "# B\n\n" (str/replace source-view "to: repo › new.md" "to: repo › old.md") entering-view)
                    (modules-opts (assoc move-modules "old.md" "## Old\n\nStays.\n\nAfter.\n"))))
        "a placeholder names a module other than its own")
    (is (= ["moved-outside-module-view"]
           (reasons "# B\n\n### Proposal 1: X · repo › old.md\n\n+ A.\n\n::: moved proposed\nto: repo › new.md\n:::\n"))
        "a placeholder stands only inside a module view")))

(deftest a-move-entering-a-view-checks-its-passage-against-the-module-it-leaves
  (let [opts (modules-opts move-modules)
        source (str "# B\n\n" entering-view)]
    (is (= [] (check source opts)) "the module it leaves is not on the page: its file holds the passage")
    (is (= ["move-source-text-absent"]
           (reasons (str/replace source "Moved line." "Not there.") opts)))
    (is (= [] (check (str/replace source "Moved line." "Moved [+and edited+] line.") opts))
        "an edit made on its way is undone for the comparison")
    (is (= ["move-source-unavailable"]
           (reasons source (modules-opts (dissoc move-modules "old.md")))))))

(deftest a-landed-move-is-the-module-it-enters
  (let [opts (modules-opts {"old.md" "## Old\n\nStays.\n\nAfter.\n"
                            "new.md" "## New\n\nExisting.\n\nMoved line, edited.\n"})
        source (str "Presentation.{ «B» Review }\n\n# B\n\n"
                    (str/replace source-view "::: moved proposed" "::: moved landed")
                    (str/replace entering-view "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved line."
                                 "::: move landed\nfrom: repo › old.md\nto: repo › new.md\n\nMoved line[+, edited+]."))]
    (is (= [] (check source opts))
        "landed, the placeholder stands for nothing and the passage, its edit made, is in the module it enters")
    (is (= ["context-module-differs"]
           (reasons (str/replace source "line[+, edited+]." "line.") opts)))))

(deftest a-placeholder-can-stand-for-the-end-of-a-current-line
  (let [opts (modules-opts {"old.md" "## Routes\n\nThe route definition leaves. Field reaches Psyche through Mind.\n\nAfter.\n"
                            "new.md" "## Destination\n"})
        source (str "# B\n\n## repo › old.md\n\n"
                    "#### Proposal 6: Routes · repo › old.md\n\n"
                    "- ## Routes\n-\n- The route definition leaves.\n"
                    "::: moved proposed\nto: repo › new.md\n:::\n-\nAfter.\n\n"
                    "## repo › new.md\n\n## Destination\n\n"
                    "#### Proposal 6: Routes · repo › new.md\n\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\nField reaches Psyche through Mind.\n:::\n")]
    (is (= [] (check source opts)) "the passage joins the removed line before the placeholder")
    (is (= ["context-module-differs"]
           (reasons (str/replace source "- The route definition leaves.\n::: moved" "- The route definition leaves.\n\n::: moved") opts))
        "a blank line before the placeholder makes the passage a whole line")))

(deftest several-moves-of-one-proposal-pair-by-their-passages
  (let [opts (modules-opts {"old.md" "First moved.\n\nKept.\n\nSecond moved.\n" "new.md" "Existing.\n"})
        placeholder "#### Proposal 1: Out · repo › old.md\n\n::: moved proposed\nto: repo › new.md\n:::\n\n"
        move (fn [text] (str "#### Proposal 1: In · repo › new.md\n\n::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                             text "\n:::\n\n"))
        source (fn [a b] (str "# B\n\n## repo › old.md\n\n" placeholder "Kept.\n\n" placeholder
                              "## repo › new.md\n\nExisting.\n\n" (move a) (move b)))]
    (is (= [] (check (source "First moved." "Second moved.") opts)))
    (is (= [] (check (source "Second moved." "First moved.") opts))
        "the moves written in another order than their placeholders still put the module back")
    (is (= ["context-module-differs"] (reasons (source "First moved." "Third moved.") opts))
        "a placeholder no move fits is refused")))

(deftest moves-of-identical-passages-pair-in-the-order-written
  (let [opts (modules-opts {"old.md" "Same.\n\nKept.\n\nSame.\n" "new.md" "Existing.\n"})
        placeholder "#### Proposal 1: Out · repo › old.md\n\n::: moved proposed\nto: repo › new.md\n:::\n\n"
        move (fn [text] (str "#### Proposal 1: In · repo › new.md\n\n::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n"
                             text "\n:::\n\n"))
        source (str "# B\n\n## repo › old.md\n\n" placeholder "Kept.\n\n" placeholder
                    "## repo › new.md\n\nExisting.\n\n" (move "Same.") (move "Same."))]
    (is (= [] (check source opts)))))

(deftest a-proposal-may-hold-several-moves
  (let [opts (modules-opts {"old.md" "First moved.\n\nSecond moved.\n\nKept.\n" "new.md" "Existing.\n"})
        placeholder "::: moved proposed\nto: repo › new.md\n:::\n\n"
        move (fn [text] (str "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n" text "\n:::\n\n"))
        leaving (fn [n] (str "## repo › old.md\n\n#### Proposal 1: Out · repo › old.md\n\n"
                             (apply str (repeat n placeholder))
                             (when (= n 1) "Second moved.\n\n") "Kept.\n\n"))
        entering (fn [& texts] (str "## repo › new.md\n\nExisting.\n\n#### Proposal 1: In · repo › new.md\n\n"
                                    (apply str (map move texts))))
        source (fn [leave enter] (str "# B\n\n" leave enter))]
    (is (= [] (check (source (leaving 2) (entering "First moved." "Second moved.")) opts))
        "two moves of one proposal, each with its placeholder")
    (is (= [] (check (source (leaving 2) (entering "Second moved." "First moved.")) opts))
        "the order the moves are written in is free")
    (is (= ["context-module-differs" "moved-without-move"]
           (sort (reasons (source (leaving 2) (entering "First moved.")) opts)))
        "a placeholder with no move left to pair with is refused")
    (is (= ["move-without-placeholder"]
           (reasons (source (leaving 1) (entering "First moved." "Second moved.")) opts))
        "a move with no placeholder left to pair with is refused")))

;; An inline mark: a sentence left a line, which keeps its other words.
(def ^:private inline-modules
  {"old.md" "## Old\n\nFirst. Moved sentence. Last.\n\nAfter.\n"
   "new.md" "## New\n\nExisting.\n"})

(defn- inline-source
  "The view the sentence leaves, its line `line`, and the view it enters."
  [line & [move-passage]]
  (str "# B\n\n## repo › old.md\n\n## Old\n\n"
       "#### Proposal 2: Move · repo › old.md\n\n::: comment\nIt belongs with the new rule.\n:::\n\n"
       line "\n\nAfter.\n\n"
       "## repo › new.md\n\n## New\n\nExisting.\n\n"
       "#### Proposal 2: Move · repo › new.md\n\n"
       "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n" (or move-passage "Moved sentence.") "\n:::\n"))

(def ^:private inline-line "- First. [[moved to: repo › new.md]] Last.\n+ First. Last.")

(deftest an-inline-mark-stands-for-the-sentence-where-it-left
  (let [opts (modules-opts inline-modules)]
    (is (= [] (check (inline-source inline-line) opts))
        "the passage is put back at the mark, joined by the spaces around it")
    (is (= ["context-module-differs"]
           (reasons (inline-source inline-line "Another sentence.") opts))
        "a passage other than the module's is refused")
    (is (= ["context-module-differs" "moved-without-move"]
           (sort (reasons (str/replace (inline-source inline-line) #"(?s)\n#### Proposal 2: Move · repo › new.md.*" "\n") opts)))
        "a mark without its move stands for nothing")
    (is (= []
           (check (str/replace (inline-source inline-line) "Proposal 2: Move · repo › old.md" "Proposal 3: Move · repo › old.md") opts))
        "a mark pairs with its move by module pair, whatever block its line stands in")
    (is (= ["move-without-placeholder"]
           (reasons (inline-source "- First. Moved sentence. Last.\n+ First. Last.") opts))
        "with both modules on the page, a move has its placeholder")
    (is (= ["malformed-moved-placeholder" "move-without-placeholder"]
           (reasons (inline-source "- First. [[moved to: repo › old.md]] Last.\n+ First. Last.")
                    (modules-opts (assoc inline-modules "old.md" "## Old\n\nFirst. Last.\n\nAfter.\n"))))
        "a mark names a module other than its own")
    (is (some #{"malformed-moved-placeholder"}
              (reasons (inline-source "- First. [[moved to: repo › new.md Last.\n+ First. Last.") opts))
        "a mark that does not close is refused")))

(deftest inline-marks-of-different-moves-stand-in-one-block
  (let [modules {"old.md" "## Old\n\nFirst. Alpha sentence. Middle. Beta sentence. Then. Gamma sentence. Last.\n\nAfter.\n"
                 "a.md" "## A\n\nExisting.\n"
                 "b.md" "## B\n\nExisting.\n"
                 "c.md" "## C\n\nExisting.\n"}
        opts (modules-opts modules)
        line (str "- First. [[moved to: repo › a.md]] Middle. [[moved to: repo › b.md]] Then. [[moved to: repo › c.md]] Last.\n"
                  "+ First. Middle. Then. Last.")
        view (fn [file number passage]
               (str "## repo › " file "\n\n## " (str/upper-case (subs file 0 1)) "\n\nExisting.\n\n"
                    "#### Proposal " number ": Move · repo › " file "\n\n"
                    "::: move proposed\nfrom: repo › old.md\nto: repo › " file "\n\n" passage "\n:::\n\n"))
        source (fn [line a b c]
                 (str "# B\n\n## repo › old.md\n\n## Old\n\n"
                      "#### Proposal 5: The line is taken apart · repo › old.md\n\n"
                      line "\n\nAfter.\n\n"
                      (view "a.md" 2 a) (view "b.md" 3 b) (view "c.md" 4 c)))]
    (is (= [] (check (source line "Alpha sentence." "Beta sentence." "Gamma sentence.") opts))
        "each mark pairs with the move of its own module, whatever the proposal numbers")
    (is (= ["context-module-differs"]
           (reasons (source line "Alpha sentence." "Gamma sentence." "Beta sentence.") opts))
        "the marks read the passages of their own moves: b and c swapped no longer rebuild the line")))

(deftest inline-marks-of-one-pair-pair-in-the-order-written
  (let [opts (modules-opts {"old.md" "## Old\n\nFirst. One. Middle. Two. Last.\n\nAfter.\n"
                            "new.md" "## New\n\nExisting.\n"})
        source (fn [first-passage second-passage]
                 (str "# B\n\n## repo › old.md\n\n## Old\n\n"
                      "#### Proposal 7: Taken apart · repo › old.md\n\n"
                      "- First. [[moved to: repo › new.md]] Middle. [[moved to: repo › new.md]] Last.\n"
                      "+ First. Middle. Last.\n\nAfter.\n\n"
                      "## repo › new.md\n\n## New\n\nExisting.\n\n"
                      "#### Proposal 3: First move · repo › new.md\n\n"
                      "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n" first-passage "\n:::\n\n"
                      "#### Proposal 4: Second move · repo › new.md\n\n"
                      "::: move proposed\nfrom: repo › old.md\nto: repo › new.md\n\n" second-passage "\n:::\n"))]
    (is (= [] (check (source "One." "Two.") opts)) "the first mark takes the first move written, the second the second")
    (is (= ["context-module-differs"] (reasons (source "Two." "One.") opts)) "the order is the order written")))

(deftest inline-marks-take-their-spaces-from-the-line
  (let [expand (fn [line passages] (let [{:keys [marks]} (book-check/inline-moved-marks line)]
                                     (book-check/expand-inline-marks line marks passages)))]
    (is (= ["First. Moved. Last."] (expand "First. [[moved to: r › p]] Last." [["Moved."]])))
    (is (= ["Moved. Last."] (expand "[[moved to: r › p]] Last." [["Moved."]])))
    (is (= ["First. Moved."] (expand "First. [[moved to: r › p]]" [["Moved."]])))
    (is (= ["First. Last."] (expand "First. [[moved to: r › p]] Last." [nil])) "left out, one space is kept")
    (is (= ["Last."] (expand "[[moved to: r › p]] Last." [nil])))
    (is (= ["First."] (expand "First. [[moved to: r › p]]" [nil])))
    (is (= ["A one. B two. C three."]
           (expand "A [[moved to: r › p]]. [[moved to: r › q]] C three." [["one"] ["B two."]]))
        "several marks take their passages in order")
    (is (= ["First. Line one." "Line two. Last."]
           (expand "First. [[moved to: r › p]] Last." [["Line one." "Line two."]]))
        "a passage of lines joins the text before its first line and after its last")
    (is (= ["Quote `[[moved to: r › p]]` as it is."] (expand "Quote `[[moved to: r › p]]` as it is." []))
        "a code span holds no mark")))

(deftest a-landed-inline-mark-stands-for-nothing
  (let [opts (modules-opts {"old.md" "## Old\n\nFirst. Last.\n\nAfter.\n"
                            "new.md" "## New\n\nExisting.\n\nMoved sentence.\n"})
        source (str "Presentation.{ «B» Review }\n\n"
                    (str/replace (inline-source "- First. Moved sentence. Last.\n+ First. [[moved to: repo › new.md]] Last.")
                                 "::: move proposed" "::: move landed"))]
    (is (= [] (check source opts)) "landed, the mark is taken out and the module holds the line without the sentence")
    (is (= ["context-module-differs"]
           (reasons (str/replace source "First. [[moved to: repo › new.md]] Last." "Other. [[moved to: repo › new.md]] Last.") opts)))))

;; A new module, as one view: every line added, its description required.
(def ^:private new-module-view
  (str "## repo › intent/sonnet.md, a new file\n\n"
       "::: description\n+ A Sonnet flow takes a piece of work.\n:::\n\n"
       "+ ## Sonnet\n+\n+ Sonnet does large plain work and designs nothing.\n\n"
       "```ethos\n+ Library\n+ [ sonnet:[ Work ] ]\n```\n"))

(deftest new-module-dependencies-are-explicit-registry-names-at-the-head
  (let [container "::: dependencies\n+ [vision:aspects:0, intent:design:0]\n:::\n\n"
        source (str "# B\n\n" (str/replace new-module-view "+ ## Sonnet" (str container "+ ## Sonnet")))
        known #{"vision:aspects:0" "intent:design:0"}
        opts {:read-module throwing :dependency-names (constantly known)}]
    (is (= [] (check source opts)))
    (let [reads (atom 0)
          two-modules (str source "\n" (str/replace (str/replace source "# B\n\n" "") "intent/sonnet.md" "intent/other.md"))]
      (is (= [] (check two-modules (assoc opts :dependency-names #(do (swap! reads inc) known)))))
      (is (= 1 @reads) "one registry snapshot serves every container in a check"))
    (is (= [] (check (str/replace source "+ [vision:aspects:0, intent:design:0]" "+ []") opts)))
    (is (= ["unknown-dependency:vision:missing:0"]
           (reasons (str/replace source "vision:aspects:0" "vision:missing:0") opts)))
    (is (= ["dependency-registry-unavailable"]
           (reasons source (assoc opts :dependency-names throwing))))
    (doseq [[value reason] [["[vision:aspects]" "invalid-dependency-id"]
                            ["[vision:aspects:00]" "invalid-dependency-id"]
                            ["[vision:aspects:0, vision:aspects:0]" "duplicate-dependency"]
                            ["vision:aspects:0" "malformed-dependencies-list"]
                            ["[vision:aspects:0]\n+ [intent:design:0]" "malformed-dependencies-list"]]]
      (is (= [reason] (reasons (str/replace source "[vision:aspects:0, intent:design:0]" value) opts))))
    (is (= ["malformed-dependencies-list"]
           (reasons (str/replace source "+ [vision:aspects:0, intent:design:0]" "[vision:aspects:0]") opts)))
    (is (some #{"dependencies-not-at-head"}
              (reasons (str/replace source (str container "+ ## Sonnet") (str "+ ## Sonnet\n\n" container)) opts)))
    (is (some #{"dependencies-not-at-head"}
              (reasons (str/replace source container (str container container)) opts)))
    (is (some #{"unclosed-dependencies-container"}
              (reasons (str/replace source container "::: dependencies\n+ []\n") opts)))
    (is (= [] (check (str "### Proposal 1: New · repo › new.md, a new file\n\n"
                         "::: description\n+ New module.\n:::\n\n" container "+ Body.\n") opts)))
    (is (some #{"dependencies-outside-new-module"}
              (reasons (str/replace source ", a new file" "") opts)))))

(deftest dependency-membership-uses-the-authored-origin-main-registries
  (let [calls (atom [])
        revision (apply str (repeat 40 "a"))]
    (with-redefs [babashka.process/process
                  (fn [command options]
                    (swap! calls conj [command options])
                    (delay {:exit 0 :out
                            (if (= "ls-remote" (nth command 3))
                              (str revision "\trefs/heads/main\n")
                              (str "[ { { Vision aspects Single.0 } «vision/aspects/0.md» }"
                                   " { { Intent design Span.{ 0 2 } } «intent/design/0-2.md» } ]"))
                            :err ""}))]
      (is (= #{"vision:aspects:0" "intent:design:0-2"} (book-check/registry-dependency-names)))
      (is (= (for [repo ["psyche-belief" "mind-belief" "field-belief"]
                   args [["ls-remote" "origin" "refs/heads/main"] ["show" (str revision ":modules.datom")]]]
               (into ["git" "-C" (str "/git/github.com/LiGoldragon/" repo)] args))
             (map first @calls))))
    (doseq [result [{:exit 1 :out "" :err "cannot connect"}
                    {:exit 0 :out "not-a-revision"}]]
      (with-redefs [babashka.process/process (fn [& _] (delay result))]
        (is (thrown? Exception (book-check/registry-dependency-names)))))
    (doseq [text ["Unexpected.[ ]" "[ garbage ]"]]
      (is (thrown? Exception (book-check/registry-names text))))
    (is (= #{} (book-check/registry-names "[]")))))

(deftest a-new-module-is-one-view-every-line-added
  (let [opts (modules-opts {})]
    (is (= [] (check (str "# B\n\n" new-module-view) opts)) "one view is the whole proposal; no file is read")
    (is (= ["new-module-line-not-added"]
           (reasons (str "# B\n\n" new-module-view "\nAn unmarked line.\n") opts)))
    (is (= ["new-module-line-not-added"]
           (reasons (str "# B\n\n" (str/replace new-module-view "+ Library" "  Library")) opts))
        "a fence in it holds added lines alone")
    (is (= ["new-module-line-not-added"]
           (reasons (str "# B\n\n" (str/replace new-module-view "+ A Sonnet flow" "A Sonnet flow")) opts))
        "its description is added too")
    (is (= ["new-module-without-description"]
           (reasons (str "# B\n\n" (str/replace new-module-view #"(?s)::: description.*?:::\n\n" "")) opts)))
    (is (= [] (check (str "# B\n\n" (str/replace new-module-view "intent/sonnet.md" "a.ethos")
                          ) opts))
        "a new code file needs no description"))
  (testing "a move may land in it"
    (let [opts (modules-opts {"old.md" "Stays.\n\nSonnet does large plain work.\n"})
          source (str "# B\n\n## repo › old.md\n\nStays.\n\n"
                      "#### Proposal 2: Move · repo › old.md\n\n::: moved proposed\nto: repo › intent/sonnet.md\n:::\n\n"
                      new-module-view "\n"
                      "#### Proposal 2: Move · repo › intent/sonnet.md\n\n"
                      "::: move proposed\nfrom: repo › old.md\nto: repo › intent/sonnet.md\n\nSonnet does large plain work.\n:::\n")]
      (is (= [] (check source opts)))
      (is (= ["move-without-placeholder"]
             (reasons (str/replace source "#### Proposal 2: Move · repo › old.md\n\n::: moved proposed\nto: repo › intent/sonnet.md\n:::\n\n" "")
                      (modules-opts {"old.md" "Stays.\n"})))))))

;; A module view of a span module, a whole module with its own headings and code, and a proposal in place.
(deftest a-span-module-view-with-a-proposal-in-place
  (doseq [path ["vision/flow-nexus/0-1.md" "vision/protos/0.md" "vision/flow-nexus/all.md"]]
    (let [module (str "---\ndescription: What the versions hold in common.\ndependencies: []\n---\n\n"
                      "A rule.\n\n## A section\n\nIts text.\n\n```ethos\nLibrary\n[]\n```\n")
          opts {:read-module (fn [_ p] (same! path p) module)}
          source (str "Presentation.{ «Span» }\n\n# Span\n\n## psyche-belief › " path "\n\n"
                      "::: description\nWhat the versions hold in common.\n:::\n\n"
                      "A rule.\n\n## A section\n\n"
                      "#### Proposal 1: More · psyche-belief › " path "\n\n+ An added line.\n\n"
                      "Its text.\n\n```ethos\nLibrary\n[]\n```\n")]
      (is (= [] (check source opts)) path))))

;; A module deleted on main is read from the parent of its deleting commit; a path
;; that never existed is still refused.
(deftest a-deleted-module-is-read-from-before-its-deletion
  (let [dir (str (fs/create-temp-dir))
        git (fn [& args]
              (let [r (apply sh "git" "-C" dir args)]
                (when-not (zero? (:exit r)) (throw (ex-info "git failed" r)))
                (:out r)))
        read-at (partial (resolve 'book-check/module-text-at) git)]
    (git "init" "-q")
    (git "config" "user.email" "t@example.com")
    (git "config" "user.name" "t")
    (spit (str dir "/kept.md") "Kept.\n")
    (spit (str dir "/gone.md") "Gone, once.\n")
    (git "add" ".")
    (git "commit" "-q" "-m" "add")
    (git "rm" "-q" "gone.md")
    (git "commit" "-q" "-m" "delete")
    (let [head (str/trim (git "rev-parse" "HEAD"))]
      (is (= "Kept.\n" (read-at head "kept.md")))
      (is (= "Gone, once.\n" (read-at head "gone.md")))
      (is (thrown? Exception (read-at head "never.md"))))))

(deftest data-figure-requires-a-sibling-svg-document
  (fs/with-temp-dir [dir {}]
    (let [source-path (fs/path dir "book.md")
          opts {:source-path source-path}
          book #(str "Presentation.{ «Figures» Account }\n\n# Figures\n\n" % "\n")
          svg "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect fill=\"blue\"/></svg>"]
      (spit (str (fs/path dir "chart.svg")) svg)
      (spit (str (fs/path dir "chart.png")) svg)
      (spit (str (fs/path dir "imposter.svg")) "<html/>")
      (spit (str (fs/path dir "broken.svg")) (str svg "<extra/>"))
      (fs/create-dir (fs/path dir "folder.svg"))
      (fs/create-dir (fs/path dir "nested"))
      (spit (str (fs/path dir "nested" "chart.svg")) svg)
      (fs/create-sym-link (fs/path dir "link.svg") (fs/path dir "nested" "chart.svg"))
      (is (empty? (check (book "Before.\n![](chart.svg)\nAfter.") opts)))
      (is (empty? (check (book "```markdown\n![](missing.svg)\n```") opts)))
      (doseq [[name reason] [["missing.svg" "data-figure-file-unavailable"]
                             ["folder.svg" "data-figure-file-unavailable"]
                             ["link.svg" "data-figure-file-unavailable"]
                             ["chart.png" "data-figure-sibling-svg-required"]
                             ["../chart.svg" "data-figure-sibling-svg-required"]
                             ["nested/chart.svg" "data-figure-sibling-svg-required"]
                             ["https://example.org/chart.svg" "data-figure-sibling-svg-required"]
                             ["imposter.svg" "data-figure-invalid-svg"]
                             ["broken.svg" "data-figure-invalid-svg"]]]
        (is (= [{:line 5 :reason reason}]
               (check (book (str "![](" name ")")) opts))
            name)))))

(deftest a-comment-is-never-required
  (let [no-comment "- Old.\n+ New.\n"]
    (is (= [] (check (str "# T\n\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n" no-comment))) "a heading proposal")
    (is (= [] (check (str "# T\n\n## Proposal 1: Replace · psyche-belief › vision/book.md\n\n" no-comment))) "a section proposal")
    (is (= [] (check (str "# T\n\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n" no-comment
                          "\n### Proposal 2: Again · psyche-belief › vision/book.md\n\n::: comment\nWhy.\n:::\n\n" no-comment)))
        "some proposals with a comment and some without")
    (is (= [] (check (str "Presentation.{ «T» Review }\n\n# T\n\n### Proposal 1: Replace · psyche-belief › vision/book.md\n\n" no-comment)))
        "a review")))

(deftest the-subtitle-is-the-creator-alone
  (let [book (fn [subtitle] (str "# T\n\n" subtitle "\n\n" after-title*))
        refused [{:line 3 :reason "subtitle-not-creator"}]]
    (doseq [model book-check/subtitle-models]
      (is (= [] (check (book (str "Created by " model ".")))) model))
    (is (= refused (check (book "Created by Fable"))) "a full stop ends it")
    (is (= refused (check (book "Created by a test."))) "not a model")
    (is (= refused (check (book "Created by Opus, helped by Sonnet (the checking)."))) "no helpers")
    (is (= refused (check (book "Created by Fable. Reviewed."))) "nothing after it")
    (is (= refused (check (book "Created by Fable\nnow."))) "one line")))

(deftest a-refusal-tells-the-configured-faculty
  (is (= "{ Operation Book }" (book-check/notice-faculty " { Operation Book }\n")))
  (is (nil? (book-check/notice-faculty "Off\n")))
  (is (thrown? Exception (book-check/notice-faculty "Operation")))
  (is (thrown? Exception (book-check/notice-faculty "{ Psyche core Astra }")) "the three-field address is gone")
  (is (= "Send.{ { Operation Book } Notice.«book-check refused /a.md: one two» }"
         (book-check/notice-send "{ Operation Book }" (book-check/notice-text "book-check" "/a.md" "one\ntwo"))))
  (is (= "book-check refused /a.md: one two" (book-check/notice-text "book-check" "/a.md" "one\ntwo")))
  (let [directory (str (fs/create-temp-dir {:prefix "refusal-notice"}))
        bin (str (fs/path directory "bin"))
        sent (str (fs/path directory "sent"))
        source (str (fs/path directory "bad.md"))
        run-with (fn [configuration arguments]
                   (spit (str (fs/path directory "configuration.datom")) configuration)
                   (fs/delete-if-exists sent)
                   (let [{:keys [exit err]} (apply babashka.process/shell
                                                   {:continue true :out :string :err :string
                                                    :extra-env {"BOOK_NOTICE_CONFIGURATION" (str (fs/path directory "configuration.datom"))
                                                                "PATH" (str bin ":" (System/getenv "PATH"))}}
                                                   "bb" (str (fs/path root "book-check.clj")) arguments)]
                     {:exit exit :err err :sent (when (fs/exists? sent) (slurp sent))}))
        run (fn [configuration] (run-with configuration [source]))]
    (fs/create-dirs bin)
    (spit (str (fs/path bin "flow")) (str "#!/bin/sh\nprintf '%s' \"$1\" > " sent "\n"))
    (fs/set-posix-file-permissions (fs/path bin "flow") "rwxr-xr-x")
    (spit source "no presentation here\n")
    (let [result (run "{ Operation Book }\n")]
      (is (= 1 (:exit result)) "the refusal still exits non-zero")
      (is (str/starts-with? (:sent result) "Send.{ { Operation Book } Notice.«book-check refused ")))
    (let [result (run "{ Psyche core Astra }\n")]
      (is (= 1 (:exit result)))
      (is (nil? (:sent result)) "a three-field address sends nothing")
      (is (str/includes? (:err result) "neither Off nor a faculty")))
    (let [missing (str (fs/path directory "missing.md"))
          result (run-with "{ Operation Book }\n" [missing])]
      (is (= 2 (:exit result)))
      (is (= (str "Send.{ { Operation Book } Notice.«book-check refused " missing
                  ": {\"errors\":[{\"reason\":\"source-unreadable\"}]}» }")
             (:sent result))
          "an unreadable source is a refusal, and sends its notice"))
    (let [result (run-with "{ Operation Book }\n" ["relative.md"])]
      (is (= 2 (:exit result)))
      (is (= (str "Send.{ { Operation Book } Notice.«book-check refused relative.md: "
                  "{\"errors\":[{\"reason\":\"one-absolute-source-path-required\"}]}» }")
             (:sent result))))
    (let [result (run-with "{ Operation Book }\n" [])]
      (is (= 2 (:exit result)))
      (is (= (str "Send.{ { Operation Book } Notice.«book-check refused: "
                  "{\"errors\":[{\"reason\":\"one-absolute-source-path-required\"}]}» }")
             (:sent result))
          "a refusal with no source names none"))
    (let [result (run "Off\n")]
      (is (= 1 (:exit result)))
      (is (nil? (:sent result)) "Off sends nothing"))
    (fs/delete-if-exists (str (fs/path directory "configuration.datom")))
    (let [{:keys [exit err sent]} (let [{:keys [exit err]} (babashka.process/shell
                                                            {:continue true :out :string :err :string
                                                             :extra-env {"BOOK_NOTICE_CONFIGURATION" (str (fs/path directory "none"))
                                                                         "PATH" (str bin ":" (System/getenv "PATH"))}}
                                                            "bb" (str (fs/path root "book-check.clj")) source)]
                                    {:exit exit :err err :sent (fs/exists? sent)})]
      (is (= 1 exit))
      (is (str/includes? err "refusal notice not sent"))
      (is (false? sent)))))

(deftest a-figures-own-title-is-no-page-heading
  (let [page (fn [& lines] (str "<article class=\"module diff\">\n" (str/join "\n" lines) "\n</article>\n"))
        reasons #(map :reason (book-check/check-built-page %))]
    (is (empty? (reasons (page "<svg viewBox=\"0 0 1 1\"><title>A figure</title></svg>"))) "one line")
    (is (empty? (reasons (page "<svg viewBox=\"0 0 1 1\">" "<title>A figure</title>" "</svg>"))) "several lines")
    (is (= ["book-heading-inside-module-view"] (reasons (page "<svg></svg>" "<title>The page</title>"))) "a page title still refused")
    (is (= ["book-heading-inside-module-view"] (reasons (page "<svg><title>x</title></svg><title>The page</title>"))))))

(let [{:keys [fail error]} (run-tests 'book-check-test)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
