(ns book-validator-test
 (:require [clojure.test :refer [deftest is run-tests]] [babashka.fs :as fs]))
(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str root "/book-build.clj"))
(deftest configured-publication-validator-accepts-current-root-forms
 (is (= book-build/configured-ethos-zero book-build/*ethos-zero* book-build/*ethos-zero-real*))
 (doseq [text ["Library [] [ Name.String ] [] []"
               "Signal [] [ First.Integer Second.String ] [ FirstDone.Integer SecondDone.String ] []"
               "Signal [] [ Ask ] [ Records.⟦Record⟧ ] [ Record.{ String } ]"
               "Operation [] [ Act.String ] [ Acted.Integer ] []"
               "Memory [] [ Record.{ String Integer } ] [] [] []"
               "Matrix [] [ Watch.String ]"
               "Process [] [] []"
               "Emission [] [ Command.String ] [ Outcome.[ Done Refused.Integer ] ] []"]]
  (is (nil? (book-build/ethos-zero-check book-build/configured-ethos-zero text)) text))
 (is (some? (book-build/ethos-zero-check book-build/configured-ethos-zero "Emission [] [ First.String Second.String ] [ Outcome.[ Done Refused ] ] []"))
     "recognizing a root does not bypass its outcome-pairing rules"))
(deftest new-roots-are-detected-and-sent-to-ethos-zero-without-a-wrapper
 (doseq [text ["Matrix [] []" "Process [] [] []" "Organism [] [] [] []"]]
  (is (= text (book-build/ethos-gate-text text)))
  (is (= "ethos" (book-build/guess-code-language [text])))))
(def emission "Emission\n[]\n[ Command.String ]\n[ Outcome.[ Done Refused.Integer ] ]\n[]")
(def invalid-emission "Emission\n[]\n[ First.String Second.String ]\n[ Outcome.[ Done Refused ] ]\n[]")
(defn forms [body]
 (let [fence (str "```ethos\n" body "\n```\n")
       signed #(clojure.string/join "\n" (map (fn [l] (str %1 " " l)) (clojure.string/split-lines %2)))]
  [fence (signed "+" fence)
   (signed "+" (clojure.string/replace fence "```ethos" "```"))
   (str "```ethos\n" (signed "+" body) "\n```\n")
   (str "```diff\n" (signed "+" fence) "\n```\n")
   (str "::: move proposed\nfrom: repo › a.md\nto: repo › b.md\n\n" fence ":::\n")]))
(deftest every-rendering-path-checks-ethos-without-refusal
 (let [findings (atom [])]
  (binding [book-build/*record-ethos-finding* #(swap! findings conj %) book-build/*highlight* false]
   (doseq [form (forms emission)]
    (is (clojure.string/includes? (book-build/render-edit (str "### Proposal 1: Added · repo › a.md\n\n" form) "") "language-ethos")))
   (is (empty? @findings))
   (doseq [form (forms invalid-emission)]
    (is (clojure.string/includes? (book-build/render-edit (str "### Proposal 1: Added · repo › a.md\n\n" form) "") "language-ethos")))
   (is (= (count (forms invalid-emission)) (count @findings)))
   (is (every? #(re-find #"ethos rejected:.*Unpaired" %) @findings)))))
(deftest mixed-signed-code-checks-only-the-new-standing-text
 (let [calls (atom [])]
  (binding [book-build/*record-ethos-finding* (constantly nil) book-build/*highlight* false
            book-build/*ethos-check* (fn [text] (swap! calls conj text) nil)]
   (book-build/signed-code-html "ethos" ["  Library" "  []" "- [ Old.String ]" "+ [ New.String ]" "  []" "  []"]))
  (is (= ["Library\n[]\n[ New.String ]\n[]\n[]"] @calls))))
(deftest signed-nested-ethos-fragments-render-without-a-manufactured-file
 (binding [book-build/*record-ethos-finding* (constantly nil) book-build/*highlight* true
           book-build/*ethos-check* (fn [_] (is false "fragment sent to file checker") nil)]
  (doseq [body ["  [\n- Old.Integer\n+ New.Integer\n  ]"
                "- Old.Integer\n+ New.Integer\n  ]"
                "+ CommonProtocol:flow:ModuleName"]]
   (let [html (book-build/render-edit (str "### Proposal 1: Fragment · repo › a.md\n\n```ethos\n" body "\n```\n") "")]
    (is (clojure.string/includes? html "language-ethos"))
    (is (clojure.string/includes? html "ts-type"))))))
(deftest signed-fragment-roots-retain-validation
 (binding [book-build/*highlight* false]
  (doseq [root ["Types" "Traits" "SelfContainedLibrary"]]
   (let [findings (atom [])]
    (binding [book-build/*record-ethos-finding* #(swap! findings conj %)
              book-build/*ethos-check* (constantly "Rejected.invalid")]
     (is (clojure.string/includes? (book-build/signed-code-html "ethos" [(str "+ " root) "+ []"]) root)))
    (is (= ["ethos rejected: Rejected.invalid"] @findings) root)))))
(deftest an-ethos-sketch-fence-is-highlighted-as-ethos-and-never-checked
 (binding [book-build/*record-ethos-finding* (constantly nil) book-build/*highlight* true
           book-build/*ethos-check* (fn [_] (is false "sketch sent to ethos-zero") nil)]
  (let [html (book-build/render-edit (str "### Proposal 1: Sketch · repo › a.md\n\n```ethos sketch\n" invalid-emission "\n```\n") "")]
   (is (clojure.string/includes? html "language-ethos"))
   (is (not (clojure.string/includes? html "language-ethos sketch")))
   (is (clojure.string/includes? html "ts-type"))
   (is (clojure.string/includes? html "Outcome") "the sketch text is shown, not refused"))
  (binding [book-build/*ethos-check* (fn [_] nil)]
   (let [full (book-build/code-html "ethos" ["Traits [ A.[ b ] ]"])
         sketch (book-build/code-html "ethos sketch" ["Traits [ A.[ b ] ]"])
         marked (book-build/signed-code-html "ethos sketch" ["- A" "+ B"])]
     (is (clojure.string/includes? sketch "data-fence-language=\"ethos sketch\""))
     (is (clojure.string/includes? marked "data-fence-language=\"ethos sketch\""))
     (is (= full (clojure.string/replace sketch " data-fence-language=\"ethos sketch\"" "")))))))
(let [{:keys [fail error]} (run-tests 'book-validator-test)] (System/exit (if (zero? (+ fail error)) 0 1)))
