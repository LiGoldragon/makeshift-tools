(ns book-validator-test
 (:require [clojure.test :refer [deftest is run-tests]]
           [clojure.string :as str] [babashka.fs :as fs]))
(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str root "/book-build.clj"))
(deftest configured-publication-validator-accepts-its-root-forms
 (is (= book-build/configured-ethos-zero book-build/*ethos-zero* book-build/*ethos-zero-real*))
 (doseq [text ["Library [] [ Name.String ] [] []"
               "Signal [] [ First.Integer Second.String ] [ FirstDone.Integer SecondDone.String ] []"
               "Operation [] [ Act.String ] [ Acted.Integer ] []"
               "Memory [] [ Record.{ String Integer } ] [] [] []"
               "Emission [] [ Command.String ] [ Outcome.[ Done Refused.Integer ] ] []"
               "Process [] [] []"]]
  (is (nil? (book-build/ethos-zero-check book-build/configured-ethos-zero
                                        (book-build/ethos-gate-text text))) text))
 (is (some? (book-build/ethos-zero-check book-build/configured-ethos-zero "Emission [] [ First.String Second.String ] [ Outcome.[ Done Refused ] ] []"))
     "recognizing a root does not bypass its outcome-pairing rules"))
(def emission "Emission\n[]\n[ Command.String ]\n[ Outcome.[ Done Refused.Integer ] ]\n[]")
(def invalid-emission "Emission\n[]\n[ First.String Second.String ]\n[ Outcome.[ Done Refused ] ]\n[]")

(defn- vector-fence [type]
  (str "# A vector type\n\n```ethos\nLibrary\n[]\n[ Entry.String Rows." type " ]\n[]\n[]\n```\n"))

(deftest named-and-white-vector-types-pass-the-rendered-ethos-check
 (binding [book-build/*enforce-ethos* true]
  (doseq [type ["Vector<Entry>" "⟦ Entry ⟧"]]
   (let [html (book-build/build (vector-fence type) "")]
    (is (str/includes? html "language-ethos"))
    (is (str/includes? html "ts-type"))
    (is (str/includes? html "Entry"))))
  (doseq [[type arity] [["⟦ ⟧" 0] ["⟦ Entry Entry ⟧" 2]]]
   (is (thrown-with-msg? clojure.lang.ExceptionInfo
                         (re-pattern (str "ethos rejected:.*Arity\\.\\{ 1 " arity " \\}"))
                         (book-build/build (vector-fence type) "")))))
 (is (= "Library [] [ Row.⟦\n  Option<Integer>\n⟧ ] [ Listing.[ list![ Row ] ] ] []"
        (book-build/ethos-gate-text "Row.⟦\n  Option<Integer>\n⟧\nListing.[ list![ Row ] ]"))))

(deftest validator-checks-a-quoted-path-and-refuses-a-bogus-success
 (fs/with-temp-dir [directory {}]
  (let [special (fs/path directory "space [box] { 1 2 } «paired» right» back\\slash")
        fake (fs/path directory "fake-check")]
   (fs/create-dir special)
   (with-redefs [fs/create-temp-dir (constantly special)]
    (is (nil? (book-build/ethos-zero-check book-build/configured-ethos-zero
                                          "Library [] [ Rows.⟦ Integer ⟧ ] [] []"))))
   (fs/create-dir special)
   (with-redefs [fs/create-temp-dir (constantly special)]
    (let [reason (book-build/ethos-zero-check book-build/configured-ethos-zero
                                             "Library [] [ Rows.⟦ ⟧ ] [] []")]
     (is (str/starts-with? reason "Rejected."))
     (is (str/includes? reason "Arity.{ 1 0 }"))
     (is (not (str/includes? reason "space [box]")))))
   (spit (str fake) "#!/bin/sh\nprintf 'Checked.[ /not/the/requested/file ]\\n'\n")
   (fs/set-posix-file-permissions fake "rwxr-xr-x")
   (binding [book-build/*enforce-ethos* true book-build/*ethos-zero* (str fake)
             book-build/*ethos-zero-real* (str fake)]
    (try
     (book-build/build (vector-fence "⟦ Entry ⟧") "")
     (is false "an unrelated Checked response is not validation")
     (catch clojure.lang.ExceptionInfo e
      (is (= :validator-unavailable (:kind (ex-data e))))))))))
(defn forms [body]
 (let [fence (str "```ethos\n" body "\n```\n")
       signed #(clojure.string/join "\n" (map (fn [l] (str %1 " " l)) (clojure.string/split-lines %2)))]
  [fence (signed "+" fence)
   (signed "+" (clojure.string/replace fence "```ethos" "```"))
   (str "```ethos\n" (signed "+" body) "\n```\n")
   (str "```diff\n" (signed "+" fence) "\n```\n")
   (str "::: move proposed\nfrom: repo › a.md\nto: repo › b.md\n\n" fence ":::\n")]))
(deftest every-rendering-path-checks-ethos
 (binding [book-build/*enforce-ethos* true book-build/*highlight* false]
  (doseq [form (forms emission)]
   (is (clojure.string/includes? (book-build/build (str "### Proposal 1: Added · repo › a.md\n\n" form) "") "language-ethos")))
  (doseq [form (forms invalid-emission)]
   (is (thrown-with-msg? clojure.lang.ExceptionInfo #"ethos rejected:.*Unpaired" (book-build/build (str "### Proposal 1: Added · repo › a.md\n\n" form) ""))))))
(deftest mixed-signed-code-checks-only-the-new-standing-text
 (let [calls (atom [])]
  (binding [book-build/*enforce-ethos* true book-build/*highlight* false
            book-build/*ethos-check* (fn [text] (swap! calls conj text) nil)]
   (book-build/signed-code-html "ethos" ["  Library" "  []" "- [ Old.String ]" "+ [ New.String ]" "  []" "  []"]))
  (is (= ["Library\n[]\n[ New.String ]\n[]\n[]"] @calls))))
(deftest signed-nested-ethos-fragments-render-without-a-manufactured-file
 (binding [book-build/*enforce-ethos* true book-build/*highlight* true
           book-build/*ethos-check* (fn [_] (throw (Exception. "fragment sent to file checker")))]
  (doseq [body ["  [\n- Old.Integer\n+ New.Integer\n  ]"
                "- Old.Integer\n+ New.Integer\n  ]"
                "+ CommonProtocol:flow:ModuleName"]]
   (let [html (book-build/build (str "### Proposal 1: Fragment · repo › a.md\n\n```ethos\n" body "\n```\n") "")]
    (is (clojure.string/includes? html "language-ethos"))
    (is (clojure.string/includes? html "ts-type"))))))
(deftest signed-fragment-roots-retain-validation
 (binding [book-build/*enforce-ethos* true book-build/*highlight* false]
  (doseq [root ["Types" "Traits" "SelfContainedLibrary"]]
   (let [calls (atom [])]
    (binding [book-build/*ethos-check* (fn [text] (swap! calls conj text) "Rejected.invalid")]
     (is (thrown-with-msg? clojure.lang.ExceptionInfo #"ethos rejected"
           (book-build/signed-code-html "ethos" [(str "+ " root) "+ []"]))))
    (is (= 1 (count @calls)) root)))))
(deftest an-ethos-sketch-fence-is-highlighted-as-ethos-and-never-checked
 (binding [book-build/*enforce-ethos* true book-build/*highlight* true
           book-build/*ethos-check* (fn [_] (throw (Exception. "sketch sent to ethos-zero")))]
  (let [html (book-build/build (str "### Proposal 1: Sketch · repo › a.md\n\n```ethos sketch\n" invalid-emission "\n```\n") "")]
   (is (clojure.string/includes? html "language-ethos"))
   (is (not (clojure.string/includes? html "language-ethos sketch")))
   (is (clojure.string/includes? html "ts-type"))
   (is (clojure.string/includes? html "Outcome") "the sketch text is shown, not refused"))
  (binding [book-build/*ethos-check* (fn [_] nil)]
   (is (= (book-build/code-html "ethos" ["Traits [ A.[ b ] ]"]) (book-build/code-html "ethos sketch" ["Traits [ A.[ b ] ]"]))))))
(let [{:keys [fail error]} (run-tests 'book-validator-test)] (System/exit (if (zero? (+ fail error)) 0 1)))
