;; A proposal is a directory: a manifest and the edited copies of the modules it changes.
;; The writer copies each module as it stands on origin main of its repository, edits the
;; copies, and gives the publisher the directory. This file holds the manifest, the copy,
;; replace and land commands the writer and the lander run, and the reading of a directory
;; into the book source the builder shows: each module whole under its name, every change
;; marked in place, a passage that leaves one copy and stands in another shown once as moved.
(ns book-proposal
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]))

(def script-directory (str (fs/parent (fs/absolutize *file*))))
(when-not (find-ns 'book-check) (load-file (str (fs/path script-directory "book-check.clj"))))

;; The repositories whose authored modules are named by `<type>:<topic>:<version>`.
(def context-repositories ["psyche-belief" "mind-belief" "field-belief"])
;; The directory holding one checkout of each repository, and the remote branch read.
(def repository-root "/git/github.com/LiGoldragon")
(def remote-name "origin")
(def branch-name "main")
;; The manifest's file name in a proposal directory.
(def manifest-file "manifest.datom")
;; The fewest characters a paragraph holds to be seen as a passage that moved.
(def move-minimum-characters 24)
;; The title every change of a module shows under in the source the builder reads.
(def change-title "Change")

(defn refuse [message] (throw (ex-info message {})))

;; ------------------------------------------------------------------ git

(defn- git
  "Run git in a directory; the output, or nil when git refuses."
  [directory & arguments]
  (let [result (deref (process/process (into ["git" "-C" (str directory)] arguments)
                                       {:out :string :err :string :in ""})
                      60000 ::timeout)]
    (when (and (not= result ::timeout) (zero? (:exit result)))
      (:out result))))

(defn- git! [directory & arguments]
  (or (apply git directory arguments)
      (refuse (str "git " (str/join " " arguments) " failed in " directory))))

(defn repository-directory [root repository] (str (fs/path root repository)))

(defn remote-revision
  "The commit the remote branch of the repository stands at now."
  [root repository]
  (let [directory (repository-directory root repository)]
    (git! directory "fetch" "--quiet" remote-name branch-name)
    (str/trim (git! directory "rev-parse" "FETCH_HEAD"))))

(defn text-at
  "The text of a file at a revision of the repository, or nil when it stands nowhere there."
  [root repository revision path]
  (git (repository-directory root repository) "show" (str revision ":" path)))

;; ------------------------------------------------------------- manifest
;;
;; One datom in the proposal directory:
;;   Manifest.{ «Title» Proposal Creator
;;   [ Changed.{ «repository» «path» «revision» }
;;     New.{ «repository» «path» }
;;     Removed.{ «repository» «path» «revision» } ] }

(def entry-states #{:changed :new :removed})
(def state-names {:changed "Changed" :new "New" :removed "Removed"})
(def kinds ["Proposal" "Review"])

(defn manifest-text [{:keys [title kind creator entries]}]
  (str "Manifest.{ «" title "» " kind " " creator "\n"
       "[ " (str/join "\n  " (for [{:keys [state repository path revision]} entries]
                               (str (state-names state) ".{ «" repository "» «" path "»"
                                    (when revision (str " «" revision "»")) " }")))
       " ] }\n"))

(defn- tokens [text]
  (re-seq #"«[^»]*»|[A-Za-z][A-Za-z0-9]*\.(?=[{\[])|[\[\]{}]|[^\s\[\]{}«»]+" text))

(defn- read-forms
  "The forms of a token list up to the closer that ends it: a string, a bare word,
  [:variant name forms] or [:group forms]."
  [token-list]
  (loop [remaining token-list forms []]
    (if-let [token (first remaining)]
      (cond
        (#{"]" "}"} token) [forms (rest remaining)]
        (#{"[" "{"} token) (let [[inside after] (read-forms (rest remaining))]
                             (recur after (conj forms [:group inside])))
        (re-matches #"[A-Za-z][A-Za-z0-9]*\." token)
        (let [opener (second remaining)
              [inside after] (read-forms (drop 2 remaining))]
          (when-not (#{"[" "{"} opener) (refuse (str "Manifest: " token " is followed by neither { nor [.")))
          (recur after (conj forms [:variant (subs token 0 (dec (count token))) inside])))
        (str/starts-with? token "«") (recur (rest remaining) (conj forms (subs token 1 (dec (count token)))))
        :else (recur (rest remaining) (conj forms token)))
      [forms nil])))

(defn read-manifest
  "Read the manifest and its entries, ignoring the obsolete slot in older snapshots."
  [text]
  (let [[forms rest-tokens] (read-forms (tokens text))
        form (first forms)
        [tag name inside] (when (vector? form) form)]
    (when-not (and (= 1 (count forms)) (nil? rest-tokens) (= [:variant "Manifest"] [tag name]))
      (refuse "Manifest: one Manifest.{ ... } datom is expected."))
    (let [[title kind creator] inside
          entry-group (peek inside)
          entries (when (and (vector? entry-group) (= :group (first entry-group))) (second entry-group))]
      (when-not (and (#{4 5} (count inside)) (string? title) (some #{kind} kinds) entries)
        (refuse "Manifest: Manifest.{ «Title» Proposal|Review Creator [ entries ] } is expected."))
      (when-not (some #{creator} book-check/subtitle-models)
        (refuse (str "Manifest: the creator is one of " (str/join ", " book-check/subtitle-models) ".")))
      {:title title :kind kind :creator creator
       :entries (vec (for [form entries
                           :let [[tag state-name fields] (when (vector? form) form)
                                 state (some (fn [[state name]] (when (= name state-name) state)) state-names)
                                 [repository path revision] (when (vector? fields) fields)]]
                       (do (when-not (and (= :variant tag) state (string? repository) (string? path)
                                          (= (if (= state :new) 2 3) (count fields)))
                             (refuse (str "Manifest: an entry is Changed.{ «repository» «path» «revision» }, "
                                          "New.{ «repository» «path» } or Removed.{ «repository» «path» «revision» }.")))
                           (cond-> {:state state :repository repository :path path}
                             revision (assoc :revision revision)))))})))

(defn manifest-path [directory] (str (fs/path directory manifest-file)))

(defn- proposal-file [directory file unavailable]
  (let [root (fs/real-path directory)
        resolved (try (fs/real-path file) (catch java.io.IOException _ nil))]
    (when-not (and resolved (fs/starts-with? resolved root) (fs/regular-file? resolved))
      (refuse (str unavailable file)))
    resolved))

(defn- directory-manifest-text [directory]
  (let [path (proposal-file directory (manifest-path directory) "No readable manifest at ")]
    (slurp (str path) :encoding "UTF-8")))

(defn read-directory-manifest [directory]
  (read-manifest (directory-manifest-text directory)))

(defn- write-directory-manifest! [directory manifest]
  (spit (manifest-path directory) (manifest-text manifest) :encoding "UTF-8"))

(defn set-creator!
  "Name the creating model in an existing proposal directory, whose manifest may be of the
  older form with no creator. The copies are not touched."
  [directory creator]
  (when-not (some #{creator} book-check/subtitle-models)
    (refuse (str "Creator is one of " (str/join ", " book-check/subtitle-models) ", not " creator)))
  (let [text (slurp (manifest-path directory) :encoding "UTF-8")
        headed (str/replace-first text #"^(Manifest\.\{ «[^»]*» (?:Proposal|Review))(?: (?!None\b|Some\.)[A-Za-z]+)?(?=\s)"
                                  (str "$1 " creator))]
    (write-directory-manifest! directory (read-manifest headed))
    creator))

(defn copy-path
  "Where the copy of an entry's module lies in the proposal directory."
  [directory {:keys [repository path]}] (str (fs/path directory repository path)))

(defn- clean-title [title]
  (when-not (book-check/presentation-name? title)
    (refuse "Title must be a PascalCase Presentation name and revision, such as WhereAVectorIsRead.1."))
  title)

;; ------------------------------------------------------ copy, new, remove

(defn find-module
  "The repository, path, revision and text of the module a name gives, which stands in
  exactly one context repository on its remote branch; or of `repository › path`."
  [root specification revisions]
  (let [revision-of (fn [repository]
                      (or (get @revisions repository)
                          (let [revision (remote-revision root repository)]
                            (swap! revisions assoc repository revision)
                            revision)))
        [_ explicit-repository explicit-path] (re-matches book-check/module-location specification)
        path (or explicit-path (book-check/module-path specification))]
    (when-not path (refuse (str "Not a module name, like vision:belief-modules:0, nor repository › path: " specification)))
    (let [candidates (if explicit-repository [explicit-repository] context-repositories)
          _ (when (and explicit-repository (not (book-check/valid-location? explicit-repository path)))
              (refuse (str "Invalid module location: " specification)))
          found (vec (for [repository candidates
                           :let [revision (revision-of repository)
                                 text (text-at root repository revision path)]
                           :when text]
                       {:repository repository :path path :revision revision :text text}))]
      (case (count found)
        0 (refuse (str "The module " specification " stands in none of " (str/join ", " candidates) " on " branch-name "."))
        1 (first found)
        (refuse (str "The module " specification " stands in several repositories: "
                     (str/join ", " (map :repository found))))))))

(defn- start-manifest
  "The manifest of a proposal directory, made when the directory has none."
  [directory {:keys [title kind creator]}]
  (if (fs/exists? (manifest-path directory))
    (read-directory-manifest directory)
    (do (when-not title (refuse "A new proposal directory needs --title."))
        (when-not creator (refuse "A new proposal directory needs --creator."))
        (fs/create-dirs directory)
        {:title (clean-title title) :kind (or kind "Proposal") :creator creator :entries []})))

(defn- with-options [manifest {:keys [title kind creator]}]
  (cond-> manifest
    title (assoc :title (clean-title title))
    creator (assoc :creator (if (some #{creator} book-check/subtitle-models)
                              creator
                              (refuse (str "Creator is one of " (str/join ", " book-check/subtitle-models) ", not " creator))))
    kind (assoc :kind (if (some #{kind} kinds) kind (refuse (str "Kind is Proposal or Review, not " kind))))))

(defn- same-module? [a b] (and (= (:repository a) (:repository b)) (= (:path a) (:path b))))

(defn- added-entry [manifest entry]
  (when (some #(same-module? % entry) (:entries manifest))
    (refuse (str "The proposal already holds " (:repository entry) " › " (:path entry) ".")))
  (update manifest :entries conj entry))

(defn copy!
  "Copy each module as it stands on the remote branch of its repository into the
  directory, recording the revision it came from. A name is vision:belief-modules:0."
  [directory specifications options root]
  (when (empty? specifications) (refuse "Copy needs at least one module name."))
  (let [revisions (atom {})
        manifest (with-options (start-manifest directory options) options)
        found (mapv #(find-module root % revisions) specifications)
        manifest (reduce (fn [manifest {:keys [repository path revision]}]
                           (added-entry manifest {:state :changed :repository repository :path path :revision revision}))
                         manifest found)]
    (doseq [{:keys [repository path text]} found]
      (let [target (copy-path directory {:repository repository :path path})]
        (fs/create-dirs (fs/parent target))
        (spit target text :encoding "UTF-8")))
    (write-directory-manifest! directory manifest)
    (mapv #(copy-path directory %) found)))

(defn new!
  "Begin a module that does not exist: an empty copy in the directory, to be written."
  [directory repository module-name options root]
  (let [path (or (book-check/module-path module-name) module-name)
        manifest (with-options (start-manifest directory options) options)]
    (when-not (book-check/valid-location? repository path)
      (refuse (str "Invalid module location: " repository " › " path)))
    (when (text-at root repository (remote-revision root repository) path)
      (refuse (str repository " › " path " already stands on " branch-name "; copy it instead.")))
    (let [manifest (added-entry manifest {:state :new :repository repository :path path})
          target (copy-path directory {:repository repository :path path})]
      (fs/create-dirs (fs/parent target))
      (spit target "" :encoding "UTF-8")
      (write-directory-manifest! directory manifest)
      target)))

(defn remove!
  "Name a module as removed by the proposal, at the revision it stands at now."
  [directory specification options root]
  (let [manifest (with-options (start-manifest directory options) options)
        {:keys [repository path revision]} (find-module root specification (atom {}))]
    (write-directory-manifest! directory
                               (added-entry manifest {:state :removed :repository repository :path path :revision revision}))
    (str repository " › " path)))

;; --------------------------------------------------------------- replace

(defn- occurrences [text old]
  (loop [from 0 found []]
    (let [at (str/index-of text old from)]
      (if at (recur (+ at (count old)) (conj found at)) found))))

(defn- manifest-above
  "The directory above a path that holds a manifest, with the path relative to it."
  [path]
  (loop [directory (fs/parent (fs/absolutize path))]
    (cond
      (nil? directory) nil
      (fs/exists? (manifest-path directory)) (str directory)
      :else (recur (fs/parent directory)))))

(defn replace!
  "Replace the one occurrence of old text in a copy by new text. Refused when the old text
  is absent or occurs twice, or when the file is no copy of a proposal directory."
  [path old new]
  (when (empty? old) (refuse "The old text is empty."))
  (let [directory (or (manifest-above path) (refuse (str path " is not in a proposal directory.")))
        manifest (read-directory-manifest directory)
        absolute (str (fs/absolutize path))]
    (when-not (some #(and (not= :removed (:state %)) (= absolute (str (fs/absolutize (copy-path directory %)))))
                    (:entries manifest))
      (refuse (str path " is not a copy the manifest holds.")))
    (let [text (slurp absolute :encoding "UTF-8")
          found (occurrences text old)]
      (case (count found)
        0 (refuse (str "The old text is absent from " path "."))
        1 (do (spit absolute (str (subs text 0 (first found)) new (subs text (+ (first found) (count old)))) :encoding "UTF-8")
              absolute)
        (refuse (str "The old text occurs " (count found) " times in " path "."))))))

;; ------------------------------------------------------------------ land

(defn- temporary-files [contents f]
  (let [directory (fs/create-temp-dir {:prefix "book-proposal-"})]
    (try
      (let [paths (vec (map-indexed (fn [i text]
                                      (let [path (str (fs/path directory (str "file-" i)))]
                                        (spit path text :encoding "UTF-8") path))
                                    contents))]
        (f paths))
      (finally (fs/delete-tree directory)))))

(defn merge-texts
  "The module as it stands, with the difference between the base and the copy applied:
  {:text merged} or {:conflicts n} when part of the difference does not apply."
  [current base copy]
  (temporary-files [current base copy]
                   (fn [[current-path base-path copy-path]]
                     (let [result (deref (process/process ["git" "merge-file" "-p" current-path base-path copy-path]
                                                          {:out :string :err :string :in ""})
                                         60000 ::timeout)]
                       (cond
                         (= result ::timeout) (refuse "git merge-file did not finish.")
                         (neg? (:exit result)) (refuse (str "git merge-file failed: " (:err result)))
                         (pos? (:exit result)) {:conflicts (:exit result)}
                         :else {:text (:out result)})))))

(defn landing
  "What landing a proposal directory does: [{:entry :action :text}] with :action
  :write or :delete or :keep, or a refusal naming every module that does not apply."
  [directory root]
  (let [{:keys [entries]} (read-directory-manifest directory)
        revisions (atom {})
        current-revision (fn [repository]
                           (or (get @revisions repository)
                               (let [revision (remote-revision root repository)]
                                 (swap! revisions assoc repository revision)
                                 revision)))
        results (for [{:keys [state repository path revision] :as entry} entries
                      :let [where (str repository " › " path)
                            current (text-at root repository (current-revision repository) path)
                            base (when revision (text-at root repository revision path))
                            copy (when (not= state :removed) (slurp (copy-path directory entry) :encoding "UTF-8"))]]
                  (case state
                    :new (if current
                           {:entry entry :refusal (str where " already stands on " branch-name ".")}
                           {:entry entry :action :write :text copy})
                    :removed (cond (nil? base) {:entry entry :refusal (str where " stood at no module at its recorded revision.")}
                                   (nil? current) {:entry entry :action :keep}
                                   (= current base) {:entry entry :action :delete}
                                   :else {:entry entry :refusal (str where " changed since it was copied, so its removal does not apply.")})
                    :changed (cond (nil? base) {:entry entry :refusal (str where " stood at no module at its recorded revision.")}
                                   (nil? current) {:entry entry :refusal (str where " no longer stands on " branch-name ".")}
                                   (= copy base) {:entry entry :action :keep}
                                   (= current base) {:entry entry :action :write :text copy}
                                   (= current copy) {:entry entry :action :keep}
                                   :else (let [{:keys [text conflicts]} (merge-texts current base copy)]
                                           (if text
                                             {:entry entry :action :write :text text}
                                             {:entry entry :refusal (str where " moved since it was copied, and " conflicts
                                                                         " part" (when (not= 1 conflicts) "s")
                                                                         " of the difference does not apply to it.")})))))
        results (vec results)]
    (when-let [refusals (seq (keep :refusal results))]
      (refuse (str/join "\n" refusals)))
    results))

(defn land!
  "Apply the difference of every copy to the module as it stands, into the working tree of
  each repository under root; nothing is written when any part does not apply."
  [directory root]
  (let [results (landing directory root)]
    (vec (for [{:keys [entry action text]} results
               :let [{:keys [repository path]} entry
                     target (str (fs/path root repository path))
                     where (str repository " › " path)]]
           (case action
             :write (do (fs/create-dirs (fs/parent target))
                        (spit target text :encoding "UTF-8")
                        (str "written " where))
             :delete (do (fs/delete-if-exists target) (str "removed " where))
             :keep (str "unchanged " where))))))

;; ------------------------------------------------- a directory as a book
;;
;; Each module of the manifest is compared with the module at its recorded revision.
;; Lines are compared as lines; an unchanged run is the module's own text, and every
;; change stands in its place as an in-place proposal of the module view the builder reads.

(defn- text-lines
  "The lines of a text, without the one newline that ends it."
  [text]
  (let [text (str/replace text "\r\n" "\n")
        text (if (str/ends-with? text "\n") (subs text 0 (dec (count text))) text)]
    (if (= "" text) [] (vec (str/split text #"\n" -1)))))

(defn- trimmed-lines
  "The lines without the blank ones that begin and end them."
  [lines]
  (->> lines (drop-while str/blank?) reverse (drop-while str/blank?) reverse vec))

(defn- front-matter-and-body [text]
  (let [text (str/replace text "\r\n" "\n")]
    (if-let [[whole front] (re-find #"\A---\n((?s:.*?))\n---(?:\n|\z)" text)]
      {:front (text-lines front) :body (trimmed-lines (text-lines (subs text (count whole))))}
      {:front [] :body (trimmed-lines (text-lines text))})))

(defn front-fields
  "Group a front matter's top-level fields with their continuation lines, in source order.
  An unrecognised line is kept rather than lost."
  [lines]
  (reduce (fn [fields line]
            (if-let [[_ key quoted-type value] (re-matches #"^(?:([A-Za-z_][A-Za-z0-9_ -]*?)|('type'|\"type\"))[ \t]*:[ \t]*(.*)$" line)]
              (conj fields {:key (or key "type") :values [value] :raw [line]})
              (cond
                (re-find #"^#" line) fields
                (seq fields) (-> fields
                                 (update-in [(dec (count fields)) :values] conj line)
                                 (update-in [(dec (count fields)) :raw] conj line))
                (str/blank? line) fields
                :else [{:values [line] :raw [line]}])))
          [] lines))

(defn- unquote-field [value]
  (cond
    (re-matches #"\".*\"" value) (str/replace (subs value 1 (dec (count value))) #"\\(.)" "$1")
    (re-matches #"'.*'" value) (str/replace (subs value 1 (dec (count value))) "''" "'")
    :else value))

(defn field-text
  "A value as reading text. Keep lines in multiline values; a folded block reads as prose."
  [{:keys [values]}]
  (let [[head & more] (mapv str/trim values)]
    (cond
      (re-matches #"[|>][+-]?" head)
      (str/join (if (str/starts-with? head ">") " " "\n") (trimmed-lines more))
      (every? str/blank? more) (unquote-field head)
      :else (str/join "\n" (trimmed-lines (cons head more))))))

(defn dependency-items
  "Inline or block dependency names, in order; nil when the value is not a list."
  [{:keys [values]}]
  (let [lines (->> values (map #(str/trim (str/replace % #"(?:^|[ \t]+)#.*$" "")))
                   (remove str/blank?))
        inline (second (re-matches #"\[(.*)\]" (str/join " " lines)))]
    (cond
      (some? inline) (mapv unquote-field (remove str/blank? (str/split inline #"[,\s]+")))
      (every? #(re-matches #"-[ \t]+.+" %) lines)
      (mapv #(unquote-field (str/trim (subs % 1))) lines))))

(defn- diff-ops
  "The lines of two line vectors as ops {:sign :keep|:del|:add :text :b base-index :c copy-index}."
  [base copy]
  (if (= base copy)
    (vec (map-indexed (fn [k line] {:sign :keep :text line :b k :c k}) base))
    (temporary-files [(str (str/join "\n" base) (when (seq base) "\n"))
                      (str (str/join "\n" copy) (when (seq copy) "\n"))]
                     (fn [[base-path copy-path]]
                       (let [diff (deref (process/process ["git" "diff" "--no-index" "--no-color" "--patience" "--text" "-U0"
                                                          "--no-ext-diff" base-path copy-path]
                                                         {:out :string :err :string :in ""})
                                         60000 ::timeout)
                             _ (when-not (= 1 (:exit diff)) (refuse "module-line-comparison-unavailable"))
                             hunks (for [[_ a b c d] (re-seq #"(?m)^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@" (:out diff))]
                                     [(parse-long a) (if b (parse-long b) 1) (parse-long c) (if d (parse-long d) 1)])]
                         (loop [hunks hunks i 0 ops []]
                           (if-let [[a b c d] (first hunks)]
                             (let [base-start (if (zero? b) a (dec a))
                                   copy-start (if (zero? d) c (dec c))
                                   offset (- copy-start base-start)]
                               (recur (rest hunks) (+ base-start b)
                                      (-> ops
                                          (into (for [k (range i base-start)] {:sign :keep :text (base k) :b k :c (+ k offset)}))
                                          (into (for [k (range base-start (+ base-start b))] {:sign :del :text (base k) :b k}))
                                          (into (for [k (range copy-start (+ copy-start d))] {:sign :add :text (copy k) :c k})))))
                             (into ops (for [k (range i (count base))]
                                         {:sign :keep :text (base k) :b k :c (+ k (- (count copy) (count base)))})))))))))

(defn- fence-open [line] (second (re-find #"^ {0,3}(`{3,}|~{3,})" line)))
(defn- fence-closes? [open line]
  (boolean (re-find (re-pattern (str "^ {0,3}" (java.util.regex.Pattern/quote (subs open 0 1)) "{" (count open) ",}\\s*\\z")) line)))

(defn- fence-ids
  "For each line, the index of the line opening the fence it lies in (its own opening line
  and its closing line among them), or nil outside fences."
  [lines]
  (loop [k 0 open nil start nil out []]
    (if (>= k (count lines))
      out
      (let [line (lines k)]
        (cond
          open (recur (inc k) (when-not (fence-closes? open line) open) (when-not (fence-closes? open line) start) (conj out start))
          (fence-open line) (recur (inc k) (fence-open line) k (conj out k))
          :else (recur (inc k) nil nil (conj out nil)))))))

(defn- table-ids
  "Each unfenced Markdown row belongs to its complete table, including the header."
  [lines fences]
  (loop [i 0 out []]
    (if (>= i (count lines))
      out
      (if (and (nil? (fences i)) (book-check/markdown-table-at? lines i))
        (let [end (book-check/markdown-table-end lines i)
              end (or (first (filter fences (range i end))) end)]
          (recur end (into out (repeat (- end i) [:table i]))))
        (recur (inc i) (conj out nil))))))

(defn- op-fences [ops base-fences copy-fences]
  (mapv (fn [{:keys [b c]}]
          (cond-> #{}
            (and b (base-fences b)) (conj [:b (base-fences b)])
            (and c (copy-fences c)) (conj [:c (copy-fences c)])))
        ops))

(defn- in-module-fence? [base-fences copy-fences {:keys [b c]}]
  (or (and b (base-fences b)) (and c (copy-fences c))))

(defn- change-regions
  "The [start end] position intervals of the ops that change, each widened to hold
  every fence or Markdown table it touches whole, and merged where they meet."
  [ops blocks]
  (let [positions-of (reduce (fn [m [p keys]] (reduce #(update %1 %2 (fnil conj []) p) m keys))
                             {} (map-indexed vector blocks))
        span (fn [key] [(apply min (positions-of key)) (apply max (positions-of key))])
        merge-intervals (fn [intervals]
                          (reduce (fn [merged [s e]]
                                    (if-let [[ls le] (peek merged)]
                                      (if (<= s (inc le)) (conj (pop merged) [ls (max le e)]) (conj merged [s e]))
                                      (conj merged [s e])))
                                  [] (sort intervals)))
        widen (fn [[s e]]
                (reduce (fn [[s e] p]
                          (reduce (fn [[s e] key] (let [[fs fe] (span key)] [(min s fs) (max e fe)])) [s e] (blocks p)))
                        [s e] (range s (inc e))))]
    (loop [intervals (merge-intervals (for [[p op] (map-indexed vector ops) :when (not= :keep (:sign op))] [p p]))]
      (let [widened (merge-intervals (map widen intervals))]
        (if (= widened intervals) intervals (recur widened))))))

(defn- signed [sign line] (if (str/blank? line) sign (str sign " " line)))

(defn- line-region-render
  "The lines of a run of ops as an in-place proposal's body."
  [ops]
  (loop [ops ops base-open nil copy-open nil out []]
    (if-let [{:keys [sign text]} (first ops)]
      (let [opener (fence-open text)
            in-base (and (#{:keep :del} sign) base-open)
            in-copy (and (#{:keep :add} sign) copy-open)
            inside (or in-base in-copy)
            closing (and inside (fence-closes? inside text))
            opening (and (not inside) opener)
            bare (or closing opening)
            next-base (cond (not (#{:keep :del} sign)) base-open
                            closing nil
                            opening opener
                            :else base-open)
            next-copy (cond (not (#{:keep :add} sign)) copy-open
                            closing nil
                            opening opener
                            :else copy-open)]
        (recur (rest ops) next-base next-copy
               (conj out (cond
                           bare text
                           (= sign :keep) (if (str/blank? text) "" (str "  " text))
                           (= sign :del) (signed "-" text)
                           :else (signed "+" text)))))
      out)))

(defn- fence-spans
  "The complete old and new fences in a region, retaining their own delimiters and bodies."
  [ops membership]
  (let [positions (reduce (fn [acc [p keys]]
                            (reduce #(update %1 %2 (fnil conj []) p) acc keys))
                          {} (map-indexed vector membership))]
    (keep (fn [[id ps]]
            (let [[side start] id
                  lines (mapv (comp :text ops) ps)
                  opening (first lines)
                  marker (fence-open opening)
                  body (subvec lines 1 (max 1 (dec (count lines))))]
              (when (and (= start (side (ops (first ps))))
                         marker (> (count lines) 2) (fence-closes? marker (peek lines))
                         (some (complement str/blank?) body))
                {:id id :side side :start (first ps) :end (peek ps)
                 :open opening :close (peek lines) :body body
                 :language (:language (book-check/markdown-fence opening))
                 :info (str/trim (subs (str/triml opening) (count marker)))})))
          positions)))

(defn- overlapping-fences [spans]
  (reduce (fn [groups {:keys [start end] :as span}]
            (if-let [{last-end :end :as group} (peek groups)]
              (if (<= start last-end)
                (conj (pop groups) (-> group (update :end max end) (update :spans conj span)))
                (conj groups {:start start :end end :spans [span]}))
              [{:start start :end end :spans [span]}]))
          [] (sort-by :start spans)))

(defn- whole-fence-lines [{:keys [side open close body info]}]
  ;; Give an unlabelled fence its existing text rendering in this generated source.
  (let [sign (if (= side :b) "-" "+")]
    (into [(if (str/blank? info) (str (str/trimr open) "text") open)]
          (concat (map #(signed sign %) body) [close]))))

(defn- region-render
  "Project a changed sketch or changed opening info as two balanced, whole code blocks.
  A shared line can align two authored fences; it does not turn either opener into code."
  [ops base-fences copy-fences]
  (let [membership (op-fences ops base-fences copy-fences)
        pairs (filter (fn [{:keys [start end spans]}]
                        (let [by-side (group-by :side spans)
                              identifiers (set (map :id spans))]
                          (and (seq (:b by-side)) (seq (:c by-side))
                               (some #(not= :keep (:sign %)) (subvec ops start (inc end)))
                               (every? (fn [p] (or (str/blank? (:text (ops p)))
                                                   (some identifiers (membership p))))
                                       (range start (inc end)))
                               (or (some #(book-check/ethos-sketch? (:language %)) spans)
                                   (not= (mapv :info (:b by-side)) (mapv :info (:c by-side)))))))
                      (overlapping-fences (fence-spans ops membership)))]
    (loop [p 0 changes (seq pairs) out []]
      (if-let [{:keys [start end spans]} (first changes)]
        (recur (inc end) (next changes)
               (into out (concat (line-region-render (subvec ops p start))
                                 (apply concat (interpose [""]
                                                          (map whole-fence-lines
                                                               (sort-by (juxt :side :start) spans)))))))
        (into out (line-region-render (subvec ops p)))))))

(defn- sign-like? [line]
  (or (= line "-") (= line "+") (str/starts-with? line "- ") (str/starts-with? line "+ ") (str/starts-with? line "  ")))

;; --- the passages that moved between modules

(defn- paragraphs
  "The paragraphs of the changed ops of one sign outside every fence:
  [{:positions [p..] :text}], a paragraph being consecutive nonblank lines."
  [ops fences sign]
  (loop [positions (range (count ops)) current [] out []]
    (let [flush (fn [out] (if (seq current)
                            (conj out {:positions current :text (str/join "\n" (map #(:text (ops %)) current))})
                            out))]
      (if-let [p (first positions)]
        (let [op (ops p)]
          (if (and (= sign (:sign op)) (not (str/blank? (:text op))) (empty? (fences p)))
            (recur (rest positions) (conj current p) out)
            (recur (rest positions) [] (flush out))))
        (flush out)))))

(defn- only-blanks-between? [ops sign from to]
  (every? #(and (= sign (:sign (ops %))) (str/blank? (:text (ops %)))) (range (inc from) to)))

(defn- find-moves
  "Passages that leave one module and stand in another: [{:from :to :from-positions :to-positions
  :lines}], each a run of whole paragraphs, in the order the modules are read. `modules` is
  [{:ops :fences}]."
  [modules]
  (let [removed (vec (for [[m {:keys [ops fences]}] (map-indexed vector modules)
                           paragraph (paragraphs ops fences :del)
                           :when (>= (count (:text paragraph)) move-minimum-characters)]
                      (assoc paragraph :module m)))
        added (vec (for [[m {:keys [ops fences]}] (map-indexed vector modules)
                         paragraph (paragraphs ops fences :add)]
                     (assoc paragraph :module m)))
        pairs (loop [removed removed used #{} out []]
                (if-let [paragraph (first removed)]
                  (if-let [target (first (filter #(and (not (used (:positions %))) (not= (:module %) (:module paragraph))
                                                       (= (:text %) (:text paragraph)))
                                                 added))]
                    (recur (rest removed) (conj used (:positions target)) (conj out [paragraph target]))
                    (recur (rest removed) used out))
                  out))
        adjacent? (fn [ops sign a b] (and (= (:module a) (:module b))
                                          (only-blanks-between? ops sign (peek (:positions a)) (first (:positions b)))))]
    (reduce (fn [moves [from to]]
              (let [last-move (peek moves)
                    ops-of (fn [m] (:ops (modules m)))]
                (if (and last-move
                         (= (:module from) (:from last-move)) (= (:module to) (:to last-move))
                         (adjacent? (ops-of (:from last-move)) :del {:module (:from last-move) :positions [(peek (:from-positions last-move))]} from)
                         (adjacent? (ops-of (:to last-move)) :add {:module (:to last-move) :positions [(peek (:to-positions last-move))]} to))
                  (conj (pop moves) (-> last-move
                                        (update :from-positions into (concat (range (inc (peek (:from-positions last-move))) (first (:positions from)))
                                                                             (:positions from)))
                                        (update :to-positions into (concat (range (inc (peek (:to-positions last-move))) (first (:positions to)))
                                                                           (:positions to)))))
                  (conj moves {:from (:module from) :to (:module to)
                               :from-positions (vec (:positions from)) :to-positions (vec (:positions to))}))))
            [] pairs)))

;; --- one module's view

(defn- proposal-head [number entry]
  (str "#### Proposal " number ": " change-title " · " (book-check/module-location-text entry)))

(defn- container [name lines] (concat [(str "::: " name)] lines [":::"]))

(defn- with-blank-before [out]
  (if (or (empty? out) (str/blank? (peek out))) out (conj out "")))

(defn- split-description [front keep-description?]
  (let [fields (front-fields front)
        description (when-not keep-description?
                      (first (filter #(= "description" (:key %)) fields)))]
    {:description (when description
                    (let [text (str/join " " (remove str/blank? (str/split-lines (field-text description))))]
                      (if (str/blank? text) "None" text)))
     :fields (filterv #(and (not (identical? description %)) (not= "type" (:key %))) fields)}))

(defn- module-parts [{:keys [path]} text]
  (let [{:keys [front body]} (when text (front-matter-and-body text))
        body (or body [])
        close (when (and (str/ends-with? path ".md")
                         (= "::: description" (first body)))
                (first (filter #(= ":::" (body %)) (range 1 (count body)))))
        read (when close (book-check/description-sides (subvec body 1 close)))
        subtitle (when-not (:signed read) (:current read))
        start (if subtitle
                (or (first (remove #(str/blank? (body %)) (range (inc close) (count body))))
                    (count body))
                0)
        metadata (split-description front (some? subtitle))]
    (assoc metadata :body (subvec body start) :body-offset start
           :description (or subtitle (:description metadata))
           :subtitle? (some? subtitle))))

(defn- prepare-module
  "A module of the manifest read for comparison: the entry, its lines before and after,
  and the ops between them."
  [{:keys [state] :as entry} base-text copy-text compare-ops]
  (let [{base :body :as old} (module-parts entry base-text)
        {copy :body :as new} (module-parts entry copy-text)
        base-fences (fence-ids base)
        copy-fences (fence-ids copy)
        raw-ops (diff-ops base copy)
        ops (if compare-ops
              (vec (compare-ops raw-ops (partial in-module-fence? base-fences copy-fences)))
              raw-ops)
        fences (op-fences ops base-fences copy-fences)
        blocks (if (str/ends-with? (:path entry) ".md")
                 (mapv into fences (op-fences ops (table-ids base base-fences)
                                             (table-ids copy copy-fences)))
                 fences)]
    {:entry entry
     :new? (= state :new)
     :ops ops
     :base-fences base-fences
     :copy-fences copy-fences
     :fences fences
     :blocks blocks
     :old-description (:description old)
     :new-description (:description new)
     :subtitle? (if (:description new) (:subtitle? new) (:subtitle? old))
     :old-body-offset (:body-offset old)
     :new-body-offset (:body-offset new)
     :old-fields (:fields old)
     :new-fields (:fields new)
     :old-front (vec (mapcat :raw (:fields old)))
     :new-front (vec (mapcat :raw (:fields new)))}))

(defn- numbered-moves
  "The moves between the prepared modules, each with its number and its place in both."
  [modules next-number!]
  (let [moves (find-moves modules)]
    (vec (for [{:keys [from to from-positions to-positions]} moves]
           {:id (next-number!) :from from :to to :from-positions from-positions :to-positions to-positions
            :lines (mapv #(:text (get-in modules [to :ops %])) to-positions)}))))

(defn- move-index
  "For each module, the move each of its op positions belongs to: {position {:move :side}}."
  [modules moves]
  (reduce (fn [index {:keys [from to from-positions to-positions] :as move}]
            (-> index
                (update from into (for [p from-positions] [p {:move move :side :from}]))
                (update to into (for [p to-positions] [p {:move move :side :to}]))))
          (vec (repeat (count modules) {}))
          moves))

(defn- plain-lines
  "Unchanged lines as the module has them, except that right after a proposal the
  lines that read as signs stand as context, so the proposal does not take them as changes."
  [texts tail?]
  (reduce (fn [[out tail?] text]
            (if (and tail? (or (str/blank? text) (sign-like? text)))
              [(conj out (if (str/blank? text) "" (str "  " text))) true]
              [(conj out text) false]))
          [[] tail?] texts))

(defn- front-source
  "Diagnostic Markdown for book-tools source. The renderer receives the fields separately,
  so the generated fence and an authored YAML fence are never confused."
  [lines]
  (let [width (reduce max 3 (map #(inc (count %)) (mapcat #(re-seq #"`+" %) lines)))
        fence (apply str (repeat width "`"))]
    (into [(str fence "yaml")] (concat lines [fence]))))

(defn- module-view
  "The lines of one module's view: its heading, its description, and its body whole with
  every change standing in its place."
  [modules index m state next-number!]
  (let [{:keys [entry ops blocks base-fences copy-fences new? revised-new? uncompared? old-description new-description subtitle? old-fields new-fields new-front front-ops]} (modules m)
        whole-addition? (and new? (not revised-new?))
        move-at (index m)
        heading (str "## " (book-check/module-location-text entry) (cond revised-new? ", a revised new file" new? ", a new file"))
        description
        (cond
          whole-addition? (when new-description (container "description" (map #(signed "+" %) (str/split-lines new-description))))
          (= old-description new-description)
          (when new-description (container "description" (str/split-lines new-description)))
          :else (concat [(proposal-head (next-number!) entry) ""]
                        (container "description"
                                   (concat (map #(signed "-" %) (some-> old-description str/split-lines))
                                           (map #(signed "+" %) (some-> new-description str/split-lines))))))
        front-heading (when (seq front-ops) [(proposal-head (next-number!) entry) ""])
        front (cond
                (seq front-ops) (front-source (map (fn [{:keys [sign text]}]
                                                    (signed ({:add "+" :del "-" :keep " "} sign) text))
                                                  front-ops))
                (seq new-front) (front-source (if whole-addition? (map #(signed "+" %) new-front) new-front)))
        regions (if whole-addition?
                  (if (seq ops) [[0 (dec (count ops))]] [])
                  (change-regions ops blocks))
        prefix (-> [heading ""]
                   (into (when description (concat description [""])))
                   (into front-heading))
        head (into prefix (when front (conj front "")))
        front-placement (when front
                          {:line (count prefix) :length (count front)
                           :old old-fields :new new-fields})
        subtitle-placement (when (and description subtitle?)
                             {:line (+ 2 (if (or whole-addition? (= old-description new-description)) 0 2))
                              :subtitle true})
        tail-after-head? (boolean (and (not uncompared?)
                                       (or (and (not whole-addition?) (not= old-description new-description))
                                           front-heading)))
        emit-segment (fn [out segment]
                       (if (some #(not (str/blank? (:text %))) segment)
                         (let [lines (region-render segment base-fences copy-fences)]
                           (if whole-addition?
                             (into out lines)
                             (-> (with-blank-before out)
                                 (conj (proposal-head (next-number!) entry))
                                 (conj "")
                                 (into lines))))
                         out))
        emit-move (fn [out {:keys [move side]}]
                    (let [{:keys [id from to lines]} move
                          state-word state]
                      (-> (with-blank-before out)
                          (conj (str "#### Proposal " id ": " change-title " · " (book-check/module-location-text entry)))
                          (conj "")
                          (into (if (= side :to)
                                  (container (str "move " state-word)
                                             (concat [(str "from: " (book-check/module-location-text (get-in modules [from :entry])))
                                                      (str "to: " (book-check/module-location-text (get-in modules [to :entry]))) ""]
                                                     lines))
                                  (container (str "moved " state-word)
                                             [(str "to: " (book-check/module-location-text (get-in modules [to :entry])))]))))))
        render-region (fn [out [s e]]
                        (loop [p s segment [] out out done #{}]
                          (if (> p e)
                            (emit-segment out segment)
                            (if-let [{:keys [move] :as mark} (move-at p)]
                              (let [out (emit-segment out segment)]
                                (if (done (:id move))
                                  (recur (inc p) [] out done)
                                  (recur (inc p) [] (emit-move out mark) (conj done (:id move)))))
                              (recur (inc p) (conj segment (ops p)) out done)))))]
    (loop [regions regions p 0 out head tail? tail-after-head?]
      (if-let [[s e] (first regions)]
        (let [[plain tail?] (plain-lines (map :text (subvec ops p s)) tail?)
              out (-> out (into plain) (render-region [s e]) with-blank-before)]
          (recur (rest regions) (inc e) out true))
        (let [[plain _] (plain-lines (map :text (subvec ops p)) tail?)]
          {:lines (into out plain) :placements (keep identity [subtitle-placement front-placement])})))))

(defn prior-options
  "Read the optional pin pair from command options, with each input present exactly once."
  [arguments]
  (let [value (fn [flag]
                (let [positions (keep-indexed #(when (= flag %2) %1) arguments)]
                  (when (> (count positions) 1)
                    (refuse (str "duplicate-option: " flag)))
                  (when-let [position (first positions)]
                    (let [argument (get (vec arguments) (inc position))]
                      (when (or (str/blank? argument) (str/starts-with? argument "--"))
                        (refuse (str "option-value-required: " flag)))
                      argument))))
        directory (value "--prior-proposal")
        sha256 (value "--prior-sha256")]
    (cond
      (and directory sha256) {:directory directory :sha256 sha256}
      (or directory sha256) (refuse "prior-proposal-and-sha256-required"))))

(defn- prior-store-directory [{:keys [directory sha256]}]
  (let [store (or (System/getenv "NIX_STORE_DIR") "/nix/store")
        canonical (try (fs/real-path directory) (catch java.io.IOException _ nil))]
    (when-not (and (re-matches #"sha256-[A-Za-z0-9+/]{43}=" sha256)
                   canonical (fs/directory? canonical)
                   (= directory (str canonical))
                   (= store (str (fs/parent canonical))))
      (refuse "prior-proposal-requires-store-directory-and-nar-sha256"))
    (let [run (fn [arguments]
                @(process/process arguments {:in "" :out :string :err :string}))
          registration (run ["nix-store" "--check-validity" directory])]
      (when-not (zero? (:exit registration))
        (refuse "prior-proposal-store-path-unregistered"))
      (let [hash (run ["nix" "--extra-experimental-features" "nix-command"
                       "hash" "path" "--algo" "sha256" "--sri" directory])]
        (when-not (and (zero? (:exit hash)) (= sha256 (str/trim (:out hash))))
          (refuse "prior-proposal-digest-mismatch"))))
    directory))

(defn- snapshot-file [directory file]
  (let [expected (fs/absolutize file)]
    (when-not (try (and (fs/regular-file? expected)
                        (= expected (fs/real-path expected))
                        (fs/starts-with? expected (fs/path directory)))
                   (catch java.io.IOException _ false))
      (refuse "prior-proposal-snapshot-file-unavailable"))
    expected))

(defn- revised-module [manifest prior]
  (let [directory (prior-store-directory prior)
        previous (read-manifest (slurp (str (snapshot-file directory (manifest-path directory)))))
        [old] (:entries previous)
        [new] (:entries manifest)]
    (when-not (and (= "Proposal" (:kind previous) (:kind manifest))
                   (= 1 (count (:entries previous)) (count (:entries manifest)))
                   (= :new (:state old) (:state new))
                   (same-module? old new)
                   (book-check/valid-location? (:repository new) (:path new))
                   (str/ends-with? (:path new) ".md"))
      (refuse "prior-proposal-new-module-identity-mismatch"))
    {:directory directory
     :text (slurp (str (snapshot-file directory (copy-path directory old))) :encoding "UTF-8")}))

(defn- projection-value
  "Read or interpret one part of a projection. The authoring projection needs
  every part; publication records unavailable parts and can carry on without them."
  [record-finding! read-part]
  (if record-finding!
    (try
      (read-part)
      (catch clojure.lang.ExceptionInfo problem
        (record-finding! (ex-message problem))
        nil)
      (catch java.io.IOException problem
        (record-finding! (ex-message problem))
        nil))
    (read-part)))

(defn- proposal-copy-file [directory entry]
  (proposal-file directory (copy-path directory entry) "proposal-copy-unavailable: "))

(defn- copy-text [directory entry]
  (slurp (str (proposal-copy-file directory entry)) :encoding "UTF-8"))

(defn- compare-kept-images
  "A reused image reference is context only when its snapshots give it the same bytes."
  [directory previous-directory record-finding! ops fenced?]
  (mapcat (fn [{:keys [sign text] :as op}]
            (let [figure (when (and (= :keep sign) (not (fenced? op)))
                           (book-check/data-figure-line text))]
              (if (book-check/png-figure? figure)
                (if-let [[old new] (projection-value record-finding!
                                                    #(vector (book-check/read-proposal-png previous-directory figure)
                                                             (book-check/read-proposal-png directory figure)))]
                  (if (java.util.Arrays/equals ^bytes old ^bytes new)
                    [(assoc op :image-bytes new)]
                    [(assoc op :sign :del :image-bytes old)
                     (assoc op :sign :add :image-bytes new)])
                  [(assoc op :image-unavailable? true)])
                [op])))
          ops))

(defn- module-images
  [directory previous kind {:keys [entry new? ops fences old-description new-description old-front new-front
                                    old-body-offset new-body-offset]}
   moves record-finding!]
  (when (str/ends-with? (:path entry) ".md")
    (let [location (book-check/module-location-text entry)
          planned-reference? (if previous book-check/image-reference? book-check/proposal-image-reference?)
          unsupported! (fn [text] (refuse (str "proposal-image-placement-unsupported: " location ": " text)))]
      (doseq [line (concat old-front new-front [old-description new-description])
              :when (and line (planned-reference? line))]
        (projection-value record-finding! #(unsupported! line)))
      (keep (fn [[position {:keys [text sign b c image-bytes image-unavailable?]}]]
              (when (and (empty? (fences position)) (not image-unavailable?) (planned-reference? text))
                (projection-value
                 record-finding!
                 (fn []
                   (let [figure (book-check/data-figure-line text)]
                     (when-not (and (= "Proposal" kind)
                                    (case sign
                                      :add true
                                      :del (or previous (= :changed (:state entry)))
                                      :keep (boolean previous))
                                    (not (contains? moves position)) figure)
                       (unsupported! text))
                     (assoc figure :heading (book-check/module-display-name entry)
                            :bytes (or image-bytes (book-check/read-proposal-png
                                                     (if (and previous (= :del sign)) previous directory) figure))
                            :module location
                            :new-module? new? :revised-new? (boolean previous) :sign sign
                            :body-line (inc (if (= :del sign) (+ b old-body-offset) (+ c new-body-offset)))
                            :text text))))))
            (map-indexed vector ops)))))

(defn- comparison-text [root {:keys [state repository path revision]} previous]
  (cond
    previous (:text previous)
    (= state :new) nil
    :else
    (do
      (when-not (and (string? revision) (re-matches #"[a-f0-9]{40}" revision))
        (refuse (str "proposal-revision-invalid: " repository " › " path ": " revision)))
      (or (text-at root repository revision path)
          (refuse (str repository " › " path " stands nowhere at revision " revision "."))))))

(defn- standing-module [entry text]
  (when text
    ;; The source is available, but the requested comparison is not. An
    ;; unchanged comparison preserves it without marking additions/removals.
    (assoc (prepare-module entry text text nil) :new? false :uncompared? true)))

(defn- projected-module
  [directory root prior previous {:keys [state repository path] :as entry} record-finding!]
  (when (projection-value record-finding!
                          #(if (book-check/valid-location? repository path)
                             true
                             (refuse (str "module-location-invalid: " (book-check/module-location-text entry)))))
    (let [base (projection-value record-finding! #(comparison-text root entry previous))
          copy (when-not (= state :removed)
                 (projection-value record-finding! #(copy-text directory entry)))
          comparable? (case state
                        :changed (and base copy)
                        :removed (some? base)
                        :new (and copy (or (not prior) previous)))
          compare-ops (when previous (partial compare-kept-images directory (:directory previous) record-finding!))]
      (or (when comparable?
            (projection-value
             record-finding!
             (fn []
               (let [{:keys [new? old-front new-front] :as module} (prepare-module entry base copy compare-ops)]
                 (cond-> (assoc module :revised-new? (boolean previous))
                   (and (or (not new?) previous) (not= old-front new-front))
                   (assoc :front-ops (diff-ops old-front new-front)))))))
          (standing-module entry (or copy base))))))

(defn- project-directory
  [directory root prior record-finding! {:keys [title kind creator entries] :as manifest}]
  (let [previous (when prior (projection-value record-finding! #(revised-module manifest prior)))
        state (if (= kind "Review") "landed" "proposed")
        counter (atom 0)
        next-number! #(swap! counter inc)
        modules (into [] (keep #(projected-module directory root prior previous % record-finding!)) entries)
        moves (numbered-moves modules next-number!)
        index (move-index modules moves)
        projection (reduce (fn [{:keys [lines front-matter]} m]
                             (let [{view :lines placements :placements} (module-view modules index m state next-number!)]
                               {:lines (into lines (conj view ""))
                                :front-matter (into front-matter
                                                    (map (fn [placement] [(+ (count lines) (:line placement)) placement]))
                                                    placements)}))
                           {:lines [(str "Presentation.{ " title " " kind " }") ""
                                    (str "# " title) "" (book-check/presentation-signature creator) ""]
                            :front-matter {}}
                           (range (count modules)))]
    {:manifest manifest
     :source (str/join "\n" (:lines projection))
     :front-matter (:front-matter projection)
     :images (into [] (map-indexed #(assoc %2 :slot (str %1)))
                   (mapcat #(module-images directory (:directory previous) kind %1 %2 record-finding!)
                           modules index))}))

(defn directory-page
  "Project module copies to book source and the PNGs the comparison places in it."
  ([directory root] (directory-page directory root nil))
  ([directory root prior]
   (project-directory directory root prior nil (read-directory-manifest directory))))

(defn publication-page
  "Project readable module copies to book source. Missing evidence is reported,
  without inventing a comparison or embedding any unverified asset."
  ([directory root] (publication-page directory root nil))
  ([directory root prior]
   (let [source (directory-manifest-text directory)
         findings (volatile! [])
         record-finding! #(vswap! findings conj %)
         manifest (projection-value record-finding! #(read-manifest source))
         page (if manifest
                (project-directory directory root prior record-finding! manifest)
                {:literal-source source})]
     (assoc page :findings @findings))))

(defn directory-source
  "The book source a proposal directory shows."
  ([directory root] (directory-source directory root nil))
  ([directory root prior] (:source (directory-page directory root prior))))

(defn check-directory
  "Report structural and editorial findings in a proposal directory."
  [directory root]
  (try
    (let [{:keys [title entries]} (read-directory-manifest directory)
          faults (concat
                  (when-not (book-check/presentation-name? title) [{:reason "manifest-presentation-name-invalid"}])
                  (when (empty? entries) [{:reason "manifest-without-modules"}])
                  (for [[a b] (map vector entries (rest entries)) :when (same-module? a b)]
                    {:reason "module-repeated" :module (book-check/module-location-text a)})
                  (for [{:keys [state repository path revision] :as entry} entries
                        :let [valid-location? (book-check/valid-location? repository path)
                              copy (when (and valid-location? (not= state :removed))
                                     (projection-value (constantly nil) #(proposal-copy-file directory entry)))]
                        fault (concat
                               (when-not valid-location? [{:reason "module-location-invalid"}])
                               (when (and valid-location? (not= state :removed) (not copy))
                                 [{:reason "copy-missing"}])
                               (when (and (= state :new) copy (str/blank? (slurp (str copy) :encoding "UTF-8")))
                                 [{:reason "new-module-empty"}])
                               (when (and revision (not (and (string? revision) (re-matches #"[a-f0-9]{40}" revision))))
                                 [{:reason "revision-invalid"}]))]
                    (assoc fault :module (book-check/module-location-text entry))))]
      (vec faults))
    (catch clojure.lang.ExceptionInfo e [{:reason "manifest-invalid" :detail (ex-message e)}])
    (catch java.io.IOException e [{:reason "manifest-invalid" :detail (ex-message e)}])))
