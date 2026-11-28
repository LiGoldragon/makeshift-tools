#!/usr/bin/env bb
;; Build a book page from its Markdown source.
;;
;; usage: bb book-build.clj SOURCE.md|DIRECTORY OUT.html [--code book-code.html] [--figures DIR] [--ethos-zero REF] [--ethos-zero-real REF]
;;
;; The CLI also publishes ordinary Markdown, preserving its own headings, tables,
;; lists and code fences. The structured source is a book in the to-the-living form: a title, a
;; Crystallization heading, proposals (### Proposal N: title), File:
;; lines, fenced text as panels signed in the margin, fenced code highlighted by tree-sitter as code
;; blocks, and numbered rulings. A recognised drawing is never drawn by the
;; builder: the n-th diagram is shown as fig-n.svg from the
;; --figures directory, its colours replaced by the page theme's (ink the page
;; text colour, fills the page surface) and its ids made its own. Every Mermaid fence requires its ordered figure file,
;; wherever it sits (a module view's text among them); every Mermaid fence is drawn and
;; takes its number. Missing or invalid illustrations retain their source.
;; Unused figure files
;; are reported. A failure to
;; read or write a file is also an error (stderr line, exit 1). A paragraph opening with
;; **Destroy** or **Archive** wraps the deleted module that follows, shown
;; whole, in a record panel under the red margin with that mark. A ::: move
;; container shows its passage once under the third colour's margin; an edit made
;; on its way is marked in place, [-removed words-] and [+added words+], shown as a
;; replaced line's changed words are, in the move's shade. A ::: description
;; container is a module's description, shown as a labelled block at the head
;; of its module view or proposal: as it stands, or changed, its removed and
;; added text each marking its own changed words. An author's comment stays in
;; the source. Each alternative is its own proposal. The first line may be a
;; Presentation datom, Presentation.{ Name.Revision Kind }, Kind being Proposal
;; (the default when absent), Review or Account: a Review shows its added and
;; removed lines under the double margin of a landed change. A paragraph opening "Created by" under the
;; title is the subtitle, shown as written. Proposals one after another into the same
;; modules share one heading and one sheet. A titled page that carries
;; a change mark opens with the key to its colours. A ::: shown excerpt of a
;; Markdown or plain-text module is prose that wraps; of any other, code. A
;; #### Proposal heading inside a module view is a proposal in place: its heading,
;; comment and added lines stand inside the module's sheet where they land, as
;; book-check reads them. The page code (book-code.html) is
;; appended whole. ethos-zero (the one --ethos-zero-real names, else the pinned
;; main) only decides how an unlabelled module-view fence and an Ethos file are
;; tagged; its refusal never stops a build. --ethos-zero names the one that reads
;; proposed code (a flake
;; reference such as github:LiGoldragon/ethos-zero/ethos-proposals carrying
;; proposed syntax, a store path, or a binary), else the pinned main.
(ns book-build
  (:require [clojure.string :as str]
            [clojure.edn]
            [clj-yaml.core :as yaml]
            [babashka.fs :as fs]))

(def box-font "IBM Plex Sans Condensed, Arial Narrow, system-ui, sans-serif")
(def label-font "JetBrains Mono, ui-monospace, DejaVu Sans Mono, monospace")
(def langs {"js" "javascript"})
(def script-dir (str (fs/parent (fs/absolutize *file*))))
;; The checker's reading of a source's in-place proposals is the builder's too.
(load-file (str (fs/path script-dir "book-check.clj")))
;; A proposal directory is read into a source by book-proposal.
(load-file (str (fs/path script-dir "book-proposal.clj")))

;; ------------------------------------------------------------- text helpers

(def ^:private ws "(?U)[\\s\\x1c-\\x1f]")
(def ^:private ws-left (re-pattern (str "^" ws "+")))
(def ^:private ws-right (re-pattern (str ws "+$")))

(defn rstrip [s] (str/replace s ws-right ""))
(defn strip-left [s] (str/replace s ws-left ""))
(defn strip [s] (-> s (str/replace ws-left "") rstrip))
(defn blank? [s] (= "" (strip s)))

(defn cp-count [^String s] (.codePointCount s 0 (.length s)))

(defn esc [s]
  (-> s (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")))

(defn esc-attr [s]
  (-> (esc s) (str/replace "\"" "&quot;") (str/replace "'" "&#x27;")))

(defn num [x]
  (let [x (/ (Math/rint (* 100 (double x))) 100)]
    (if (== x (Math/floor x)) (str (long x)) (str x))))

(declare module-anchor)

(def ^:dynamic *inline-moved-state*
  "The shade an inline moved mark takes: proposed or landed, that of the proposal it stands in."
  "proposed")

(def ^:private inline-moved-mark-re #"\[\[moved to: ([^\[\]]+)\]\]")

(defn inline
  "Escape text; render proposal marks, `code`, links and **bold**. Proposal
  marks are [+added+], [-removed-], and [~moved from <module>: text~]; a
  mark may hold a code span, which stands in it as one word. `[[moved to:
  repo › path]]` is the small \"Moved to\" block, inline in the line."
  [text]
  (let [spans (mapv second (re-seq #"`([^`]+)`" text))
        counter (volatile! -1)
        ;; each code span is held apart as a placeholder while the marks are read
        held (str/replace text #"`([^`]+)`" (fn [_] (str "\uE000" (vswap! counter inc) "\uE001")))]
    (-> (esc held)
        ;; the url is escaped by esc; the pattern excludes quotes, so it stays inside href
        (str/replace #"\[([^\]]+)\]\((https?://[^\s)\"'\uE000]+)\)"
                     (fn [[_ label url]] (str "<a href=\"" url "\">" label "</a>")))
        (str/replace inline-moved-mark-re
                     (fn [[_ location]]
                       (str "<span class=\"move move-" *inline-moved-state* " move-placeholder move-inline\">Moved to "
                            "<a href=\"#" (module-anchor location) "\">" location "</a></span>")))
        (str/replace #"\*\*(?=\S)(.+?)(?<=\S)\*\*" "<strong>$1</strong>")
        (str/replace #"(?<!\*)\*(?=\S)([^*]+?)(?<=\S)\*(?!\*)" "<em>$1</em>")
        (str/replace #"\[~moved from ([^:\]]+):\s*(.+?)~\]"
                     "<span class=\"moved\"><span class=\"moved-origin\">from $1:</span> $2</span>")
        (str/replace #"\[-(.+?)-\]" "<del>$1</del>")
        (str/replace #"\[\+(.+?)\+\]" "<ins>$1</ins>")
        (str/replace #"\uE000(\d+)\uE001"
                     (fn [[_ i]] (str "<code>" (esc (spans (parse-long i))) "</code>"))))))

(defn join-lines [lines]
  (str/join " " (keep #(let [t (strip %)] (when (not= "" t) t)) lines)))

;; ------------------------------------------------------------ graph figures
;;
;; Any box-and-arrow sketch is read cell by cell into an EDN graph,
;;   {:nodes [{:id "n1" :label "his comment"} ...]
;;    :edges [{:from "n1" :to "n2" :verb "rules a line"} ...]}
;; a node may also carry :note (free text beside its box) or :bare true (an
;; unboxed text that a line starts or ends at). A ```figure fence may give the
;; graph directly as EDN. The graph is only read, to tell a
;; diagram from code; the build never draws it. A diagram's figure is the
;; illustrator's fig-N.svg.

(def ^:private box-drawing
  (merge (zipmap (map str "┌┐└┘├┤┬┴┼╭╮╰╯") (repeat "+"))
         {"─" "-" "│" "|" "▼" "v" "▲" "^" "▶" ">" "◀" "<" "►" ">" "◄" "<"}))

(defn char-grid
  "Lines as rows of code points; box-drawing glyphs read as their ASCII."
  [lines]
  (mapv #(mapv (fn [ch] (box-drawing ch ch)) (re-seq #"(?s)." (rstrip %))) lines))

(defn at [g r c] (or (get-in g [r c]) " "))

(def ^:private edge-chars #{"-" "+" "v" "^"})

(defn- box-at
  "The box whose top-left corner is at r c, or nil."
  [g r c]
  (when (and (= "+" (at g r c)) (#{"|" "+"} (at g (inc r) c)))
    (some (fn [c2]
            (when (and (= "+" (at g r c2)) (#{"|" "+"} (at g (inc r) c2))
                       (not= "+" (at g (inc r) c) (at g (inc r) c2)))
              (loop [r2 (+ r 2)]
                (let [a (at g r2 c) b (at g r2 c2)]
                  (cond
                    (and (= "+" a) (= "+" b) (every? #(edge-chars (at g r2 %)) (range c (inc c2))))
                    {:r0 r :c0 c :r1 r2 :c1 c2}
                    (and (#{"|" "+"} a) (#{"|" "+"} b)) (recur (inc r2))
                    :else nil)))))
          (take-while #(edge-chars (at g r %)) (range (inc c) (count (get g r)))))))

(defn- find-boxes [g]
  (reduce (fn [boxes [r c]]
            (if (some #(and (<= (:r0 %) r (:r1 %)) (<= (:c0 %) c (:c1 %))) boxes)
              boxes
              (if-let [b (box-at g r c)] (conj boxes b) boxes)))
          [] (for [r (range (count g)) c (range (count (g r)))] [r c])))

(defn- box-text [g {:keys [r0 c0 r1 c1]}]
  (->> (range (inc r0) r1)
       (map (fn [r] (strip (apply str (map #(at g r %) (range (inc c0) c1))))))
       (remove #(= "" %))
       (str/join "\n")))

(defn- owned-cells
  "Cell -> box index; an arrowhead in a box border stays a connector."
  [g boxes]
  (into {}
        (for [[i {:keys [r0 c0 r1 c1]}] (map-indexed vector boxes)
              r (range r0 (inc r1)) c (range c0 (inc c1))
              :let [ch (at g r c)]
              :when (not (or (and (= r r0) (< c0 c c1) (= ch "v"))
                             (and (= r r1) (< c0 c c1) (= ch "^"))
                             (and (= c c0) (< r0 r r1) (= ch ">"))
                             (and (= c c1) (< r0 r r1) (= ch "<"))))]
          [[r c] i])))

(defn- letter? [s] (boolean (re-matches #"(?U)[\p{L}\p{N}]" s)))

(def ^:private horizontal #{"-" "+" "<" ">"})

(defn- conn-char
  "The connector at r c, or nil. A dash ending its run over or under a
  vertical line is a corner."
  [g owned r c]
  (when-not (owned [r c])
    (let [ch (at g r c) l (at g r (dec c)) rt (at g r (inc c))
          side? #(or (horizontal (at g r %)) (owned [r %]))]
      (case ch
        ("|" "+") ch
        "-" (when (or (horizontal l) (horizontal rt) (owned [r (dec c)]) (owned [r (inc c)]))
              (if (and (not (and (horizontal l) (horizontal rt)))
                       (not (and (side? (dec c)) (side? (inc c))))
                       (or (#{"|" "v" "^"} (at g (dec r) c)) (#{"|" "v" "^"} (at g (inc r) c))))
                "+" "-"))
        ("v" "^" "\\" "/") (when-not (or (letter? l) (letter? rt)) ch)
        "<" (when (= "-" rt) ch)
        ">" (when (= "-" l) ch)
        nil))))

(def ^:private dirs
  {"|" [[-1 0] [1 0]] "-" [[0 -1] [0 1]] "+" [[-1 0] [1 0] [0 -1] [0 1]]
   "v" [[-1 0] [1 0]] "^" [[-1 0] [1 0]] ">" [[0 -1] [0 1]] "<" [[0 -1] [0 1]]
   "\\" [[-1 -1] [1 1]] "/" [[-1 1] [1 -1]]})

(def ^:private points {"v" [1 0] "^" [-1 0] ">" [0 1] "<" [0 -1]})

(defn- step [[r c] [dr dc] k] [(+ r (* k dr)) (+ c (* k dc))])
(defn- neg [[dr dc]] [(- dr) (- dc)])
(defn- diag? [[dr dc]] (and (not= 0 dr) (not= 0 dc)))
(defn- has? [ch d] (some #(= d %) (dirs ch)))

(defn- metric [[r1 c1] [r2 c2]]
  (let [dr (* 2 (- r1 r2)) dc (- c1 c2)] (+ (* dr dr) (* dc dc))))

(defn- min-metric [as bs]
  (reduce min Long/MAX_VALUE (for [a as b bs] (metric a b))))

(defn- label-blocks
  "Runs of text outside boxes and connectors, two spaces apart, gathered
  into blocks of runs starting in one column on consecutive rows."
  [g owned conn]
  (let [text? (fn [r c] (and (not (owned [r c])) (not (conn [r c])) (not= " " (at g r c))))
        runs (for [r (range (count g))
                   run (loop [c 0 runs [] cur nil]
                         (if (>= c (count (g r)))
                           (cond-> runs cur (conj cur))
                           (cond
                             (text? r c) (recur (inc c) runs (if cur (assoc cur 1 c) [c c]))
                             (and cur (= " " (at g r c)) (text? r (inc c)) (not (conn [r c])))
                             (recur (inc c) runs cur)
                             :else (recur (inc c) (cond-> runs cur (conj cur)) nil))))]
               {:r r :c0 (first run) :c1 (second run)
                :text (apply str (map #(at g r %) (range (first run) (inc (second run)))))})]
    (mapv (fn [rs] {:runs rs
                    :text (str/join "\n" (map :text rs))
                    :cells (set (for [{:keys [r c0 c1]} rs c (range c0 (inc c1))] [r c]))})
          (reduce (fn [blocks run]
                    (if-let [k (first (keep-indexed
                                       (fn [k rs]
                                         (let [p (peek rs)]
                                           (when (and (= (:r p) (dec (:r run)))
                                                      (<= (Math/abs (- (:c0 p) (:c0 run))) 1))
                                             k)))
                                       blocks))]
                      (update blocks k conj run)
                      (conj blocks [run])))
                  [] runs))))

(defn ascii-graph
  "The EDN graph of an ASCII sketch; nil when it holds no box, nests a box,
  or has a line joining no two nodes."
  [lines]
  (let [g (char-grid lines)
        boxes (find-boxes g)]
    (when (seq boxes)
      (let [owned (owned-cells g boxes)
            conn (into {} (for [r (range (count g)) c (range (count (g r)))
                                :let [ch (conn-char g owned r c)] :when ch]
                            [[r c] ch]))
            blocks (label-blocks g owned conn)
            block-of (into {} (for [[i b] (map-indexed vector blocks) p (:cells b)] [p i]))
            ;; links, attachments to boxes, and loose ends of every connector
            scan (for [[p ch] conn d (dirs ch)
                       :let [q (step p d 1)]]
                   (cond
                     (owned q) [:attach p {:node [:box (owned q)] :cell p :arrow? (= d (points ch))}]
                     (and (conn q) (or (has? (conn q) (neg d)) (diag? d))) [:link p q]
                     (conn q) nil
                     :else
                     (let [far (when (#{"|" "v" "^" "\\" "/"} ch)
                                 (some (fn [k]
                                         (let [s (step p d k)]
                                           (cond
                                             (owned s) [:attach p {:node [:box (owned s)] :cell p
                                                                   :arrow? (= d (points ch))}]
                                             (and (conn s) (has? (conn s) (neg d))) [:link p s]
                                             :else nil)))
                                       [2 3]))]
                       (or far
                           (let [b (when-not (or (diag? d) (= ch "+"))
                                     (some #(block-of (step p d %)) [1 2]))]
                             (if b
                               [:attach p {:node [:text b] :cell p :arrow? (= d (points ch))}]
                               [:loose p d]))))))
            scan (remove nil? scan)
            adj (reduce (fn [m [kind p q]]
                          (if (= kind :link) (-> m (update p (fnil conj #{}) q) (update q (fnil conj #{}) p)) m))
                        {} scan)
            comp-of (reduce (fn [m p]
                              (if (m p)
                                m
                                (loop [m (assoc m p p) todo [p]]
                                  (if-let [x (peek todo)]
                                    (let [nx (remove m (adj x))]
                                      (recur (reduce #(assoc %1 %2 p) m nx) (into (pop todo) nx)))
                                    m))))
                            {} (sort (keys conn)))
            attaches (group-by (comp comp-of :cell) (keep (fn [[k _ a]] (when (= k :attach) a)) scan))
            loose (group-by (comp comp-of second) (filter #(= :loose (first %)) scan))
            cells-of (group-by comp-of (keys conn))
            targeted? (fn [k] (some :arrow? (attaches k)))
            ;; a line that starts at a box and stops short of any joins the
            ;; nearest arrowed line it runs toward
            merged (reduce
                    (fn [m k]
                      (if (or (targeted? k) (empty? (attaches k)) (< 1 (count (distinct (map :node (attaches k))))))
                        m
                        (let [ends (loose k)
                              cands (for [[_ p d] ends
                                          j (keys cells-of) :when (and (not= j k) (targeted? j))
                                          q (cells-of j)
                                          :let [[dr dc] (map - q p)]
                                          :when (and (>= (* dr (first d)) 0) (>= (* dc (second d)) 0))]
                                      [(metric p q) j])]
                          (if (seq cands) (assoc m k (second (apply min-key first cands))) m))))
                    {} (keys cells-of))
            root (fn [k] (get merged k k))
            comps (group-by root (keys cells-of))
            text-nodes (set (keep (fn [[k _ a]] (when (and (= k :attach) (= :text (first (:node a))))
                                                  (second (:node a))))
                                  scan))
            edges-of
            (into {}
                  (for [[k ks] comps
                        :let [ats (mapcat attaches ks)
                              tg (distinct (map :node (filter :arrow? ats)))
                              src (remove (set tg) (distinct (map :node ats)))
                              [src tg] (if (seq tg)
                                         [src tg]
                                         (let [ordered (distinct (map :node (sort-by :cell ats)))]
                                           [(take 1 ordered) (rest ordered)]))
                              cells-for (fn [n] (set (map :cell (filter #(= n (:node %)) ats))))]
                        :when (and (seq tg) (seq src))]
                    [k (vec (for [s src t tg]
                              {:from s :to t
                               :keys (into (if (< 1 (count src)) (cells-for s) #{})
                                           (when (< 1 (count tg)) (cells-for t)))}))]))
            conn-cells (keys conn)
            near? (fn near?
                    ([b] (near? b conn-cells))
                    ([b cells] (some (fn [[r c]] (some (fn [[r2 c2]] (and (<= (Math/abs (- r r2)) 1)
                                                                          (<= (Math/abs (- c c2)) 3)))
                                                       cells))
                                     (:cells b))))
            labels (for [[i b] (map-indexed vector blocks) :when (not (text-nodes i))] [i b])
            ;; a verb is on the line just left of it, else its nearest line,
            ;; or on every line it touches when those lines join at one node
            verb-blocks (for [[i b] labels
                              :when (near? b)
                              :let [left (some (fn [{:keys [r c0]}]
                                                 (some #(when (conn [r %]) [r %]) [(dec c0) (- c0 2)]))
                                               (:runs b))
                                    k (root (comp-of (or left (apply min-key #(min-metric (:cells b) [%]) conn-cells))))
                                    touching (distinct (filter edges-of (map (comp root comp-of) (filter #(near? b [%]) conn-cells))))
                                    es (mapcat edges-of touching)
                                    meet? (and (< 1 (count touching)) (apply = (map :to es)))]
                              k (if meet? touching (when (edges-of k) [k]))]
                          [k i (cond-> b left (assoc :left left))])
            note-blocks (remove (set (map second verb-blocks)) (map first labels))
            ;; verbs: one label on a line is the verb of all its edges
            verbs (reduce
                   (fn [m [k bs]]
                     (let [es (edges-of k)]
                       (if (or (= 1 (count es)) (= 1 (count bs)))
                         (reduce (fn [m e] (assoc m [k e] (str/join " " (map #(str/replace (:text (nth % 2)) "\n" " ") bs))))
                                 m es)
                         (reduce (fn [m [_ _ b]]
                                   (let [e (apply min-key #(min-metric (if-let [l (:left b)] [l] (:cells b)) (:keys %)) es)
                                         t (str/replace (:text b) "\n" " ")]
                                     (update m [k e] #(if % (str % " " t) t))))
                                 m (sort-by (fn [[_ _ b]] (first (sort (:cells b)))) bs)))))
                   {} (group-by first verb-blocks))
            node-keys (concat (map #(vector :box %) (range (count boxes)))
                              (map #(vector :text %) (sort text-nodes)))
            pos (fn [[kind i]] (if (= kind :box)
                                 [(:r0 (boxes i)) (:c0 (boxes i))]
                                 (first (sort (:cells (blocks i))))))
            node-keys (sort-by pos node-keys)
            ids (zipmap node-keys (map #(str "n" (inc %)) (range)))
            box-cells (fn [i] (let [{:keys [r0 c0 r1 c1]} (boxes i)]
                                (for [r [r0 r1] c (range c0 (inc c1))] [r c])))
            notes (group-by (fn [i] (apply min-key
                                           #(min-metric (:cells (blocks i)) (box-cells %))
                                           (range (count boxes))))
                            note-blocks)
            ;; a note standing wholly above its box's top row titles the box
            above? (fn [bi i] (< (apply max (map first (:cells (blocks i)))) (:r0 (boxes bi))))]
        ;; a sketch read only in part is not drawn: a box inside a box, or
        ;; a line that joins no two nodes
        (when-not (or (some #(re-find #"[+|]-{3,}|-{3,}[+|]" (box-text g %)) boxes)
                      (some (fn [[k ks]] (and (not (edges-of k)) (< 1 (count (mapcat cells-of ks)))))
                            comps))
        ;; the arrowheads drawn: lines merged into one head are one arrow
        (with-meta
        {:nodes (vec (for [[kind i :as nk] node-keys]
                       (cond-> {:id (ids nk)
                                :label (if (= kind :box) (box-text g (boxes i)) (:text (blocks i)))}
                         (= kind :text) (assoc :bare true)
                         (and (= kind :box) (seq (filter #(above? i %) (notes i))))
                         (assoc :title (str/join "\n" (map #(:text (blocks %)) (sort-by #(pos [:text %]) (filter #(above? i %) (notes i))))))
                         (and (= kind :box) (seq (remove #(above? i %) (notes i))))
                         (assoc :note (str/join "\n" (map #(:text (blocks %)) (sort-by #(pos [:text %]) (remove #(above? i %) (notes i)))))))))
         :edges (vec (for [[k es] (sort-by key edges-of) e es
                           :let [v (verbs [k e])]]
                       (cond-> {:from (ids (:from e)) :to (ids (:to e))}
                         v (assoc :verb v))))}
         {:arrowheads (count (distinct (for [[k es] edges-of e es] [k (:to e)])))}))))))

(defn read-figure
  "A ```figure fence: an EDN graph, or an ASCII sketch."
  [lines]
  (let [src (str/join "\n" lines)
        g (if (str/starts-with? (strip src) "{")
            (clojure.edn/read-string src)
            (ascii-graph lines))
        ids (set (map :id (:nodes g)))]
    (when-not (seq (:nodes g))
      (throw (ex-info (str "figure has no node: " (pr-str src)) {})))
    (doseq [{:keys [from to]} (:edges g)]
      (when-not (and (ids from) (ids to))
        (throw (ex-info (str "figure edge names no node: " (pr-str [from to])) {}))))
    g))

(defn sanitize-svg
  "An illustrator's SVG made safe to inline: no script, foreignObject or
  event attribute, no external reference; scaled to the width of its container."
  [svg]
  (let [svg (-> svg
                (str/replace #"(?s)<\?xml.*?\?>|<!DOCTYPE.*?>|<!--.*?-->" "")
                (str/replace #"(?is)<script\b.*?</script\s*>|<script\b[^>]*/>" "")
                (str/replace #"(?is)<foreignObject\b.*?</foreignObject\s*>" "")
                (str/replace #"(?i)\s+on[a-z]+\s*=\s*(\"[^\"]*\"|'[^']*'|[^\s>]+)" "")
                (str/replace #"(?i)\s+(?:xlink:)?href\s*=\s*(\"(?!#)[^\"]*\"|'(?!#)[^']*')" "")
                (str/replace #"(?i)url\(\s*(['\"]?)(?!#)[^)]*\)" "none")
                (str/replace #"(?i)javascript:" "")
                strip)
        [_ tag] (re-find #"(?s)^(<svg\b[^>]*>)" svg)
        _ (when-not tag (throw (ex-info "illustration is not an svg" {})))
        attr (fn [a] (some-> (re-find (re-pattern (str "(?i)\\s" a "\\s*=\\s*\"([^\"]*)\"")) tag) second))
        vb (or (attr "viewBox")
               (let [w (attr "width") h (attr "height")]
                 (when (and w h (re-matches #"[\d.]+(px)?" w) (re-matches #"[\d.]+(px)?" h))
                   (str "0 0 " (str/replace w "px" "") " " (str/replace h "px" "")))))
        tag' (-> tag
                 (str/replace #"(?i)\s(width|height|style|viewBox)\s*=\s*(\"[^\"]*\"|'[^']*')" "")
                 (str/replace #"^<svg" (str "<svg viewBox=\"" vb "\" width=\"100%\" style=\"display:block;position:absolute;left:0;top:0;width:100%;height:100%\"")))]
    (str tag' (subs svg (count tag)))))

;; ------------------------------------------------------------ figure colours
;;
;; A figure's colours are the page's, whatever the illustrator wrote. Figures
;; are drawn for a white page, so what was drawn dark is ink and what was drawn
;; light is paper: every stroke and every dark fill becomes the page text colour
;; (--fg), every light fill the page surface (--chip), and both follow the
;; reader's light or dark theme. Text is ink unless it was drawn near white, to
;; sit on a dark fill. A shape painted nowhere, which SVG fills black, and
;; currentColor take the ink from the root. none, url() paints and context-*
;; are kept: they carry no colour of their own.

(def ^:private named-colours
  {"black" [0 0 0] "white" [255 255 255] "gray" [128 128 128] "grey" [128 128 128]
   "silver" [192 192 192] "dimgray" [105 105 105] "dimgrey" [105 105 105]
   "darkgray" [169 169 169] "darkgrey" [169 169 169] "lightgray" [211 211 211]
   "lightgrey" [211 211 211] "gainsboro" [220 220 220] "whitesmoke" [245 245 245]
   "snow" [255 250 250] "ivory" [255 255 240] "beige" [245 245 220] "linen" [250 240 230]
   "aliceblue" [240 248 255] "azure" [240 255 255] "honeydew" [240 255 240]
   "mintcream" [245 255 250] "ghostwhite" [248 248 255] "floralwhite" [255 250 240]
   "seashell" [255 245 238] "lavender" [230 230 250] "lightyellow" [255 255 224]
   "lightcyan" [224 255 255] "lightblue" [173 216 230] "lightgreen" [144 238 144]
   "pink" [255 192 203] "yellow" [255 255 0] "orange" [255 165 0] "gold" [255 215 0]
   "red" [255 0 0] "green" [0 128 0] "blue" [0 0 255] "navy" [0 0 128]
   "purple" [128 0 128] "teal" [0 128 128] "maroon" [128 0 0] "olive" [128 128 0]
   "steelblue" [70 130 180] "slategray" [112 128 144] "slategrey" [112 128 144]
   "darkslategray" [47 79 79] "darkslategrey" [47 79 79]})

(defn colour-rgb
  "A written CSS colour as [r g b], 0-255; nil when it is not one this reads."
  [s]
  (let [s (str/lower-case (strip s))
        hex #(Long/parseLong % 16)]
    (cond
      (re-matches #"#[0-9a-f]{3,4}" s) (mapv #(hex (str % %)) (take 3 (subs s 1)))
      (re-matches #"#[0-9a-f]{6}(?:[0-9a-f]{2})?" s) (mapv #(hex (apply str %)) (take 3 (partition 2 (subs s 1))))
      (re-matches #"rgba?\(.*\)" s)
      (let [ns (re-seq #"[\d.]+%?" s)]
        (when (<= 3 (count ns))
          (mapv #(if (str/ends-with? % "%") (* 2.55 (Double/parseDouble (subs % 0 (dec (count %))))) (Double/parseDouble %))
                (take 3 ns))))
      (re-matches #"hsla?\(.*\)" s)
      (let [[h sat l] (map #(Double/parseDouble (str/replace % "%" "")) (re-seq #"[\d.]+%?" s))
            sat (/ sat 100) l (/ l 100)
            c (* sat (- 1 (Math/abs (- (* 2 l) 1)))) x (* c (- 1 (Math/abs (- (mod (/ h 60) 2) 1)))) m (- l (/ c 2))
            [r g b] (case (int (mod (quot h 60) 6)) 0 [c x 0] 1 [x c 0] 2 [0 c x] 3 [0 x c] 4 [x 0 c] [c 0 x])]
        (mapv #(* 255 (+ % m)) [r g b]))
      :else (named-colours s))))

(defn lightness
  "The perceived lightness of [r g b], CIE L* from 0 (black) to 100 (white)."
  [rgb]
  (let [lin #(let [c (/ % 255.0)] (if (<= c 0.04045) (/ c 12.92) (Math/pow (/ (+ c 0.055) 1.055) 2.4)))
        [r g b] (map lin rgb)
        y (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))]
    (if (<= y (/ 216 24389.0)) (* y (/ 24389 27.0)) (- (* 116 (Math/cbrt y)) 16))))

(def figure-ink "var(--fg)")
(def figure-paper "var(--chip)")

(def ^:private paint-props
  #{"fill" "stroke" "color" "stop-color" "flood-color" "lighting-color" "background-color" "background"})

(defn themed-paint
  "The page colour a painted property takes, or nil to keep a value that carries
  no colour (none, transparent, currentColor, url(), context-*, inherit, var())."
  [prop value text?]
  (let [v (str/lower-case (strip (or value "")))]
    (when-not (or (#{"" "none" "transparent" "currentcolor" "inherit" "initial" "unset"
                     "context-stroke" "context-fill"} v)
                  (str/starts-with? v "url(") (str/starts-with? v "var("))
      (if (#{"stroke" "color"} prop)
        figure-ink
        (let [l (some-> (colour-rgb v) lightness)]
          (if (and l (>= l (if text? 85 50))) figure-paper figure-ink))))))

(defn- themed-declarations
  "CSS declarations whose painted properties take the page's colours."
  [css text?]
  (str/replace css #"(?i)(?<![\w-])(fill|stroke|color|stop-color|flood-color|lighting-color|background-color|background)(\s*:\s*)([^;}\"']+?)(\s*!important)?(?=\s*(?:;|}|$))"
               (fn [[whole prop sep v imp]]
                 (if-let [t (themed-paint (str/lower-case prop) v text?)] (str prop sep t imp) whole))))

(def ^:private text-tags #{"text" "tspan" "textpath"})

(defn theme-svg
  "An SVG whose every colour is the page's: ink the page text colour, fills the
  page surface, both following the reader's theme (see figure colours above)."
  [svg]
  (let [root? (volatile! true)
        attr-re #"(?i)\s(fill|stroke|color|stop-color|flood-color|lighting-color)\s*=\s*(?:\"([^\"]*)\"|'([^']*)')"
        style-re #"(?i)\sstyle\s*=\s*(?:\"([^\"]*)\"|'([^']*)')"]
    (-> svg
        (str/replace #"(?is)(<style\b[^>]*>)(.*?)(</style\s*>)"
                     (fn [[_ open css close]]
                       (str open
                            (str/replace css #"([^{}]*)\{([^{}]*)\}"
                                         (fn [[_ sel decls]]
                                           (str sel "{" (themed-declarations decls (boolean (re-find #"(?i)\btext|tspan|label" sel))) "}")))
                            close)))
        (str/replace #"<([A-Za-z][\w:.-]*)(\s[^<>]*?)?(\s*/?)>"
                     (fn [[_ tag attrs end]]
                       (let [attrs (or attrs "")
                             text? (contains? text-tags (str/lower-case tag))
                             root (and @root? (= "svg" (str/lower-case tag)))
                             _ (when root (vreset! root? false))
                             painted (for [[_ prop v1 v2] (re-seq attr-re attrs)
                                           :let [prop (str/lower-case prop)
                                                 t (themed-paint prop (or v1 v2) text?)]
                                           :when t]
                                       [prop t])
                             [_ s1 s2] (re-find style-re attrs)
                             style (some-> (or s1 s2) (themed-declarations text?))
                             own-fill? (re-find #"(?i)\sfill\s*=" attrs)
                             written (set (map first painted))
                             decls (concat (when root
                                             (remove #(written (first %))
                                                     (cond-> [["color" figure-ink]] (not own-fill?) (conj ["fill" figure-ink]))))
                                           painted)
                             new-style (str/join ";" (remove str/blank? (concat (map (fn [[p t]] (str p ":" t)) decls) [style])))
                             kept (-> attrs
                                      (str/replace attr-re (fn [[whole prop v1 v2]]
                                                             (if (themed-paint (str/lower-case prop) (or v1 v2) text?) "" whole)))
                                      (str/replace style-re ""))]
                         (str "<" tag kept
                              (when-not (str/blank? new-style) (str " style=\"" (str/replace new-style "\"" "'") "\""))
                              end ">")))))))

(defn scope-svg-ids
  "An SVG whose ids, and its references to them, carry a prefix, so two figures
  on one page never share a marker."
  [prefix svg]
  (let [ids (set (map second (re-seq #"\sid\s*=\s*\"([^\"]+)\"" svg)))]
    (if (empty? ids)
      svg
      (-> svg
          (str/replace #"(\sid\s*=\s*\")([^\"]+)\"" (fn [[_ pre id]] (str pre prefix id "\"")))
          (str/replace #"url\(\s*#([^)\s]+)\s*\)" (fn [[whole id]] (if (ids id) (str "url(#" prefix id ")") whole)))
          (str/replace #"((?:xlink:)?href\s*=\s*\")#([^\"]+)\"" (fn [[whole pre id]] (if (ids id) (str pre "#" prefix id "\"") whole)))
          ;; a style sheet's selectors name the figure's elements by id (Mermaid's `#my-svg .node`)
          (str/replace #"(?is)(<style\b[^>]*>)(.*?)(</style\s*>)"
                       (fn [[_ open css close]]
                         (str open
                              (str/replace css #"([^{}]*)\{"
                                           (fn [[_ sel]]
                                             (str (str/replace sel #"#([\w-]+)" (fn [[whole id]] (if (ids id) (str "#" prefix id) whole))) "{")))
                              close)))))))

(defn illustration-el
  "The figure container of an illustrator's SVG, held to its aspect ratio by padding, which
  a grid row cannot collapse; its colours are the page's, and with a prefix its ids are its own."
  ([raw] (illustration-el raw nil))
  ([raw prefix]
  (let [svg (cond->> (theme-svg (sanitize-svg raw)) prefix (scope-svg-ids prefix))
        [w h] (map #(Double/parseDouble %) (take-last 2 (re-seq #"[\d.]+" (second (re-find #"viewBox=\"([^\"]*)\"" svg)))))]
    (str "<div class=\"figure\" style=\"position:relative;height:0;padding-bottom:" (num (* 100.0 (/ h w)))
         "%;overflow:hidden\">" svg "</div>"))))

(def ^:dynamic *source-path* nil)

(defn- data-figure-html [content-type alt-text bytes]
  (let [encoded (.encodeToString (java.util.Base64/getEncoder) bytes)]
    (str "<img class=\"data-figure\" style=\"display:block;max-width:100%;height:auto\" alt=\""
         (esc-attr alt-text) "\" src=\"data:" content-type ";base64," encoded "\">")))

(defn- proposal-png-html [{:keys [alt-text bytes]}]
  (data-figure-html "image/png" alt-text bytes))

(def ^:dynamic *proposal-image-html* proposal-png-html)
(def ^:dynamic *proposal-images* nil)
(def ^:dynamic *figures-dir* nil)

(def ^:dynamic *shared-figure-counter* nil)

(defn move-segments
  "A move body as runs, in order: [:passage lines] and [:added lines], an added
  line being `+` or `+ text` outside a code fence, its sign taken off. Blank
  lines between two added lines belong to the run; the rest stay with the passage."
  [body]
  (let [body (vec body)
        fence-open-re #"(?U)^(`{3,}|~{3,})(\w*(?: sketch)?)\s*$"
        added? (fn [l] (or (= l "+") (str/starts-with? l "+ ")))
        marks (loop [k 0 fence nil out []]
                (if (>= k (count body))
                  out
                  (let [l (body k)
                        fo (second (re-find fence-open-re l))]
                    (cond
                      fence (recur (inc k)
                                   (when-not (re-matches (re-pattern (str "^" (if (= \` (first fence)) "`" "~") "{" (count fence) ",}\\s*$")) l) fence)
                                   (conj out :passage))
                      fo (recur (inc k) fo (conj out :passage))
                      (added? l) (recur (inc k) nil (conj out :added))
                      :else (recur (inc k) nil (conj out :passage))))))]
    (loop [k 0 out []]
      (if (>= k (count body))
        out
        (let [m (marks k)
              end (loop [j k]
                    (cond
                      (and (< j (count body)) (= m (marks j))) (recur (inc j))
                      ;; a blank line (or lines) bridging two added lines stays inside the run
                      (and (= :added m)
                           (let [nb (first (filter #(not (blank? (body %))) (range j (count body))))]
                             (and nb (= :added (marks nb)) (every? #(blank? (body %)) (range j nb)))))
                      (recur (inc (first (filter #(not (blank? (body %))) (range j (count body))))))
                      :else j))
              lines (subvec body k end)]
          (recur end (conj out [m (if (= :added m)
                                    (mapv #(if (= % "+") "" (subs % (min 2 (count %)))) lines)
                                    lines)])))))))

(def ^:dynamic *move-context* false)

;; How a fence inside a module's text becomes a figure: :drawing renders an ASCII
;; drawing, :mermaid a Mermaid fence, whose drawing is required wherever it sits.
;; Every Mermaid fence is drawn and takes its number in source order.
(def ^:dynamic *figures* nil)

(defn diagram?
  "The lines are an ASCII diagram: a sketch that holds at least one edge."
  [lines]
  (boolean (seq (:edges (try (ascii-graph lines) (catch Exception _ nil))))))

(defn drawing?
  "The lines are an ASCII drawing: a diagram, or any box border or box-drawing glyph."
  [lines]
  (boolean (or (diagram? lines)
               (some #(re-find #"\+-{2,}\+|[\u2500-\u257f]" %) lines))))

(defn- bare-arrow-chain? [lines]
  (and (some #(re-matches #"\s*[v^▼▲]\s*" %) lines)
       (some #(re-find #"^\s*\|(?:\s|$)" %) lines)))

;; -------------------------------------------------------------- text fences

;; ------------------------------------------------------------------ tables

(defn table-sep?
  "A table's separator row: dashes between pipes, a colon marking alignment."
  [l]
  (boolean (and (str/includes? l "|")
                (re-matches #"(?U)\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*" l))))

(defn table-at?
  "Line i of ls opens a table: a row with pipes over a separator row."
  [ls i]
  (and (< (inc i) (count ls)) (str/includes? (ls i) "|") (table-sep? (ls (inc i)))))

(defn table-end
  "The index past the last row of the table opening at i."
  [ls i]
  (loop [j (+ i 2)] (if (and (< j (count ls)) (str/includes? (ls j) "|")) (recur (inc j)) j)))

(defn- cells [l]
  (let [t (strip l)
        t (if (str/starts-with? t "|") (subs t 1) t)
        t (if (and (str/ends-with? t "|") (not (str/ends-with? t "\\|"))) (subs t 0 (dec (count t))) t)]
    (mapv #(str/replace (strip %) "\\|" "|") (str/split t #"(?<!\\)\|" -1))))

(defn table-html [ls]
  (let [[head sep & rows] ls
        aligns (mapv #(let [c (strip %)]
                        (cond (and (str/starts-with? c ":") (str/ends-with? c ":")) "center"
                              (str/ends-with? c ":") "right"
                              :else nil))
                     (cells sep))
        row (fn [tag l]
              (str "<tr>" (apply str (map-indexed (fn [k c]
                                                     (str "<" tag (when-let [a (get aligns k)] (str " style=\"text-align:" a "\"")) ">"
                                                          (inline c) "</" tag ">"))
                                                   (cells l)))
                   "</tr>"))]
    (str "<table><thead>" (row "th" head) "</thead><tbody>" (apply str (map #(row "td" %) rows)) "</tbody></table>")))

(def ^:private bullet-re #"^(?:[-*] |\d+\. )")

(defn- markdown-fence [line]
  (when-let [[_ indent marker language] (re-matches #"^( {0,3})(`{3,}|~{3,})[ \t]*([^ \t`~]*(?: sketch)?)(?:[ \t]+.*)?" line)]
    {:indent (count indent) :marker marker :language language}))

(defn- markdown-fence-close? [{:keys [marker]} line]
  (boolean (re-matches (re-pattern (str "^ {0,3}" (first marker)
                                        "{" (count marker) ",}[ \t]*$"))
                       line)))

(defn split-chunk
  "A chunk's Markdown blocks. Module chunks can open with a front matter card;
  page chunks treat standalone --- as rules, after leading front matter has
  been read separately."
  ([content] (split-chunk content nil))
  ([content mode]
    (let [content (vec content)
          n (count content)
          rule? #(= "---" (rstrip (content %)))
          page? (= :page mode)
          block (fn [start end kind body]
                  (with-meta [kind body] {:lines (subvec content start (min end n))}))
          separator? #(and page? (rule? %))
          bullet? #(re-find (if page? #"^(?:[-*+] |\d+\. )" bullet-re) %)
          stop? (fn [j] (let [l (content j)]
                          (or (str/starts-with? l "#") (markdown-fence l)
                              (bullet? l) (separator? j) (table-at? content j))))]
      (loop [i 0 bodies []]
        (if (>= i n)
          bodies
          (let [l (content i)]
            (cond
              (and (not page?) (zero? i) (rule? i)
                   (some #(rule? %) (range 1 n)))
              (let [j (first (filter #(rule? %) (range 1 n)))]
                (recur (inc j) (conj bodies (block i (inc j) :fm (subvec content (inc i) j)))))

              (re-find #"^#{1,6} " l)
              (recur (inc i) (conj bodies (block i (inc i) :heading l)))

              (separator? i)
              (recur (inc i) (conj bodies (block i (inc i) :rule nil)))

              (markdown-fence l)
              (let [{:keys [language] :as fence} (markdown-fence l)
                    j (loop [j (inc i)]
                        (if (and (< j n) (not (markdown-fence-close? fence (content j))))
                          (recur (inc j)) j))]
                (recur (inc j) (conj bodies (block i (inc j) :code [language (subvec content (inc i) j)]))))

              (bullet? l)
              (let [j (loop [j (inc i)]
                        (if (and (< j n) (not (str/starts-with? (content j) "#"))
                                 (not (markdown-fence (content j)))
                                 (not (separator? j)) (not (table-at? content j)))
                          (recur (inc j)) j))
                    items (reduce (fn [items x]
                                    (if-let [bullet (bullet? x)]
                                      (conj items [(strip bullet) (subs x (count bullet))])
                                      (update-in items [(dec (count items)) 1] str " " (strip x))))
                                  [] (subvec content i j))]
                (recur j (conj bodies (block i j :list items))))

              (table-at? content i)
              (let [j (table-end content i)]
                (recur j (conj bodies (block i j :table (subvec content i j)))))

              :else
              (let [j (loop [j (inc i)]
                        (if (and (< j n) (not (stop? j))) (recur (inc j)) j))]
                (recur j (conj bodies (block i j :p (join-lines (subvec content i j)))))))))))))

(defn tokens
  "Words (letters, digits, _ and -), single punctuation marks, whitespace
  runs, `code` spans and inline moved marks, each one token; joined back with no
  separator they give the text."
  [s]
  (vec (re-seq #"\[\[moved to: [^\[\]]+\]\]|`[^`]*`|[\p{L}\p{N}_-]+|\s+|[^\s]" s)))

(defn word-diff
  "Longest-common-subsequence diff of two token vectors, as a vector of
  [:same|:del|:add token]; on a tie the removal comes first."
  [a b]
  (let [a (vec a) b (vec b)
        n (count a) m (count b)
        tbl (reduce
             (fn [t i]
               (reduce (fn [t j]
                         (assoc t [i j]
                                (if (= (a i) (b j))
                                  (inc (t [(inc i) (inc j)]))
                                  (max (t [(inc i) j]) (t [i (inc j)])))))
                       t (range (dec m) -1 -1)))
             (into {} (concat (for [j (range (inc m))] [[n j] 0])
                              (for [i (range (inc n))] [[i m] 0])))
             (range (dec n) -1 -1))]
    (loop [i 0 j 0 out []]
      (cond
        (and (< i n) (< j m) (= (a i) (b j))) (recur (inc i) (inc j) (conj out [:same (a i)]))
        (and (< i n) (or (= j m) (>= (tbl [(inc i) j]) (tbl [i (inc j)]))))
        (recur (inc i) j (conj out [:del (a i)]))
        (< j m) (recur i (inc j) (conj out [:add (b j)]))
        :else out))))

(defn- chunks
  "A word-diff as chunks: [:same tokens] or [:edit removed added]."
  [diff]
  (->> diff
       (partition-by #(if (= :same (first %)) :same :edit))
       (mapv (fn [grp]
               (if (= :same (ffirst grp))
                 [:same (mapv second grp)]
                 [:edit (mapv second (filter #(= :del (first %)) grp))
                  (mapv second (filter #(= :add (first %)) grp))])))))

(defn- joiner?
  "An unchanged run worth folding into its neighbours: only whitespace, or
  one punctuation mark."
  [toks]
  (let [t (str/join toks)]
    (boolean (or (re-matches #"\s+" t)
                 (and (= 1 (count toks)) (re-matches #"[^\p{L}\p{N}\s]" t))))))

(defn- fold-chunks
  "Fold a joiner lying between two edits into both sides, until none is left."
  [cs]
  (loop [cs cs out []]
    (cond
      (empty? cs) out
      (and (seq out) (>= (count cs) 2)
           (= :edit (first (peek out)))
           (= :same (first (first cs))) (joiner? (second (first cs)))
           (= :edit (first (second cs))))
      (let [[_ d1 a1] (peek out) [_ s] (first cs) [_ d2 a2] (second cs)]
        (recur (drop 2 cs)
               (conj (pop out) [:edit (-> d1 (into s) (into d2)) (-> a1 (into s) (into a2))])))
      :else (recur (rest cs) (conj out (first cs))))))

(defn marked
  "One text: unchanged tokens plain, removed in <del>, added in <ins>; spacing
  is kept as written, and a lone space or mark between two edits joins them."
  [old new fmt]
  (->> (word-diff (tokens old) (tokens new))
       chunks
       fold-chunks
       (map (fn [[kind x y]]
              (if (= kind :same)
                (fmt (str/join x))
                (str (when (seq x) (str "<del>" (fmt (str/join x)) "</del>"))
                     (when (seq y) (str "<ins>" (fmt (str/join y)) "</ins>"))))))
       str/join))

(defn replacement-html
  "A replaced passage is read once, under a margin of both colours, red beside green."
  [html]
  (str "<div class=\"replacement\">" html "</div>"))

(defn replacement-lines
  "A prose replacement: one passage, unchanged words once, the removed and the
  added words marked in place."
  [old new]
  (replacement-html (str "<p>" (marked old new inline) "</p>")))

(defn- description-box [{:keys [current added signed]}]
  (let [p #(str "<p>" % "</p>")
        side #(str "<div class=\"" %1 "\">" (p %2) "</div>")]
    (str "<section class=\"description\"><div class=\"description-label\">Description</div>"
         (if-not signed
           (p (inline current))
           (str "<div class=\"diff\">"
                (cond (and current added) (replacement-html (p (marked current added inline)))
                      added (side "add" (inline added))
                      :else (side "del" (inline current)))
                "</div>"))
         "</section>")))

(defn description-html
  "Render the description in its own box."
  [lines]
  (description-box (book-check/description-sides (vec lines))))

(defn- front-matter-card [rows]
  (str "<div class=\"fm\"><div class=\"fm-label\">Front matter</div><dl>" (apply str rows) "</dl></div>"))

(defn- front-matter-row [field value-html]
  (str "<dt>" (esc (str/capitalize (str/replace field "-" " "))) "</dt><dd>" value-html "</dd>"))

(defn- fm-card
  "Front matter lines as a small labelled card: no YAML syntax, one term per key."
  [lines]
  (let [value (fn [v]
                (let [v (strip v)]
                  (cond (= "[]" v) "none"
                        (and (str/starts-with? v "[") (str/ends-with? v "]"))
                        (str/join ", " (map strip (str/split (subs v 1 (dec (count v))) #",")))
                        :else v)))]
    (front-matter-card
     (for [l lines :when (not (blank? l))]
       (if-let [m (re-find #"^([A-Za-z][\w-]*):\s*(.*)$" l)]
         (front-matter-row (m 1) (inline (value (m 2))))
         (str "<dd>" (inline l) "</dd>"))))))

(defn- heading-html [l fmt]
  (let [[_ hashes t] (re-find #"^(#{1,6}) (.*)$" l)
        lvl (min 6 (+ 2 (count hashes)))]
    (str "<h" lvl ">" (fmt t) "</h" lvl ">")))

;; ------------------------------------------------------------- highlighting
;;
;; A code fence is highlighted at build time by tree-sitter: the CLI's HTML
;; output, one row per line, its capture classes prefixed ts-. Which grammar
;; serves which fence language is book-grammars.json: a grammar's source is a
;; directory or a flake reference realised once. A language with no grammar,
;; or a grammar that fails, is shown plain. Colour in a book is the sign of a
;; change and lives in the margin; the code's own text keeps its language's
;; colours, each side of a change highlighted whole as valid code.

(def book-grammars
  (cheshire.core/parse-string
   (slurp (or (System/getenv "BOOK_GRAMMARS")
              (str (fs/path script-dir "book-grammars.json"))))))

(defn- run [& args]
  (let [p (.start (ProcessBuilder. ^java.util.List (vec args)))
        _ (future (slurp (.getErrorStream p)))
        out (slurp (.getInputStream p) :encoding "UTF-8")]
    {:exit (.waitFor p) :out out}))

(defn- realise-grammar
  "A grammar source as a directory: itself, or the store path its flake reference builds."
  [source]
  (if (fs/directory? source)
    (str source)
    (let [{:keys [exit out]} (try (run "nix" "build" "--no-link" "--print-out-paths" source)
                                  (catch Exception _ {:exit 1}))
          store (some->> out str/split-lines (remove blank?) last strip)]
      (when (and (zero? exit) store (fs/directory? store)) store))))

(def ^:private ts-env
  "The tree-sitter config for this build: one parser directory holding a link
  per grammar that could be had; nil when tree-sitter is absent."
  (delay
    (when (fs/which "tree-sitter")
      (let [dir (fs/create-temp-dir {:prefix "book-grammars"})
            parsers (fs/path dir "parsers")
            ok (into {}
                     (for [[name {:strs [source scope]}] (book-grammars "grammars")
                           :let [d (realise-grammar source)]
                           :when d]
                       (do (fs/create-dirs parsers)
                           (fs/create-sym-link (fs/path parsers (str "tree-sitter-" name)) d)
                           [name scope])))
            cfg (str (fs/path dir "config.json"))]
        (spit cfg (cheshire.core/generate-string {"parser-directories" [(str parsers)]}))
        (.deleteOnExit (fs/file dir))
        {:config cfg :dir (str dir) :scopes ok}))))

(defn- sketch-base
  "The language a fence's info string names: `ethos sketch` is ethos, drawn as
  ethos and not checked by ethos-zero."
  [lang]
  (str/replace lang #" sketch$" ""))

(def ^:private warned (atom #{}))

(defn- ts-classes [html]
  (str/replace html #"<span class='([^']*)'>"
               (fn [[_ cs]] (str "<span class=\"" (str/join " " (map #(str "ts-" %) (str/split cs #"\s+"))) "\">"))))

(def ^:dynamic *highlight*
  "Whether code is highlighted; false shows every fence plain."
  true)

(def ^:private highlight-lines*
  (memoize
   (fn [lang lines]
     (let [grammar (get (book-grammars "languages") (sketch-base lang))
           {:keys [config dir scopes]} @ts-env
           scope (get scopes grammar)]
       (if-not scope
         (do (when (and grammar (not (@warned lang)))
               (swap! warned conj lang)
               (binding [*out* *err*] (println "book-build: no tree-sitter grammar for" lang "; shown plain")))
             nil)
         (let [f (str (fs/path dir (str "block-" (hash [lang lines]))))]
           (spit f (str (str/join "\n" lines) "\n") :encoding "UTF-8")
           (let [{:keys [exit out]} (run "tree-sitter" "highlight" "--config-path" config
                                         "--html" "--layout" "line-numbers" "--css-classes" "--scope" scope f)
                 rows (mapv second (re-seq #"(?s)<td class=line>(.*?)\n?</td></tr>" out))]
             (fs/delete-if-exists f)
             (when (and (zero? exit) (= (count rows) (count lines)))
               (mapv ts-classes rows)))))))))

(defn highlight-lines
  "The lines of a code text highlighted as HTML, one string per line; nil when
  highlighting is off, the language has no grammar here, or tree-sitter fails."
  [lang lines]
  (when *highlight* (highlight-lines* lang (vec lines))))

(defn- code-class [lang] (let [lang (sketch-base lang)] (get langs lang (if (= "" lang) "text" lang))))

(declare check-rendered-ethos! check-signed-ethos! guess-code-language)
(def ^:dynamic *validate-rendered-ethos* true)
(def ^:dynamic *changed-ethos-is-fragment*
  "Whether a changed Ethos fence claims no whole-file validity: true for a proposal directory,
  whose changed fence is a part of a module copy, and its types may be declared by another module."
  false)
(def ^:dynamic *rendered-ethos-reference* nil)

(defn code-html
  "A code fence: its lines highlighted in its language, plain when no grammar
  serves it. With a sign, the whole fence is added (+) or removed (-), and the
  sign is its margin alone."
  ([lang lines] (code-html lang lines nil))
  ([lang lines sign]
   (let [lines (vec lines)
         lang (if (= lang "") (or (guess-code-language lines) "text") lang)]
     (case sign
       "-" nil
       "+" (check-signed-ethos! lang lines)
       (check-rendered-ethos! lang lines))
     (str "<pre" (case sign "+" " class=\"code-add\"" "-" " class=\"code-del\"" "")
          "><code class=\"language-" (esc-attr (code-class lang)) "\">"
          (str/join "\n" (or (highlight-lines lang lines) (map esc lines)))
          "</code></pre>"))))

(defn- code-sign
  "A code change line as [kind content]: + added, - removed, two spaces kept."
  [l]
  (let [[k c] (cond (or (= l "+") (str/starts-with? l "+ ")) [:add (subs l (min 2 (count l)))]
                    (or (= l "-") (str/starts-with? l "- ")) [:del (subs l (min 2 (count l)))]
                    (str/starts-with? l "  ") [:ctx (subs l 2)]
                    :else [:ctx l])]
    [k (if (blank? c) "" c)]))

(defn paired-runs
  "Pair a removed run with its immediately following added run, in order.
  Unpaired lines retain their sign; there is no word-overlap threshold."
  [items removed added]
  (loop [items (seq items) out []]
    (if-not (seq items)
      out
      (let [[run more] (split-with #(= (ffirst items) (first %)) items)]
        (if (and (= removed (ffirst items)) (= added (ffirst more)))
          (let [[next-run tail] (split-with #(= added (first %)) more)
                old (mapv second run) new (mapv second next-run)]
            (recur tail
                   (into out (for [i (range (max (count old) (count new)))
                                   :let [a (get old i) b (get new i)]]
                               (cond (and a b) [:replace [a b]]
                                     a [removed a] :else [added b])))))
          (recur more (into out run)))))))

(defn highlighted-slice
  "Slice a highlighted line by source character offsets, keeping its capture
  spans balanced. Entities count as their source character, never as markup."
  [html start end]
  (loop [parts (re-seq #"<[^>]*>|&[^;]+;|[^<&]+" html) stack [] offset 0 out []]
    (if-let [part (first parts)]
      (cond
        (str/starts-with? part "</") (recur (rest parts) (pop stack) offset out)
        (str/starts-with? part "<") (recur (rest parts) (conj stack part) offset out)
        :else
        (let [entity? (str/starts-with? part "&")
              width (if entity? 1 (count part))
              a (max 0 (- start offset)) b (min width (- end offset))
              text (when (< a b) (if entity? part (subs part a b)))]
          (recur (rest parts) stack (+ offset width)
                 (cond-> out text (conj (str (str/join stack) text
                                             (apply str (repeat (count stack) "</span>"))))))))
      (str/join out))))

(defn marked-code
  "Word marks projected onto the two whole-side syntax highlights. Unchanged
  tokens use the new side; removed tokens keep the old side's captures."
  [old new old-html new-html]
  (loop [cs (fold-chunks (chunks (word-diff (tokens old) (tokens new)))) o 0 n 0 out []]
    (if-let [[kind x y] (first cs)]
      (let [a (count (str/join x)) b (if (= :same kind) a (count (str/join y)))]
        (recur (rest cs) (+ o a) (+ n b)
               (conj out (if (= :same kind)
                           (highlighted-slice new-html n (+ n b))
                           (str (when (pos? a) (str "<del>" (highlighted-slice old-html o (+ o a)) "</del>"))
                                (when (pos? b) (str "<ins>" (highlighted-slice new-html n (+ n b)) "</ins>")))))))
      (str/join out))))

(defn- code-diff-html
  [lang items]
  (let [lang (if (= lang "") (or (guess-code-language (mapv second items)) "text") lang)
        kinds (set (map first (remove #(and (= :ctx (first %)) (blank? (second %))) items)))]
    (cond
      (not (or (kinds :add) (kinds :del))) nil
      (= kinds #{:add}) (code-html lang (map second items) "+")
      (= kinds #{:del}) (code-html lang (map second items) "-")
      :else
      (let [side (fn [k] (mapv second (filter #(#{k :ctx} (first %)) items)))
            old (side :del) new (side :add)
            _ (check-signed-ethos! lang new)
            old-h (or (highlight-lines lang old) (mapv esc old))
            new-h (or (highlight-lines lang new) (mapv esc new))
            rows (loop [[[k [a b]] & more] (paired-runs items :del :add) o 0 n 0 out []]
                   (case k
                     nil out
                     :replace (recur more (inc o) (inc n)
                                     (conj out (str "<span class=\"ln ln-replace\">"
                                                    (marked-code a b (old-h o) (new-h n)) "\n</span>")))
                     :del (recur more (inc o) n (conj out (str "<span class=\"ln ln-del\">" (old-h o) "\n</span>")))
                     :add (recur more o (inc n) (conj out (str "<span class=\"ln ln-add\">" (new-h n) "\n</span>")))
                     (recur more (inc o) (inc n) (conj out (str "<span class=\"ln\">" (new-h n) "\n</span>")))))]
        (str "<pre class=\"code-diff\"><code class=\"language-" (esc-attr (code-class lang)) "\">"
             (apply str rows) "</code></pre>")))))

(defn signed-code-html
  "A code fence written as a change; nil when no line is signed. Wholly added
  or wholly removed, it is one fence with a green or red margin. Otherwise the
  module as it stands and as proposed are each highlighted whole, then the
  replaced lines print once, with token marks on their syntax highlights."
  [lang lines]
  (code-diff-html lang (mapv code-sign lines)))

;; Markdown is never shown in a code block: a fence labelled markdown or md, and
;; the markdown fence a module view of a .md module is written in, render as text.
(def fence-languages
  (cheshire.core/parse-string (slurp (str (fs/path script-dir "book-fence-languages.json")))))
(def markdown-languages (set (fence-languages "markdown")))
(def text-languages (set (fence-languages "text")))

(declare body-html)

(defn- markdown-chunks [lines]
  (loop [[line & more] lines chunk [] out [] fence nil]
    (cond
      (nil? line) (cond-> out (seq chunk) (conj chunk))
      fence (recur more (conj chunk line) out
                   (when-not (markdown-fence-close? fence line) fence))
      (blank? line) (recur more [] (cond-> out (seq chunk) (conj chunk)) nil)
      :else (recur more (conj chunk line) out (markdown-fence line)))))

(defn markdown-html
  "Markdown lines as rendered module text. Code fences stay code, except
  Markdown fences render as text and Mermaid fences become figures."
  [lines]
  (apply str
         (for [chunk (markdown-chunks lines)
               [kind body :as b] (split-chunk chunk)]
           (case kind
             :heading (let [[_ hashes t] (re-find #"^(#{1,6}) (.*)$" body)
                            lvl (min 6 (inc (count hashes)))]
                        (str "<h" lvl ">" (inline t) "</h" lvl ">"))
             :code (cond (markdown-languages (first body)) (markdown-html (second body))
                         (and *figures* (= "mermaid" (first body))) ((:mermaid *figures*) (second body))
                         :else (body-html b))
             (body-html b)))))

(defn body-html
  "One body of a chunk as formatted HTML."
  [[kind body]]
  (case kind
    :fm (fm-card body)
    :heading (heading-html body inline)
    :list (let [tag (if (re-find #"^\d" (ffirst body)) "ol" "ul")]
            (str "<" tag ">" (apply str (map (fn [[_ t]] (str "<li>" (inline t) "</li>")) body)) "</" tag ">"))
    :code (if (and *figures* (drawing? (second body)))
            ((:drawing *figures*) (second body))
            (code-html (first body) (second body)))
    :table (table-html body)
    :fig body
    :data-image body
    (str "<p>" (inline body) "</p>")))

(declare table-diff-html)

(defn paired-body
  "A removed and an added body of the same shape, printed once."
  [[kind-a a] [kind-b b]]
  (when (= kind-a kind-b)
    (case kind-a
      :p (replacement-lines a b)
      :list (let [tag (if (re-find #"^\d" (ffirst b)) "ol" "ul")]
              (replacement-html
               (str "<" tag ">"
                    (apply str (for [i (range (max (count a) (count b)))
                                     :let [old (second (get a i)) new (second (get b i))]]
                                 (str "<li>" (marked (or old "") (or new "") inline) "</li>")))
                    "</" tag ">")))
      :table (table-diff-html
              (concat [[:replace [(first a) (first b)]] [" " (second b)]]
                      (map #(vector "-" %) (drop 2 a))
                      (map #(vector "+" %) (drop 2 b))))
      :code (let [[old-lang old-lines] a [new-lang new-lines] b]
              ;; a changed Mermaid fence is two figures, each under its own margin
              (when (and (= old-lang new-lang) (not (drawing? old-lines))
                         (not (and *figures* (= "mermaid" new-lang))))
                (signed-code-html new-lang
                                  (concat (map #(str "- " %) old-lines)
                                          (map #(str "+ " %) new-lines)))))
      :heading (let [[_ ha ta] (re-find #"^(#{1,6}) (.*)$" a) [_ hb tb] (re-find #"^(#{1,6}) (.*)$" b)]
                 (when (= ha hb) (heading-html (str ha " " (marked ta tb inline)) identity)))
      nil)))

(defn panel [sign body]
  (let [body (if (and *figures* (= :code (first body)) (= "mermaid" (first (second body))))
               [:fig ((:mermaid *figures*) (second (second body)))]
               body)
        inner (binding [*validate-rendered-ethos* (and *validate-rendered-ethos* (not= sign "-"))]
                (body-html body))]
    (case (if (= :fig (first body)) (str "fig" sign) sign)
      ;; a figure keeps its own colours: only a surround marks it as added or removed
      "fig+" (str "<div class=\"figmark fig-add\">" inner "</div>")
      "fig-" (str "<div class=\"figmark fig-del\">" inner "</div>")
      ;; the sign is the margin; the text keeps the page's colour
      "+" (str "<div class=\"add\">" inner "</div>")
      "-" (str "<div class=\"del\">" inner "</div>")
      ;; a moved passage, shown once at its destination in its own colour
      "~" (str "<div class=\"moved\">" inner "</div>")
      (str "<div class=\"ctx\">" inner "</div>"))))

(defn change-panels
  "A removed run and the added run after it: bodies paired in order, each pair
  one marked text; the rest wholly removed or wholly added."
  [removed added]
  (let [ra (vec (split-chunk removed)) aa (vec (split-chunk added))]
    (apply str
           (for [i (range (max (count ra) (count aa)))
                 :let [r (get ra i) a (get aa i)]]
             (cond
               (and r a) (or (paired-body r a) (str (panel "-" r) (panel "+" a)))
               r (panel "-" r)
               :else (panel "+" a))))))

(defn- in-fence?
  "The chunk has an open code fence: a fence line without its closing one."
  [[_ content]]
  (odd? (count (filter #(re-find #"^```" %) content))))

(defn- prose-line?
  "A line of a paragraph's running text: not a heading, list item, table row,
  fence, rule or indented code; a module's hard wrap splits one paragraph over
  several such lines."
  [l]
  (boolean (and (not (blank? l)) (not (re-find #"^ {4}" l))
                (not (re-find #"^(?:#|[-*] |\d+\. |\||`{3}|~{3}|---\s*$)" (strip-left l))))))

(defn- continues?
  "In a change written line by line, the line goes on the chunk before it:
  that chunk holds an open code fence or front matter, both are list items or
  table rows, the line is the indented continuation of a list item, or both
  are running text of one paragraph."
  [[_ content :as lst] line]
  (let [l (peek content)
        bullet? #(boolean (re-find bullet-re %))
        row? #(str/starts-with? (strip-left %) "|")]
    (or (in-fence? lst)
        (and (= "---" (rstrip (first content)))
             (= 1 (count (filter #(= "---" (rstrip %)) content))))
        (and (bullet? l) (bullet? line))
        (and (bullet? (first content)) (re-find #"^ {2}\S" line))
        (and (row? l) (row? line))
        (and (prose-line? l) (prose-line? line) (not (bullet? (first content)))))))

(defn- sign-content
  "A change line's sign (\"+\", \"-\" or \" \" for context) and its content."
  [raw]
  (let [signed (and (#{\+ \- \~} (first raw))
                    (or (= 1 (count raw)) (= \space (nth raw 1))))]
    [(if signed (subs raw 0 1) " ")
     (cond signed (if (> (count raw) 2) (subs raw 2) "")
           (str/starts-with? raw "  ") (subs raw 2)
           :else raw)]))

(defn- code-fence-items
  "Change lines with each inner code fence whose lines carry more than one sign
  taken out as [:code lang lines]: its lines stay code, never markdown, each
  line keeping its sign for the line tint. A fence of one sign stays lines."
  [lines]
  (let [lines (vec lines) n (count lines)
        content #(second (sign-content (lines %)))]
    (loop [i 0 out []]
      (if (>= i n)
        out
        (let [{:keys [language] :as fence} (markdown-fence (content i))
              j (when fence (first (filter #(markdown-fence-close? fence (content %))
                                            (range (inc i) n))))]
          (if j
            (recur (inc j)
                   (if (< 1 (count (set (map #(first (sign-content (lines %))) (range i (inc j))))))
                     (conj out [:code language (subvec lines (inc i) j)])
                     (into out (subvec lines i (inc j)))))
            (recur (inc i) (conj out (lines i)))))))))

(defn- code-fence-html
  "An inner code fence of mixed signs: highlighted per side, signs in the gutter."
  [lang lines]
  (or (signed-code-html lang lines) (code-html lang lines)))

(defn- table-diff-html
  "A table written as a change: its rows are [sign content], the kept header and
  separator first, then kept, removed and added rows. Replaced rows print once
  with cell-wise word marks; unpaired rows retain their original sign."
  [rows]
  (let [old (mapv second (filter #(#{"-" " "} (first %)) rows))
        new (mapv second (filter #(#{"+" " "} (first %)) rows))
        rows (if (and (= "-" (ffirst rows))
                      (<= 2 (count old)) (<= 2 (count new))
                      (table-sep? (second old)) (table-sep? (second new)))
               (concat [[:replace [(first old) (first new)]] [" " (second new)]]
                       (map #(vector "-" %) (drop 2 old))
                       (map #(vector "+" %) (drop 2 new)))
               rows)
        [[head-sign head] [_ sep] & body] rows
        aligns (mapv #(let [c (strip %)]
                        (cond (and (str/starts-with? c ":") (str/ends-with? c ":")) "center"
                              (str/ends-with? c ":") "right"
                              :else nil))
                     (cells sep))
        row (fn [sign tag l]
              (str "<tr" (case sign "-" " class=\"row-del\"" "+" " class=\"row-add\"" :replace " class=\"row-replace\"" "") ">"
                   (apply str (map-indexed
                               (fn [k c]
                                 (str "<" tag (when-let [a (get aligns k)] (str " style=\"text-align:" a "\"")) ">"
                                      (if (= sign :replace)
                                        (marked (or (first c) "") (or (second c) "") inline)
                                        (inline c)) "</" tag ">"))
                               (if (= sign :replace)
                                 (let [[a b] (mapv cells l)]
                                   (mapv #(vector (get a %) (get b %)) (range (max (count a) (count b)))))
                                 (cells l))))
                   "</tr>"))]
    (str "<table><thead>" (row head-sign "th" head) "</thead><tbody>"
         (apply str (map (fn [[sign l]] (row sign "td" l)) (paired-runs body "-" "+"))) "</tbody></table>")))

(defn- table-diff-items
  "Change lines with each table whose rows carry more than one sign, header and
  separator among them, taken out as one [:tablediff rows]; a table of one sign
  stays lines."
  [items]
  (let [items (vec items) n (count items)
        row (fn [x] (when (string? x)
                      (let [[sg c] (sign-content x)]
                        (when (str/starts-with? (strip-left c) "|") [sg c]))))]
    (loop [i 0 out []]
      (if (>= i n)
        out
        (if-let [r0 (row (items i))]
          (let [j (loop [j i] (if (and (< j n) (row (items j))) (recur (inc j)) j))
                rows (mapv #(row (items %)) (range i j))]
            (if (and (>= (count rows) 3) (table-sep? (second (second rows)))
                     (< 1 (count (set (map first rows)))))
              (recur j (conj out [:tablediff rows]))
              (recur j (into out (subvec items i j)))))
          (recur (inc i) (conj out (items i))))))))

(defn text-panels
  "A fenced text block: sign-prefixed lines into stacked panels, and its
  nothing drawn. With per-line, as a change written outside a fence,
  consecutive lines of one sign are one paragraph only where they are its
  running text, and each removed paragraph pairs with the added paragraph
  after it, the whole removed text marked against the whole added text.
  A code fence inside whose lines carry different signs stays code."
  ([lines] (text-panels lines false))
  ([lines per-line] (text-panels lines per-line nil))
  ([lines per-line take-image]
  (let [chunks (reduce
                (fn [chunks raw]
                  (if (vector? raw)
                    (conj chunks raw)
                  (let [[sign content] (sign-content raw)
                        signed (not= " " sign)
                        sketch (if signed content raw)
                        lst (peek chunks)
                        image (when (and take-image (book-check/png-figure? (book-check/data-figure-line content)))
                                (take-image sign content))
                        joins? (and lst (= (first lst) sign)
                                    (or (not per-line) (continues? lst content)))]
                    (cond
                      image
                      (conj chunks [:proposal-png [sign image]])
                      (and lst (= (first lst) sign) (in-fence? lst)) (conj (pop chunks) (-> lst (update 1 conj content) (update 2 conj sketch)))
                      (blank? content) (conj chunks nil)
                      joins? (conj (pop chunks) (-> lst (update 1 conj content) (update 2 conj sketch)))
                      :else (conj chunks [sign [content] [sketch]])))))
                [] (table-diff-items (code-fence-items lines)))
        chunks (vec (remove nil? chunks))
        panels (StringBuilder.)
        run (fn [i sign] (count (take-while #(= sign (first %)) (subvec chunks i))))]
    (loop [i 0]
      (when (< i (count chunks))
        (let [[sign content] (chunks i)
              [nsign ncontent] (get chunks (inc i))]
          (cond
            (= :proposal-png sign)
            (let [[image-sign image] content]
              (.append panels (panel image-sign [:data-image (*proposal-image-html* image)]))
              (recur (inc i)))

            (= :tablediff sign)
            (do (.append panels (str "<div class=\"ctx\">" (table-diff-html content) "</div>")) (recur (inc i)))

            (= :code sign)
            (do (.append panels (apply code-fence-html (rest (chunks i)))) (recur (inc i)))

            (and per-line (= sign "-"))
            (let [nr (run i "-") na (run (+ i nr) "+")]
              (doseq [k (range (max nr na))]
                (.append panels (change-panels (if (< k nr) (second (chunks (+ i k))) [])
                                               (if (< k na) (second (chunks (+ i nr k))) []))))
              (recur (+ i nr na)))
            (and (= sign "-") (= nsign "+"))
            (do (.append panels (change-panels content ncontent)) (recur (+ i 2)))
            :else (do (doseq [body (split-chunk content)]
                        (.append panels (panel sign body)))
                      (recur (inc i)))))))
    (if (pos? (.length panels)) (str "<div class=\"diff\">" panels "</div>") ""))))

;; ------------------------------------------------------------------- blocks

(def list-item-re #"(?U)^\d+\. ")

(defn split-para
  "A numbered list may open mid-paragraph, after its group heading."
  [para]
  (let [para (vec para)
        k (first (keep-indexed (fn [k l] (when (and (pos? k) (re-find list-item-re l)
                                                    (not (re-find list-item-re (para 0))))
                                           k))
                               para))]
    (if k
      [[:para (subvec para 0 k)] [:para (subvec para k)]]
      [[:para para]])))

(defn diff-para?
  "A paragraph written as a change: every line opens with + or - and a space (or
  is that sign alone) or is an unchanged line opening with two spaces, and it
  adds a line, removes a front-matter rule, or opens on an unchanged line and
  removes one. A list item's indented continuation is not a change."
  [para]
  (let [signed (fn [l] (or (#{"+" "-" "~"} l) (re-find #"^[-+~] " l)))
        kept (fn [l] (str/starts-with? l "  "))]
    (boolean (and (seq para) (every? #(or (signed %) (kept %)) para)
                  (some signed para)
                  (or (some #(or (str/starts-with? % "+") (= "- ---" (rstrip %))) para)
                      (kept (first para)))))))

(declare flush-para signed-line?)

(defn flush-para
  "Outside a proposal, a paragraph written as a change is a text fence read line by line."
  [para]
  (let [para (vec para)]
    (cond
      (diff-para? para) [[:fence "text" para :per-line]]
      :else (split-para para))))

(defn- change-line?
  "A line of a change: signed, or unchanged and two spaces in."
  [l]
  (or (signed-line? l) (str/starts-with? l "  ")))

(defn proposal-para
  "Inside a proposal, a paragraph holding a signed line is a change, read line
  by line, every removed line red and every added line green; a head mark may
  open it. Other text remains readable alongside the change."
  [para proposal]
  (let [para (vec para)]
    (cond
      ;; unchanged lines alone are the module as it stands around the change
      (every? #(str/starts-with? % "  ") para) [[:fence "text" para :per-line]]
      (not-any? signed-line? para)
      (flush-para para)
      :else
      (let [k (count (take-while (complement change-line?) para))
            head (subvec para 0 k)
            change (subvec para k)]
        (cond-> [] (seq head) (conj [:para head]) true (conj [:fence "text" change :per-line]))))))

(defn- signed-only
  "The lines of a block read line by line when every one carries the sign and
  none opens a Mermaid fence; else nil."
  [block sign]
  (when (and (= :fence (first block)) (= :per-line (nth block 3 nil)))
    (let [lines (nth block 2)]
      (when (and (seq lines) (every? signed-line? lines)
                 (every? #(= sign (subs % 0 1)) lines)
                 (not-any? #(re-find #"^[-+~] ?(?:`{3}|~{3})\s*mermaid\b" %) lines))
        lines))))

(defn pair-across-blank-lines
  "A run of removed blocks followed by a run of added blocks, only blank lines
  between them in the source, is one change: the blocks read as one block, a blank
  line between paragraphs, so each removed paragraph pairs with the added
  paragraph after it and marks its words, as when no blank line separates
  them, a removed and an added code fence among them. A block opening a Mermaid
  fence stays as it is, so a removed and an added Mermaid fence stay two figures."
  [blocks]
  (loop [bs (vec blocks) out []]
    (if (empty? bs)
      out
      (let [removed (vec (take-while #(signed-only % "-") bs))
            added (vec (take-while #(signed-only % "+") (drop (count removed) bs)))]
        (if (and (seq removed) (seq added))
          (recur (subvec bs (+ (count removed) (count added)))
                 (conj out [:fence "text"
                            (vec (apply concat (interpose [""] (map #(nth % 2) (concat removed added)))))
                            :per-line]))
          (recur (subvec bs 1) (conj out (first bs))))))))

(def ^:private proposal-heading #"(?U)^#{2,3} (Proposal \d+): ")
;; The closing Questions section of a Proposal, Review or Account page.
(def ^:private questions-heading #"^## Questions\s*\z")

(defn- report-finding! [context finding]
  (binding [*out* *err*]
    (println (str "book-build: " context ": " finding))))

(def ^:dynamic *record-render-finding* report-finding!)

(defn- literal-html [lines]
  (str "<pre class=\"source-fallback\"><code>" (esc (str/join "\n" lines)) "</code></pre>"))

(defn- source-comment-lines
  "Blank author-only comment lines in either source form. Keep line numbers and
  leave examples inside fenced code alone. Without a closing delimiter, the
  rest of the note cannot safely be distinguished from publishable text."
  [lines]
  (let [n (count lines)]
    (loop [i 0 fence nil out lines]
      (if (>= i n)
        out
        (let [line (lines i)]
          (cond
            fence (recur (inc i) (when-not (markdown-fence-close? fence line) fence) out)
            (re-matches #"^ {0,3}<!--.*-->[ \t]*$" line)
            (recur (inc i) nil (assoc out i ""))
            (re-matches #"^::: comment(?:\s+.*)?$" line)
            (let [end (first (filter #(= ":::" (rstrip (lines %))) (range (inc i) n)))
                  stop (if end (inc end) n)]
              (when-not end
                (*record-render-finding* "source note" (str "unclosed comment at line " (inc i) "; kept in source")))
              (recur stop nil (reduce #(assoc %1 %2 "") out (range i stop))))
            :else (recur (inc i) (markdown-fence line) out)))))))

(def ^:private legacy-opener #"^::: (moved|move|shown|description|dependencies)(?:[ \t]+(.*))?$")

(defn- legacy-fence-close? [fence line]
  ;; Additional indentation inside a legacy sheet can be a context sign on
  ;; an inner Markdown fence, not the outer fence's closing delimiter.
  (and (<= (count (take-while #(= \space %) line)) (:indent fence))
       (markdown-fence-close? fence line)))

(defn- legacy-close [lines start]
  (loop [i start fence nil]
    (when-let [line (get lines i)]
      (cond
        fence (recur (inc i) (when-not (markdown-fence-close? fence line) fence))
        (= ":::" (rstrip line)) i
        (re-find legacy-opener line) nil
        :else (recur (inc i) (markdown-fence line))))))

(defn- legacy-body [kind qualifier lines]
  (let [[first-line second-line & more] lines
        move-state #{"proposed" "landed"}
        field (fn [name line]
                (when line
                  (some->> line (re-matches (re-pattern (str name ":[ \t]*(\\S.*)")))
                           second strip)))]
    (case kind
      "move" (when-let [state (move-state qualifier)]
               (when-let [from (field "from" first-line)]
                 (when-let [to (field "to" second-line)]
                   [:move state from to (vec (drop-while blank? more))])))
      "moved" (when (and (move-state qualifier) (= 1 (count (remove blank? lines))))
                (when-let [to (field "to" (first (remove blank? lines)))]
                  [:moved qualifier to]))
      "shown" (when-let [[_ repository path] (and first-line
                                                   (re-matches #"([A-Za-z0-9][A-Za-z0-9_.-]*) › ([^\s,›·]+)" first-line))]
                (when (some (complement blank?) (rest lines))
                  [:shown repository path (vec (rest lines))]))
      "description" (when (empty? (:errors (book-check/description-sides lines))) [:description lines])
      "dependencies" (let [{:keys [ids errors]} (book-check/dependencies-read lines)]
                       (when (empty? errors) [:dependencies ids])))))

(defn- legacy-container [lines i]
  (when-let [[_ kind qualifier] (re-matches legacy-opener (lines i))]
    (let [end (legacy-close lines (inc i))
          block (when end (legacy-body kind qualifier (subvec lines (inc i) end)))]
      (if block [(inc end) block]
        (let [stop (if end (inc end) (inc i))]
          (*record-render-finding* "source retained"
                                   (str "unrecognised " kind " container at source line " (inc i)))
          [stop [:literal (subvec lines i stop)]])))))

(defn blocks
  "Read known legacy markup and leave the rest as prose or literal source."
  ([src] (blocks src flush-para))
  ([src read-root-paragraph]
  (let [lines (source-comment-lines (book-check/source-lines src))
        source (str/join "\n" lines)
        n (count lines)
        unfenced (set (book-check/unfenced-indices lines 0 n))
        skip #"(?U)^(<!--.*-->|Presentation\.\{.*\})\s*$"
        module-views (book-check/module-views lines)
        flush (fn [para proposal i]
                (cond
                  proposal (proposal-para para proposal)
                  (some #(< (:heading %) i (:end %)) module-views) (flush-para para)
                  :else (read-root-paragraph para)))
        ;; A proposal in place opens at its heading and closes where its module resumes.
        in-place (book-check/source-in-place-proposals source)
        in-place-ends (set (map :end (vals in-place)))
        ;; A whole addition is its own proposal; a revised New module has context.
        new-views (filter #(and (:new? %) (not (:revised-new? %))) module-views)
        new-module (fn [i] (when (some #(< (:heading %) i (:end %)) new-views) "New module"))
        close-in-place (fn [i out para proposal]
                         (if (in-place-ends i)
                           [(-> out (cond-> (seq para) (into (flush para proposal i))) (conj [:in-place-close])) [] (new-module i)]
                           [out para proposal]))]
    (loop [i 0 out* [] para* [] proposal* nil]
      (if (>= i n)
        (pair-across-blank-lines (first (close-in-place n (cond-> out* (seq para*) (into (flush para* proposal* n))) [] nil)))
        (let [[out para proposal] (close-in-place i out* para* proposal*)]
        (if-let [{:keys [number] :as opened} (in-place i)]
          (recur (inc i) (-> out (cond-> (seq para) (into (flush para proposal i))) (conj [:in-place-open opened]))
                 [] (str "Proposal " number))
        (let [l (lines i)
              data-figure (when (unfenced i)
                            (let [figure (book-check/data-figure-line l)]
                              (when (and (book-check/png-figure? figure)
                                         *source-path* (not (fs/directory? *source-path*)))
                                (*record-render-finding* "image reference retained"
                                                         (str "proposal-image-directory-required: " (:filename figure))))
                              (when-not (and (:sign figure) (book-check/png-figure? figure))
                                figure)))
              before proposal
              proposal (cond (re-find proposal-heading l) (second (re-find proposal-heading l))
                             (and (empty? para)
                                  (let [view (book-check/module-view-heading l)]
                                    (and (:new? view) (not (:revised-new? view))))) "New module"
                             (and (empty? para) (str/starts-with? l "## ")) nil
                             :else proposal)]
          (cond
            (= (rstrip l) "::: proposed")
            (recur (inc i) (conj (cond-> out (seq para) (into (flush para proposal i))) [:proposed]) [] proposal)

            (re-matches legacy-opener l)
            (let [[next-index block] (legacy-container lines i)]
              (recur next-index (conj (cond-> out (seq para) (into (flush para proposal i))) block) [] proposal))

            (and (markdown-fence l) (not (str/starts-with? l "  ")))
            (let [out (cond-> out (seq para) (into (flush para proposal i)))
                  {:keys [language] :as fence} (markdown-fence l)
                  lang (if (or (= "" language) (text-languages language)) "text" language)
                  j (first (filter #(legacy-fence-close? fence (lines %)) (range (inc i) n)))
                  body (subvec lines (inc i) (or j n))]
              (recur (if j (inc j) n)
                     (conj out (if (= "diff" language)
                                 [:fence "diff" body :per-line]
                                 (with-meta [:fence lang body] {:bare (= "" language)})))
                     [] proposal))

              data-figure
              (recur (inc i) (conj (cond-> out (seq para) (into (flush para proposal i)))
                                   [:data-figure data-figure l]) [] proposal)
              ;; Exactly two spaces mark an unchanged line in a diff paragraph;
              ;; don't mistake that context marker for a paragraph separator.
              (and (blank? l) (not= "  " l))
              (recur (inc i) (cond-> out (seq para) (into (flush para proposal i))) [] proposal)
              ;; a proposal heading always opens a new proposal, blank line before it or not;
              ;; the paragraph before it belongs to what came before
              (re-find proposal-heading l)
              (recur (inc i) (-> out (cond-> (seq para) (into (flush para before i))) (conj [:para [l]])) [] proposal)
              ;; the Questions section is prose of its own, never a proposal's
              (re-find questions-heading l)
              (recur (inc i) (-> out (cond-> (seq para) (into (flush para before i))) (conj [:para [l]])) [] nil)
              (re-find skip l) (recur (inc i) out para proposal)
              :else (recur (inc i) out (conj para l) proposal))))))))))

(defn parse-list [lines]
  (reduce (fn [items l]
            (if-let [m (re-find #"(?U)^(\d+)\. (.*)$" l)]
              (if-let [number (parse-long (m 1))]
                (conj items [number (m 2)])
                (reduced nil))
              (if (seq items)
                (update-in items [(dec (count items)) 1] str " " (strip l))
                (reduced nil))))
          [] lines))

(defn file-line [lines]
  (let [text (join-lines lines)
        m (re-find #"^File: `([^`]+)`(.*)$" text)
        path (if m (m 1) text)
        rest* (strip (if m (m 2) ""))
        rest* (if (str/starts-with? rest* ", ") (subs rest* 2) rest*)
        rest* (if (and (str/starts-with? rest* "(builds on") (str/ends-with? rest* ")"))
                (subs rest* 1 (dec (count rest*))) rest*)]
    (cond-> (str "<p class=\"target\"><code>" (esc path) "</code></p>")
      (not= "" rest*) (str "<p>" (inline rest*) "</p>"))))

(defn signed-line?
  "A fence line written as a change: opens with + or - and a space, or is that sign alone."
  [l]
  (boolean (and (#{\+ \- \~} (first l)) (or (= 1 (count l)) (= \space (nth l 1))))))

(defn signed-figure
  "[sign stripped-lines] when every line of a fence carries one same sign
  (a proposed figure: all + added, all - removed) and, signs stripped, it is a figure
  (an EDN or ASCII graph, an ASCII drawing, or a Mermaid flowchart); else nil."
  [lang lines]
  (let [sign (some-> (first lines) first)]
    (when (and (#{"" "text" "figure" "mermaid"} lang) (seq lines)
               (every? signed-line? lines) (every? #(= sign (first %)) lines))
      (let [stripped (mapv #(if (< (count %) 2) "" (subs % 2)) lines)]
        (when (or (= lang "mermaid")
                  (and (= lang "figure") (try (read-figure stripped) (catch Exception _ nil)))
                  (and (not (#{"figure" "mermaid"} lang)) (drawing? stripped)
                       ;; a drawing, not prose that holds one
                       (every? #(or (blank? %) (<= (count (strip %)) 30) (re-find #"[|+\u2500-\u257f]" %)) stripped)))
          [(str sign) stripped])))))

(defn removed-mermaid
  "The unsigned source lines when every line of a fence is a removed line and the fence is
  Mermaid: labelled mermaid, or text whose source opens as a flowchart; else nil."
  [lang lines]
  (when (and (#{"mermaid" "text"} lang) (seq lines)
             (every? #(and (signed-line? %) (= \- (first %))) lines))
    (let [stripped (mapv #(if (< (count %) 2) "" (subs % 2)) lines)]
      (when (or (= lang "mermaid")
                (when-let [first-source (first (remove blank? stripped))]
                  (re-find #"^(flowchart|graph)\b" (strip first-source))))
        stripped))))

(def ^:private target-langs
  {"ethos" "ethos" "datom" "datom" "rs" "rust" "clj" "clojure" "cljc" "clojure"
   "edn" "clojure" "sh" "bash" "bash" "bash"})

(defn target-lang
  "The code language a File line's path names by extension; \"text\" otherwise."
  [path]
  (get target-langs (some-> path (str/split #"\.") rest last) "text"))

(def ^:private file-langs
  (merge target-langs {"js" "javascript" "mjs" "javascript" "py" "python" "nix" "nix" "toml" "toml"
                       "json" "json" "yaml" "yaml" "yml" "yaml" "html" "html" "ts" "typescript"
                       "md" "markdown" "markdown" "markdown"}))

(defn file-language
  "The code language a file's path names by extension; \"text\" otherwise."
  [path]
  (get file-langs (some-> path (str/split #"\.") rest last) "text"))

(defn proposal-module-locations
  "The module locations a proposal heading's title says it lands in (`repo › path`, two
  joined by \", and\", a new or deleted file suffix on the last), or nil when the title
  names no location."
  [title]
  (let [located (-> title strip (str/replace #"(?U)^.+ · " "") (str/replace #", a (?:new|deleted) file$" ""))
        locations (map #(re-matches #"([^\s›·]+) › ([^\s,]+)" %) (str/split located #", and "))]
    (when (and (seq locations) (every? some? locations))
      (mapv (fn [[_ repository path]] {:repository repository :path path}) locations))))

(defn proposal-title-html
  "A proposal's heading line, where the page shows the module's name alone: the
  names the title's location gives, or nil when the title names none."
  [title]
  (when-let [locations (proposal-module-locations title)]
    (str "<h2 class=\"target\"><code style=\"font-size:.95rem\">"
         (esc (str/join ", " (map book-check/module-display-name locations))) "</code></h2>")))

(defn proposal-header
  "The opening of a proposal's sheet. When its title says where it lands, the
  heading is the module's name alone; with no location in the title and no File
  line under it, the title says where it lands, and is shown as the target chip
  in the header. The number is not shown. A proposal that
  declared itself proposed carries the class proposed: its change margins show
  the single margin."
  [n title where? proposed?]
  (str "<article class=\"proposal" (when proposed? " proposed") "\"><header>"
       (or (proposal-title-html title)
           (if where?
             (str "<h2 class=\"target\"><code style=\"font-size:.95rem\">" (esc (str/replace title "`" "")) "</code></h2>")
             (str "<h2>" (inline title) "</h2>")))
       "</header>"))

(defn module-anchor
  "The id of the module view of a `repo › path` location, which a placeholder links to."
  [location]
  (str "module-" (str/replace (str/lower-case location) #"[^a-z0-9]+" "-")))

(defn- module-sheet [identity anchor]
  (str "<article class=\"module diff\"><header" (when anchor (str " id=\"" anchor "\"")) ">"
       "<h2 class=\"target\"><code style=\"font-size:.95rem\">"
       (esc identity) "</code></h2></header>"))

(defn module-header
  "Open the whole-module sheet under its typed identity, with an anchor when linked."
  [view anchor]
  (module-sheet (book-check/module-display-name view) anchor))

;; ------------------------------------------------------------- ethos check
;;
;; Every ```ethos fence, and every fence in a proposal whose language is
;; ethos (its File line or its heading names an .ethos file), is read by
;; ethos-zero's Check; findings are reported after writing the page. A fence written as
;; a change is checked as it reads after the change. A fence in a module view
;; (the module as it stands) is not: book-check authenticates the view as the
;; module's source text, and its fences may use one another's types. ethos-zero is never
;; compiled here: the flake reference is realised with no local build job, so
;; it is substituted or built on the remote builder.

(def configured-ethos-zero
  "The publication validator selected by BOOK_ETHOS or the adjacent configuration."
  (get (cheshire.core/parse-string
        (slurp (or (System/getenv "BOOK_ETHOS")
                   (str (fs/path script-dir "book-ethos.json")))))
       "validator"))

(def ^:dynamic *ethos-zero*
  "The ethos-zero that checks proposed code (a fence inside a proposal or
  written as a change): a flake reference, a store path, or an ethos-zero
  binary."
  configured-ethos-zero)

(def ^:dynamic *ethos-zero-real*
  "The ethos-zero that checks real code: a fence quoting source outside any
  proposal."
  configured-ethos-zero)

(def ^:dynamic *ethos-check*
  "A function of an ethos text giving nil when ethos-zero accepts it, else
  its refusal; nil means the default: *ethos-zero*'s Check for proposed code,
  *ethos-zero-real*'s for real code."
  nil)

(def ^:dynamic *record-ethos-finding*
  "Receives each rendered Ethos fence's finding; nil skips publication checks
  when rendering an internal preview or collecting figures."
  nil)

(def ^:dynamic *whole-module-replacement*
  "A proposal directory is replacing an existing module wholesale.  Removed
  figures in that module are historical text, never current figure inputs."
  false)

(defn- sh [& args]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List (vec args))
                    (.redirectErrorStream true)))
        out (slurp (.getInputStream p))]
    {:exit (.waitFor p) :out out}))

(def ethos-zero-binary
  "The ethos-zero binary a reference names, realised once per reference."
  (memoize
   (fn [ref]
     (let [f (fs/file ref)]
       (cond
         (and (fs/regular-file? f) (fs/executable? f)) (str f)
         (fs/executable? (fs/path ref "bin" "ethos-zero")) (str (fs/path ref "bin" "ethos-zero"))
         :else
         (let [{:keys [exit out]} (sh "nix" "build" "--no-link" "--print-out-paths" "--max-jobs" "0" ref)
               store (last (remove blank? (str/split-lines out)))]
           (when-not (and (zero? exit) store (str/starts-with? store "/nix/store/"))
             (throw (ex-info (str "ethos-zero " ref " could not be realised: "
                                  (strip (last (remove blank? (str/split-lines out)))))
                             {})))
           (str store "/bin/ethos-zero")))))))

(def ^:private ethos-roots
  #{"Library" "Signal" "Operation" "Memory" "Matrix" "Emission" "Process" "Organism"})

(def ^:private ethos-root-line
  (re-pattern (str "(?m)^\\s*(?:" (str/join "|" (sort ethos-roots)) ")\\b")))

(defn- strip-ethos-comments
  "The text with `;` comments (to end of line, outside guillemets) dropped."
  [text]
  (loop [cs (seq text) out (StringBuilder.) quoted false]
    (if-let [c (first cs)]
      (cond
        quoted (do (.append out c)
                   (cond (= c \\) (do (when-let [n (second cs)] (.append out n))
                                       (recur (drop 2 cs) out true))
                         (= c \u00bb) (recur (rest cs) out false)
                         :else (recur (rest cs) out true)))
        (= c \u00ab) (do (.append out c) (recur (rest cs) out true))
        (= c \;) (recur (drop-while #(not= % \newline) cs) out false)
        :else (do (.append out c) (recur (rest cs) out false)))
      (str out))))

(defn- split-ethos-declarations
  "The top-level forms of a comment-free text: runs of non-blank characters,
  broken only at whitespace outside { } [ ] and guillemets."
  [text]
  (loop [cs (seq text) depth 0 quoted false cur (StringBuilder.) forms []]
    (let [flush (fn [] (if (pos? (.length cur)) (conj forms (str cur)) forms))]
      (if-let [c (first cs)]
        (cond
          quoted (do (.append cur c)
                     (cond (= c \\) (do (when-let [n (second cs)] (.append cur n))
                                         (recur (drop 2 cs) depth true cur forms))
                           (= c \u00bb) (recur (rest cs) depth false cur forms)
                           :else (recur (rest cs) depth true cur forms)))
          (= c \u00ab) (do (.append cur c) (recur (rest cs) depth true cur forms))
          (and (zero? depth) (Character/isWhitespace ^char c))
          (let [forms (flush)] (recur (rest cs) depth false (StringBuilder.) forms))
          :else (do (.append cur c)
                    (recur (rest cs)
                           (cond (#{\{ \[} c) (inc depth) (#{\} \]} c) (max 0 (dec depth)) :else depth)
                           false cur forms)))
        (flush)))))

(defn- trait-declaration?
  "A trait declaration is a head whose body is a bracket of capabilities,
  each a lowercase head: `Name.[ capability.... ]`."
  [form]
  (boolean (re-find #"^[A-Z]\w*\.\[\s*[a-z]" form)))

(def ^:private ethos-fragment-heads #{"Types" "Traits" "SelfContainedLibrary"})

(defn ethos-gate-text
  "The text Check reads for a fence. A fence whose head is a fragment head,
  Types, Traits or SelfContainedLibrary, is read by what it holds: Types as a
  Library's types section, Traits as its traits section, SelfContainedLibrary
  as a whole Library with no imports. A fence of bare declarations, with no
  head, is a fragment of an implied Library: each declaration goes into the
  types or the traits section by what it is. Comments are dropped from a
  wrapped fence. A fence that opens with a root head (or holds nothing) is
  checked whole. The page shows the fence as written; only the check reads
  the wrapped text."
  [text]
  (let [bare (strip-ethos-comments text)
        forms (split-ethos-declarations bare)
        head (some-> (first forms) (str/split #"[^A-Za-z0-9_]" 2) first)
        body (str/join " " (rest forms))]
    (cond
      (or (empty? forms) (ethos-roots head)) text
      (and (= head (first forms)) (ethos-fragment-heads head))
      (case head
        "Types" (str "Library [] " body " [] []")
        "Traits" (str "Library [] [] " body " []")
        "SelfContainedLibrary" (str "Library [] " body))
      :else
      (let [{traits true types false} (group-by trait-declaration? forms)
            section #(if (seq %) (str "[ " (str/join " " %) " ]") "[]")]
        (str "Library [] " (section types) " " (section traits) " []")))))

(defn ethos-zero-check
  "ethos-zero's Check of an ethos text: nil when accepted, else its refusal
  without the temporary file's path, or why ethos-zero could not be had.
  It only tags how a page renders; it never stops a build."
  [ref text]
  (try
    (let [exe (ethos-zero-binary ref)
          dir (fs/create-temp-dir {:prefix "book-ethos"})
          f (str (fs/path dir "block.ethos"))]
      (try
        (spit f (str text "\n") :encoding "UTF-8")
        (let [{:keys [exit out]} (sh exe (str "Check.{ [ «" f "» ] [] }"))]
          (when-not (zero? exit)
            (let [out (str/replace (strip out) (str f " ") "")]
              (if (str/starts-with? out "Rejected.") out (str "ethos-zero failed: " out)))))
        (finally (fs/delete-tree dir))))
    (catch Exception error
      (str "ethos-zero could not check: " (ex-message error)))))

(defn datom-text?
  "The lines read as a datom: after `;` comments (outside guillemets) are
  dropped, delimiters balance and nest ({ } [ ] < >, guillemets with \\\u00bb
  escaped, parentheses by balance), at least one enclosure is present, and no
  diagram edge is."
  [lines]
  (let [text (str/join "\n" lines)]
    (boolean
     (and (not (diagram? lines))
          (loop [cs (seq text) stack [] opened false]
            (if-let [c (first cs)]
              (cond
                (= c \u00ab) (let [rest* (loop [r (rest cs)]
                                           (cond (empty? r) nil
                                                 (= (first r) \\) (recur (drop 2 r))
                                                 (= (first r) \u00bb) (rest r)
                                                 :else (recur (rest r))))]
                                (when rest* (recur rest* stack opened)))
                (= c \;) (recur (drop-while #(not= % \newline) cs) stack opened)
                (#{\{ \[ \< \(} c) (recur (rest cs) (conj stack c) true)
                (#{\} \] \> \)} c) (when (= (peek stack) ({\} \{ \] \[ \> \< \) \(} c))
                                        (recur (rest cs) (pop stack) opened))
                :else (recur (rest cs) stack opened))
              (and (empty? stack) opened)))))))

(defn unsign-lines
  "The lines of a fence whose every non-blank line opens with + or - and a space
  (or is that sign alone), signs stripped; nil otherwise."
  [lines]
  (let [ls (remove blank? lines)]
    (when (and (seq ls) (every? signed-line? ls))
      (mapv #(if (signed-line? %) (if (< (count %) 2) "" (subs % 2)) %) lines))))

(defn guess-code-language
  "An unlabelled fence's language read from its text: \"ethos\" when it opens
  with a root word or declares Name.{ } / Name.[ ] with Vector<>, \"datom\" when
  it reads as a datom, else nil."
  [lines]
  (let [text (str/join "\n" lines)
        code (str/join "\n" (remove #(str/starts-with? (strip %) ";") lines))]
    (cond
      (re-find ethos-root-line code) "ethos"
      (and (re-find #"\b[A-Z]\w*\.[\{\[]" code) (re-find #"Vector<" code)) "ethos"
      (and (re-find #"\b[A-Z]\w*\.[\{\[]" code) (re-find #"(?m)^\s*\[\s*$|\]\s*;" text) (not (re-find #"«" code))) "ethos"
      (datom-text? lines) "datom")))

(defn bare-code-language
  "What an unlabelled fence in a module view parses as: \"ethos\" when real ethos-zero (main)
  or the proposals build accepts it, \"datom\" when it reads as a datom, else
  nil: a diagram."
  [lines]
  (cond
    (diagram? lines) nil
    (let [text (str/join "\n" lines)]
      (if *ethos-check*
        (nil? (*ethos-check* text))
        (or (nil? (ethos-zero-check *ethos-zero-real* text))
            (nil? (ethos-zero-check *ethos-zero* text))))) "ethos"
    (datom-text? lines) "datom"))

(defn ethos-readable?
  "Whether some current ethos-zero accepts the text."
  [text]
  (if *ethos-check*
    (nil? (*ethos-check* text))
    (or (nil? (ethos-zero-check *ethos-zero-real* text))
        (nil? (ethos-zero-check *ethos-zero* text)))))

(defn- ethos-finding [ref text]
  (try
    (let [input (ethos-gate-text text)
          result (if *ethos-check* (*ethos-check* input) (ethos-zero-check ref input))]
      (when result
        (if (str/starts-with? result "ethos-zero ")
          (str "ethos validator unavailable: " result)
          (str "ethos rejected: " result))))
    (catch Exception error
      (str "ethos validator unavailable: " (ex-message error)))))

(defn check-rendered-ethos!
  "Report findings for a rendered Ethos fence without changing the rendered
  source. Removed history and authenticated module views are not checked."
  [language lines]
  (when (and *record-ethos-finding* *validate-rendered-ethos* (= language "ethos"))
    (when-let [finding (ethos-finding (or *rendered-ethos-reference* *ethos-zero*) (str/join "\n" lines))]
      (*record-ethos-finding* finding))))

(defn check-signed-ethos!
  "A signed excerpt is highlighted as authored. Only a root-headed document
  claims whole-file validity, including Types, Traits and SelfContainedLibrary;
  rootless nested fragments have no implied Library shape."
  [language lines]
  (let [head (some-> (str/join "\n" lines) strip-ethos-comments str/trim
                     (str/split #"[^A-Za-z0-9_]" 2) first)]
    (when (and (not *changed-ethos-is-fragment*) (or (ethos-roots head) (ethos-fragment-heads head)))
      (check-rendered-ethos! language lines))))

(defn shown-html
  "A checked excerpt of the named source module as it stands. Prose is text that
  wraps: a Markdown module's excerpt is rendered, a plain-text module's keeps its
  lines. Only a code module's excerpt is code, in its language."
  [repository path lines]
  (let [lang (file-language path)
        ext (str/lower-case (or (some-> path (str/split #"\.") rest last) ""))]
    (str "<section class=\"shown\"><header><code>"
         (esc (book-check/module-display-name {:repository repository :path path})) "</code></header>"
         (cond (markdown-languages lang) (str "<div class=\"markdown\">" (markdown-html lines) "</div>")
               (text-languages ext) (str "<div class=\"textblock\">" (esc (str/join "\n" lines)) "</div>")
               :else (code-html lang lines))
         "</section>")))

(def colour-key
  "The key to a page's colours: each mark of a change, with its proposed (a single margin)
  and landed (a double margin) where it has both, and the two views as it stands."
  (str "<aside class=\"key\" aria-label=\"Key to the colours\"><div class=\"key-label\">Colours</div><ul>"
       "<li><span class=\"sw sw-add\"></span><span class=\"sw sw-add-landed\"></span>added</li>"
       "<li><span class=\"sw sw-del\"></span><span class=\"sw sw-del-landed\"></span>removed</li>"
       "<li><span class=\"sw sw-replace\"></span><span class=\"sw sw-replace-landed\"></span>replaced</li>"
       "<li><span class=\"sw sw-move\"></span><span class=\"sw sw-move-landed\"></span>moved</li>"
       "<li><span class=\"sw sw-shown\"></span>an excerpt, as it stands</li>"
       "<li><span class=\"sw sw-module\"></span>a module, as it stands</li>"
       "</ul><p class=\"key-note\">A single margin: proposed. A double margin: landed.</p></aside>"))

(def ^:private change-mark
  #"<ins>|<del>|class=\"(?:replacement|add|del|moved|shown|code-add|code-del|code-diff|figmark fig-add|figmark fig-del|move move-[a-z]+|record [a-z]+|row-add|row-del)\"")

(defn with-colour-key
  "A page's parts with the colour key after its title and signature line, when
  the page is a presentation (it has a title) that carries a change mark."
  [parts]
  (if (and (some #(str/starts-with? % "<h1 class=\"book-title\">") parts)
           (some #(re-find change-mark %) parts))
    (let [head (count (take-while #(re-find #"^<(?:meta|title|h1 class=\"book-title\"|p class=\"book-subtitle\")" %) parts))]
      (vec (concat (take head parts) [colour-key] (drop head parts))))
    parts))

(def ^:dynamic *figure-sink*
  "An atom, or nil. When set, the figures the build wants are recorded in it, each by its number
  as {:lines :mermaid?}, and none is read: the build checks everything but that the figures are present."
  nil)

(defn- figure-renderer [number]
  (fn [lines form]
    (let [n (vswap! number inc)
          name (str "fig-" n ".svg")
          file (when *figures-dir* (fs/path *figures-dir* name))
          unavailable (fn [reason]
                        (*record-render-finding* (str "figure " name " unavailable")
                                                 (str (if (= :mermaid form) "Mermaid" "Figure")
                                                      " source retained (" reason ")"))
                        (str "<pre class=\""
                             (if (= :mermaid form) "mermaid-fallback" "figure-fallback")
                             "\"><code>" (esc (str/join "\n" lines)) "</code></pre>"))]
      (if *figure-sink*
        (do (swap! *figure-sink* assoc n {:lines (vec lines) :mermaid? (= :mermaid form)}) "")
        (if (and file (fs/exists? file))
          (try
            (illustration-el (slurp (str file) :encoding "UTF-8") (str "f" n "-"))
            (catch clojure.lang.ExceptionInfo e (unavailable (ex-message e)))
            (catch java.io.IOException e (unavailable (ex-message e))))
          (unavailable "SVG not found"))))))

(defn- unused-figures [number]
  (when (and *figures-dir* (not *shared-figure-counter*) (fs/directory? *figures-dir*))
    (seq (sort (filter #(> % number)
                       (keep #(some->> (re-matches #"fig-(\d+)\.svg" (str (fs/file-name %)))
                                       second parse-long)
                             (fs/list-dir *figures-dir*)))))))

(defn- unused-figure-message [unused number]
  (str "figure " (str/join ", " (map #(str "fig-" % ".svg") unused))
       " has no figure in the page, which numbers " number " figures"))

(defn- report-unused-figures! [number]
  (try
    (when-let [unused (unused-figures number)]
      (*record-render-finding* "unused figure warning" (unused-figure-message unused number)))
    (catch java.io.IOException error
      (*record-render-finding* "figure check could not finish" (ex-message error)))))

(declare page-renderers)

(defn- front-matter-type [line]
  (when-let [[_ value] (re-matches #"^type:[ \t]*(.*)" line)]
    (let [value (str/trim (str/replace value #"[ \t]+#.*$" ""))
          quote (first value)]
      (if (and (> (count value) 1) (#{\u0022 \u0027} quote) (= quote (last value)))
        (subs value 1 (dec (count value)))
        value))))

(defn- read-page-source [src]
  (let [lines (book-check/source-lines src)
        begins-with-rule? (= "---" (first lines))
        closing-rule (when begins-with-rule?
                       (first (filter #(= "---" (rstrip (lines %))) (range 1 (count lines)))))
        first-field (when begins-with-rule?
                      (first (remove #(or (blank? %) (str/starts-with? % "# "))
                                     (subvec lines 1 (or closing-rule (count lines))))))
        end (when (or (= closing-rule 1)
                      (some->> first-field (re-find #"^[A-Za-z_][A-Za-z0-9_ -]*:")))
              closing-rule)
        front-matter (when end (subvec lines 0 (inc end)))
        body (if end (subvec lines (inc end)) lines)
        presentation (book-check/source-presentation body)
        edit-presentation (when (#{"Proposal" "Review"} (:kind presentation)) presentation)
        declarations (vec (keep front-matter-type front-matter))
        declared (first declarations)
        type (when (contains? page-renderers declared) declared)]
    (cond
      (> (count declarations) 1)
      (*record-render-finding* "page type" "multiple type fields; shown as Plain")

      (and (some? declared) (nil? type))
      (*record-render-finding* "page type" (str "unrecognised type " (pr-str declared) "; shown as Plain"))

      (and begins-with-rule? (nil? closing-rule) (some-> first-field front-matter-type))
      (*record-render-finding* "page type" "unclosed front matter; shown as Plain"))
    {:type (case (count declarations)
             0 (if edit-presentation "ModuleEdit" "Plain")
             1 (or type "Plain")
             "Plain")
     :front-matter front-matter
     :declared-type? (boolean (seq declarations))
     :edit-presentation edit-presentation
     :body body}))

(defn- markdown-heading [line]
  (let [[_ hashes text] (re-find #"^(#{1,6}) (.*)$" line)]
    [(str "h" (count hashes)) text]))

(defn- source-image-html [figure]
  (try
    (data-figure-html "image/svg+xml" (:alt-text figure)
                      (book-check/read-data-figure *source-path* figure))
    (catch clojure.lang.ExceptionInfo error
      (*record-render-finding* "image reference retained" (ex-message error))
      nil)
    (catch java.io.IOException error
      (*record-render-finding* "image reference retained" (ex-message error))
      nil)))

(defn- markdown-paragraph [text]
  (or (when-let [figure (book-check/data-figure-line text)] (source-image-html figure))
      (body-html [:p text])))

(defn- markdown-blocks [lines]
  (vec (mapcat #(split-chunk % :page) (markdown-chunks lines))))

(defn- yaml-fields [lines]
  (when lines
    (try
      (let [fields (yaml/parse-string (str/join "\n" (butlast (rest lines))) :keywords false)]
        (cond
          (nil? fields) {}
          (and (map? fields) (every? string? (keys fields))) fields
          :else (throw (ex-info "expected a mapping with named fields" {}))))
      (catch Exception error
        (*record-render-finding* "front matter rendered as source" (ex-message error))
        nil))))

(defn- yaml-excerpt [[kind [language lines]]]
  (when (and (= kind :code) (#{"yaml" "yml" ""} language)
             (<= 2 (count lines)) (= "---" (first lines)) (= "---" (last lines)))
    lines))

(defn- field-value [value]
  (cond
    (nil? value) "null"
    (map? value) (str/join "; " (map (fn [[k v]] (str k ": " (field-value v))) value))
    (coll? value) (if (seq value) (str/join ", " (map field-value value)) "none")
    :else (str value)))

(defn- front-matter-html [old new]
  (let [value (fn [fields k] (when (contains? fields k) (field-value (get fields k))))
        description (value new "description")
        old-description (value old "description")
        fields (remove #{"description"} (distinct (concat (keys new) (keys old))))
        render (fn [k]
                 (let [before (value old k)
                       after (value new k)]
                   (front-matter-row k (cond
                                         (or (nil? old) (= before after)) (inline after)
                                         (nil? before) (str "<ins>" (inline after) "</ins>")
                                         (nil? after) (str "<del>" (inline before) "</del>")
                                         :else (marked before after inline)))))]
    (str (when (or description old-description)
           (if (or (nil? old) (= description old-description))
             (description-box {:current description})
             (description-box {:current old-description :added description :signed true})))
         (when (seq fields) (front-matter-card (map render fields))))))

(defn- page-title-html [title]
  (str "<h1 class=\"book-title\">" (inline title) "</h1>"))

(defn- page-signature-html [signature]
  (str "<p class=\"book-subtitle\">" (inline signature) "</p>"))

(defn- margin [sign html]
  (case sign
    :add (str "<div class=\"diff\"><div class=\"add\">" html "</div></div>")
    :del (str "<div class=\"diff\"><div class=\"del\">" html "</div></div>")
    html))

(defn- markdown-block-html [render-figure placement sign [kind body :as block]]
  (case kind
    :heading (margin sign (if (= placement :page)
                           (let [[tag title] (markdown-heading body)]
                             (str "<" tag ">" (inline title) "</" tag ">"))
                           (heading-html body inline)))
    :rule (margin sign "<hr>")
    :code (let [[language lines] body
                figure-form (cond
                              (= "mermaid" language) :mermaid
                              (and (= "figure" language)
                                   (try (read-figure lines) (catch Exception _ nil))) :markdown)]
            (cond
              figure-form (let [html (render-figure lines figure-form)]
                            (case sign
                              :add (str "<div class=\"diff\">" (panel "+" [:fig html]) "</div>")
                              :del (str "<div class=\"diff\">" (panel "-" [:fig html]) "</div>")
                              html))
              (and (= :module placement) (markdown-languages language))
              (apply str (map #(markdown-block-html render-figure placement sign %) (markdown-blocks lines)))
              :else (code-html (if (= "" language) "text" language) lines (case sign :add "+" :del "-" nil))))
    :p (margin sign (markdown-paragraph body))
    (margin sign (body-html block))))

(defn- markdown-page [{:keys [body front-matter module-identity signature type]} code]
  (let [number (volatile! 0)
        render-figure (figure-renderer number)
        new? (= type "NewModule")
        bodies (markdown-blocks body)
        title-index (first (keep-indexed (fn [i [kind line]]
                                          (when (and (= :heading kind) (str/starts-with? line "# ")) i))
                                        bodies))
        page-title (some->> title-index (get bodies) second markdown-heading second)
        following-title (if title-index (inc title-index) 0)
        [after-kind after-body] (get bodies following-title)
        subtitle-index (when (and title-index (= :p after-kind) (str/starts-with? after-body "Created by"))
                         following-title)
        excerpt-index (if subtitle-index (inc subtitle-index) following-title)
        excerpt (when (and new? (nil? front-matter)) (yaml-excerpt (get bodies excerpt-index)))
        excerpt-fields (yaml-fields excerpt)
        fields (or excerpt-fields (yaml-fields front-matter))
        front-html (if fields
                     (front-matter-html (when new? {}) fields)
                     (when front-matter (code-html "text" front-matter)))
        contents (keep-indexed
                  (fn [i block]
                    (when-not (or (= i title-index) (= i subtitle-index)
                                  (and excerpt-fields (= i excerpt-index)))
                      (markdown-block-html render-figure (if new? :module :page)
                                           (if new? :add :keep) block)))
                  bodies)
        sheet? (and new? module-identity)
        parts (concat ["<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"]
                      (when page-title [(str "<title>" (esc page-title) "</title>") (page-title-html page-title)])
                      (when-let [signature (or signature (when subtitle-index after-body))]
                        [(page-signature-html signature)])
                      (when sheet? [(module-sheet module-identity nil) "<section class=\"proposal in-place\">"])
                      (when (seq front-html) [front-html])
                      contents
                      (when sheet? ["</section>" "</article>"]))
        html (str (str/join "\n" (with-colour-key parts)) "\n" code)]
    (report-unused-figures! @number)
    html))

(defn- compared-blocks [render-figure old proposed]
  ;; Use the source lines as each block's identity, not its rendered HTML.
  ;; A changed block remains structurally intact on both sides (in particular
  ;; a diff can never cut a fence in the middle).
  (let [spelling #(pr-str (:lines (meta %)))
        ops (book-proposal/diff-ops (mapv spelling old) (mapv spelling proposed))
        items (mapv (fn [{:keys [sign b c]}] [sign (if (= sign :del) (old b) (proposed c))]) ops)
        render #(markdown-block-html render-figure :module %1 %2)
        pair (fn [[[kind-a a :as before] [kind-b b :as after]]]
               (or (when (= kind-a kind-b)
                     (case kind-b
                       :code (let [[old-lang old-lines] a [lang new-lines] b]
                               (when (and (= old-lang lang) (not (#{"mermaid" "figure"} lang))
                                          (not (markdown-languages lang)))
                                 (code-diff-html lang
                                                 (mapv (fn [{:keys [sign text]}]
                                                         [(if (= :keep sign) :ctx sign) text])
                                                       (book-proposal/diff-ops old-lines new-lines)))))
                       :heading (when-let [heading (paired-body before after)]
                                  (str "<div class=\"diff\">" (replacement-html heading) "</div>"))
                       (paired-body before after)))
                   (str (render :del before) "\n" (render :add after))))]
    (mapv (fn [[sign block]]
            (if (= sign :replace) (pair block) (render sign block)))
          (paired-runs items :del :add))))

(defn- module-comparison [{:keys [body front-matter landed module-identity signature]} code]
  (let [number (volatile! 0)
        render-figure (figure-renderer number)
        old-front (:front-matter landed)
        old-fields (yaml-fields old-front)
        new-fields (yaml-fields front-matter)
        front-html (if (and (or (nil? old-front) old-fields) (or (nil? front-matter) new-fields))
                     (front-matter-html (or old-fields {}) (or new-fields {}))
                     (str (when old-front (code-html "text" old-front "-"))
                          (when front-matter (code-html "text" front-matter "+"))))
        title (or module-identity "Module edit")
        parts (concat ["<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
                       (str "<title>" (esc title) "</title>") (page-title-html title)]
                      (when signature [(page-signature-html signature)])
                      ["<section class=\"proposal in-place\">"]
                      (when (seq front-html) [front-html])
                      (compared-blocks render-figure (markdown-blocks (:body landed)) (markdown-blocks body))
                      ["</section>"])]
    (report-unused-figures! @number)
    (str (str/join "\n" (with-colour-key parts)) "\n" code)))

(defn render-edit
  ([src code] (render-edit src code flush-para))
  ([src code read-root-paragraph]
  (let [images (volatile! *proposal-images*)
        nfig (or *shared-figure-counter* (volatile! 0))
        heading-where (volatile! nil)
        ;; the number of the proposal last opened, which a ruling card carries as its value
        proposal-number (volatile! nil)
        ;; Consecutive proposals to the same locations can share a sheet.
        proposal-locations (volatile! nil)
        {datom-title :title kind :kind :or {kind "Proposal"}}
        (book-check/source-presentation (book-check/source-lines src))
        bs (vec (blocks src read-root-paragraph))
        ;; the block after block i, past its `::: proposed` marker when it has one
        proposed-next? (fn [i] (= [:proposed] (get bs (inc i))))
        file-next? (fn [i] (let [[kind ls] (get bs (if (proposed-next? i) (+ i 2) (inc i)))]
                             (and (= :para kind) (str/starts-with? (first ls) "File: "))))
        render-fig (figure-renderer nfig)
        show-fig #(render-fig % :legacy)
        show-mermaid #(render-fig % :mermaid)
        module-figures (fn [drawing] {:drawing drawing :mermaid show-mermaid})
        out (atom [])
        target (volatile! nil)
        in-article (volatile! false)
        in-module (volatile! false)
        module-md (volatile! false)
        module-file (volatile! nil)
        ;; the view's module, `repo › path`, and whether the view creates it
        module-location (volatile! nil)
        module-new (volatile! false)
        take-proposal-image (fn [sign line]
                              (let [key [@module-location ({"+" :add "-" :del " " :keep} sign) line]
                                    remaining (get @images key)]
                                (when (seq remaining)
                                  (if (= 1 (count remaining))
                                    (vswap! images dissoc key)
                                    (vswap! images update key next))
                                  (first remaining))))
        ;; the modules a placeholder links to
        linked (into (set (keep (fn [b] (when (= :moved (first b)) (nth b 2))) bs))
                     (map second (re-seq inline-moved-mark-re src)))
        ;; whether the proposal being drawn declared itself proposed (`::: proposed`)
        declared-proposed (volatile! false)
        ;; whether a proposal into `names` (nil when its heading names no module) with this proposed state
        ;; goes on in the sheet still open: the proposal before it was into the same modules
        continues-sheet? (fn [names proposed?]
                           (boolean (and names @in-article (= names @proposal-locations) (= proposed? @declared-proposed))))
        ;; inside a proposal, or a new module's view, a signed line is a change
        in-change? (fn [] (or @in-article (and @in-module @module-new)))
        module-first (volatile! false)
        after-title (volatile! false)
        rulings (volatile! false)
        pending-close (volatile! false)
        record-open (volatile! false)
        glue (volatile! false)
        append! (fn [s] (swap! out conj s))
        extend-last! (fn [s] (swap! out #(conj (pop %) (str (peek %) s))))
        close-rulings (fn [early]
                        (when @rulings
                          (extend-last! "</li></ol></section>")
                          (vreset! rulings false)
                          (vreset! pending-close false)
                          (vreset! glue early)))
        close-record (fn []
                       (when @record-open
                         (extend-last! "</div>")
                         (vreset! record-open false)))
        emit (fn [s] (if (or @rulings @glue) (extend-last! s) (append! s)))
        emit-panels (fn [diff]
                      (if @record-open
                        (let [diff (str/replace-first diff "<div class=\"diff\">" "")
                              diff (if (str/ends-with? diff "</div>") (subs diff 0 (- (count diff) 6)) diff)]
                          (emit diff)
                          (close-record))
                        (when (not= "" diff) (emit diff))))
        render-prose
        (fn render-prose [i lines]
          ;; A heading that opens a block of module text is the heading alone; the rest of the block is a block of its own.
          (let [first-line (first lines)]
            (if (and (or @in-module *move-context*) (next lines)
                     (re-find #"^#{1,3} " first-line)
                     (not (re-find #"^#{2,3} Proposal " first-line))
                     (not (book-check/module-view-heading first-line)))
              (do (render-prose i [first-line])
                  (render-prose i (vec (rest lines))))
          (let [_ (vreset! module-first false)
              first-line (first lines)
              subtitle? (and @after-title (str/starts-with? (join-lines lines) "Created by"))
              _ (vreset! after-title false)
              text (join-lines lines)
              _ (when-let [m (re-find #"^File: `?([^`\s,]+)" text)] (vreset! target (m 1)))]
          (cond
            (and (or @in-module *move-context*) (str/starts-with? first-line "# "))
            (append! (str "<h3 class=\"module-title\">"
                          (inline (strip (subs first-line 2))) "</h3>"))

            (str/starts-with? first-line "# ")
            (let [title (strip (subs first-line 2))]
              (when-not *move-context*
                (append! "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">")
                (append! (str "<title>" (esc (or datom-title title)) "</title>"))
                (when (not= "Proposal" kind)
                  (append! (str "<meta name=\"book-kind\" content=\"" (str/lower-case kind) "\">")))
                (vreset! after-title true))
              (append! (str "<h1 class=\"book-title\">" (esc (or datom-title title)) "</h1>")))

            (and @in-module (str/starts-with? first-line "### ") (not (str/starts-with? first-line "### Proposal ")))
            (append! (str "<h4>" (inline (strip (subs first-line 4))) "</h4>"))

            (str/starts-with? first-line "### ")
            (do (close-rulings false)
                (when @in-module (append! "</article>") (vreset! in-module false))
                (close-record)
                (vreset! glue false)
                (vreset! target nil)
                (vreset! heading-where nil)
                (let [m (re-find #"(?U)^### Proposal (\d+): (.*)$" text)
                      names (some-> m (nth 2) proposal-module-locations)
                      continue? (continues-sheet? names (proposed-next? i))]
                  (when (and @in-article (not continue?)) (append! "</article>"))
                  (if m
                    (do (vreset! declared-proposed (proposed-next? i))
                        (vreset! proposal-number (m 1))
                        (vreset! proposal-locations names)
                        (when-not continue?
                          (append! (proposal-header (m 1) (m 2) false (proposed-next? i)))))
                    (append! (str "<h3>" (inline (strip (subs first-line 4))) "</h3>")))
                  (vreset! in-article (boolean (re-find #"(?U)^### Proposal " text)))))

            (re-find #"(?U)^## Proposal (\d+): (.*)$" text)
            (let [[_ n where] (re-find #"(?U)^## Proposal (\d+): (.*)$" text)]
              (close-rulings false)
              (close-record)
              (vreset! glue false)
              (vreset! target nil)
              (vreset! heading-where (when-not (file-next? i) (str/replace (strip where) "`" "")))
              (when @in-module (append! "</article>") (vreset! in-module false))
              (let [names (proposal-module-locations (strip where))
                    continue? (continues-sheet? names (proposed-next? i))]
                (when (and @in-article (not continue?)) (append! "</article>"))
                (vreset! declared-proposed (proposed-next? i))
                (vreset! proposal-number n)
                (vreset! proposal-locations names)
                (when-not continue?
                  (append! (proposal-header n (strip where) (not (file-next? i)) (proposed-next? i))))
                (vreset! in-article true)))

            (book-check/module-view-heading first-line)
            (let [{:keys [path new? revised-new?] :as view} (book-check/module-view-heading first-line)
                  location (book-check/module-location-text view)]
              (close-rulings false)
              (close-record)
              (vreset! glue false)
              (when @in-article (append! "</article>") (vreset! in-article false))
              (when @in-module (append! "</article>"))
              (append! (module-header view (when (linked location) (module-anchor location))))
              (vreset! module-md (str/ends-with? path ".md"))
              (vreset! module-file path)
              (vreset! module-location location)
              (vreset! module-new (and new? (not revised-new?)))
              (vreset! module-first true)
              (vreset! in-module true))

            ;; the closing Questions section: ordinary prose under its heading, outside every sheet
            (re-find questions-heading first-line)
            (do (close-rulings false)
                (close-record)
                (vreset! glue false)
                (when @in-article (append! "</article>") (vreset! in-article false))
                (when @in-module (append! "</article>") (vreset! in-module false))
                (append! "<h2>Questions</h2>"))

            (and @in-module (str/starts-with? first-line "## "))
            (do (close-rulings false)
                (close-record)
                (vreset! glue false)
                (append! (str "<h3>" (inline (strip (subs first-line 3))) "</h3>")))

            (str/starts-with? first-line "## ")
            (do (close-rulings false)
                (close-record)
                (vreset! glue false)
                (when @in-article (append! "</article>") (vreset! in-article false))
                (append! (str "<h2>" (inline (strip (subs first-line 3))) "</h2>")))

            ;; a part heading inside a proposal (a moved line's two modules) is a heading
            (and @in-article (re-find #"^#{4,6} " first-line))
            (let [[_ hs t] (re-find #"^(#{4,6}) (.*)$" first-line)
                  t (strip (str/replace t "`" ""))
                  h (str "h" (count hs))]
              (close-record)
              (vreset! heading-where t)
              (emit (str "<" h " class=\"part\"><code>" (esc t) "</code></" h ">")))

            (str/starts-with? first-line "File: `")
            (do (when (and @rulings @pending-close) (close-rulings true))
                (emit (file-line lines)))

            ;; a File line naming its target in words
            (and @in-article (str/starts-with? first-line "File: "))
            (do (when (and @rulings @pending-close) (close-rulings true))
                (emit (str "<p class=\"target\"><code>" (esc (strip (subs text 6))) "</code></p>")))

            ;; inside a proposal a signed line is shown only as a change
            (some #(table-at? (vec lines) %) (range (count lines)))
            (emit (apply str (map body-html (split-chunk lines))))

            ;; a bullet list outside a proposal; inside one, a leading - is a removal line
            (and (not @in-article) (re-find #"^[-*] " first-line))
            (emit (apply str (map body-html (split-chunk lines))))

            :else
            (if-let [m (do (when (str/starts-with? text "Ruling:") (close-record))
                           (re-find #"^\*\*(Destroy|Archive)\*\*(?U)\s*(.*)$" text))]
              (do (close-record)
                  (emit (cond-> (str "<div class=\"record " (str/lower-case (m 1)) "\">")
                          (not= "" (m 2)) (str "<p>" (inline (m 2)) "</p>")))
                  (vreset! record-open true))
              (if-let [items (seq (parse-list lines))]
                (let [start (ffirst items)
                      attr (cond-> (str " start=\"" start "\"")
                             (> start 1) (str " style=\"counter-reset:choice " (dec start) "\""))]
                  (emit (str "<ol class=\"choices\"" attr ">"
                             (apply str (map (fn [[_ t]] (str "<li>" (inline t) "</li>")) items))
                             "</ol>"))
                  (vreset! pending-close (not (str/ends-with? (rstrip (second (last items))) ":"))))
                (if (str/starts-with? text "Ruling, one number")
                  (do (close-rulings false)
                      (let [n @proposal-number]
                        (append! (str "<section class=\"rulings\"><ol><li" (when n (str " value=\"" n "\"")) "><p>" (inline text) "</p>")))
                      (vreset! rulings true)
                      (vreset! pending-close false))
                  (emit (str (if subtitle? "<p class=\"book-subtitle\">" "<p>") (inline text) "</p>")))))))
            )))
        ]
    (doseq [[i b] (map-indexed vector bs)]
      ;; an inline moved mark takes the shade of the proposal it stands in
      (binding [*inline-moved-state* (if (and (= "Review" kind) (not @declared-proposed)) "landed" "proposed")]
      (cond
        ;; a proposal in place: its added lines where they land
        (= :in-place-open (first b))
        (let [{:keys [number title]} (second b)]
          (vreset! declared-proposed (proposed-next? i))
          (vreset! proposal-number (str number))
          (append! (str "<section class=\"proposal in-place" (when (proposed-next? i) " proposed") "\">"
                        (when-not @module-location
                          (str "<header><h3>" (inline (or title (str "Proposal " number))) "</h3></header>"))))
          (vreset! in-article true))

        ;; the marker itself draws nothing: its proposal's heading took the class
        (= :proposed (first b))
        nil

        (= :in-place-close (first b))
        (do (close-record)
            (append! "</section>")
            (vreset! in-article false))

        (= :literal (first b))
        (emit (literal-html (second b)))

        (= :dependencies (first b))
        (let [ids (second b)]
          (emit (str "<section class=\"dependencies\"><div class=\"dependencies-label\">Dependencies</div>"
                     "<div class=\"diff\"><div class=\"add\"><p>"
                     (if (seq ids)
                       (str/join ", " (map #(str "<code>" (esc %) "</code>") ids))
                       "[]")
                     "</p></div></div></section>")))

        ;; a module's description, at the head of its view or proposal
        (= :description (first b))
        (emit (description-html (second b)))

        (= :shown (first b))
        (let [[_ repository path lines] b]
          (emit (shown-html repository path lines)))

        (= :move (first b))
        (let [[_ state from to body] b
              ;; the passage is built in order: its added lines, a heading among them,
              ;; under the addition margin in place of the move's own
              inner (binding [*shared-figure-counter* nfig *move-context* true]
                      (str/join "\n"
                                (for [[kind lines] (move-segments body)
                                      :let [html (render-edit (str/join "\n" lines) "")]
                                      :when (not (blank? html))]
                                  (if (= :added kind)
                                    (str "<div class=\"add\">" html "</div>")
                                    html))))]
          (emit (str "<section class=\"move move-" state "\"><header><h2>From "
                     (esc from) (when-not (and @in-module (= to @module-location)) (str " → To " (esc to)))
                     "</h2><span class=\"move-state\">"
                     (str/capitalize state) "</span></header>" inner "</section>")))

        ;; a placeholder: one small block in the move colour, linking the view the passage entered
        (= :moved (first b))
        (let [[_ state to] b]
          (emit (str "<section class=\"move move-" state " move-placeholder\"><p>Moved to "
                     "<a href=\"#" (module-anchor to) "\">" (esc to) "</a></p></section>")))

        (= :data-figure (first b))
        (let [[_ {:keys [sign] :as figure} line] b
              html (if (book-check/png-figure? figure)
                     (when-let [image (take-proposal-image " " line)] (*proposal-image-html* image))
                     (source-image-html figure))
              shown (if html [:fig html] [:p (if sign (subs line 2) line)])]
          (vreset! module-first false)
          (vreset! after-title false)
          (if sign
            (emit-panels (str "<div class=\"diff\">" (panel sign shown) "</div>"))
            (emit (body-html shown))))

        (= :fence (first b))
        (let [[_ raw-lang lines per-line] b
              md? (boolean (markdown-languages raw-lang))
              module-sheet? (and @module-md @module-first (not (in-change?)) (not (:bare (meta b)))
                                 (or md? (= raw-lang "text")))
              _ (vreset! module-first false)
              ;; A module view of a code file holds the file as it stands, in its language.
              code-file? (and @in-module (not @module-md) (not= raw-lang "figure"))
              lang (cond md? "text"
                         (and code-file? (= raw-lang "text")) (file-language @module-file)
                         :else raw-lang)]
          (binding [*validate-rendered-ethos* (and *validate-rendered-ethos*
                                                (not (and @in-module (not @in-article))))
                    *rendered-ethos-reference* (if (or @in-article *move-context*) *ethos-zero* *ethos-zero-real*)]
          (when (and @rulings @pending-close) (close-rulings true))
          (cond
            ;; A removed Mermaid fence is drawn under its removal margin.
            (and (in-change?) (removed-mermaid lang lines))
            (if *whole-module-replacement*
              (emit-panels (text-panels (removed-mermaid lang lines) true))
              (emit (str "<div class=\"diff\">"
                         (panel "-" [:fig (show-mermaid (removed-mermaid lang lines))]) "</div>")))

            ;; a figure proposed for the module it will live in: all + is added, all - removed
            (and (or (in-change?) (= raw-lang "mermaid")) (signed-figure lang lines))
            (let [[sign stripped] (signed-figure lang lines)]
              (emit (str "<div class=\"diff\">"
                         (panel sign [:fig ((if (= lang "mermaid") show-mermaid show-fig) stripped)])
                         "</div>")))

            (and (= lang "figure") (try (read-figure lines) (catch Exception _ nil)))
            (emit (show-fig lines))

            ;; a figure changed in some lines: the old figure whole under the removed margin,
            ;; then the new figure whole under the added margin
            (and (= raw-lang "mermaid") (book-check/changed-mermaid-sides lines))
            (let [[old new] (book-check/changed-mermaid-sides lines)]
              (emit (str "<div class=\"diff\">" (panel "-" [:fig (show-mermaid old)])
                         (panel "+" [:fig (show-mermaid new)]) "</div>")))

            ;; A whole module replacement can pair an old Mermaid fence with
            ;; newly added non-Mermaid text.  It is a textual replacement, not
            ;; a changed figure: never number or validate the obsolete drawing.
            (and (= raw-lang "mermaid")
                 (some #(str/starts-with? % "- ") lines)
                 (some #(str/starts-with? % "+ ") lines)
                 (not-any? #(and (str/starts-with? % "+ ")
                                 (re-find #"(?:flowchart|graph|sequenceDiagram|stateDiagram|classDiagram|erDiagram|journey|gantt|pie|gitGraph)\b"
                                          (subs % 2)))
                           lines))
            (emit-panels (text-panels lines true))

            ;; a Mermaid flowchart is a diagram: shown as its fig-N.svg
            (and (= raw-lang "mermaid") (some signed-line? lines))
            (do (*record-render-finding* "figure source retained" "mixed Mermaid change")
                (emit (literal-html lines)))

            (= raw-lang "mermaid")
            (emit (show-mermaid lines))

            ;; A diff fence is prose: its lines are text under their margins, unwrapped.
            ;; Only a fenced block inside it is code.
            (and (= raw-lang "diff") (not-any? #(re-find #"^(?:[+-] |  )?\s*```mermaid" %) lines))
            (emit-panels (binding [*figures* (module-figures show-mermaid)] (text-panels lines true)))

            ;; a proposal's unchanged lines, written outside a fence, are panels of the change
            (and per-line (not-any? signed-line? lines))
            (emit-panels (binding [*figures* (module-figures show-mermaid)] (text-panels lines true)))

            ;; A drawing takes its numbered SVG when present, otherwise keeps its source.
            (and (not md?) (not-any? signed-line? lines) (drawing? lines))
            (emit (show-fig lines))

            ;; A text fence in a moved block is the moved text word for word: its + and - lines
            ;; are its own words, not a change.
            (and *move-context* (= lang "text") (not md?) (not (diagram? lines)))
            (emit (code-html (target-lang @target) lines))

            ;; Checked only for being the file word for word; never parsed.
            ;; An Ethos file no current ethos-zero reads carries a tag.
            code-file?
            (emit (str (when (and (= lang "ethos") (not (ethos-readable? (str/join "\n" lines))))
                         "<p class=\"mlabel\">not read by current Ethos</p>")
                       (code-html lang lines)))

            (or (and module-sheet? (or md? (not (diagram? lines))))
                (and md? (or (not (in-change?)) (not-any? signed-line? lines))))
            (emit (str "<div class=\"markdown\">"
                       (binding [*figures* (module-figures show-fig)] (markdown-html lines)) "</div>"))

            (and (:bare (meta b)) @in-module (not-any? signed-line? lines)
                 (bare-code-language lines))
            (emit (code-html (bare-code-language lines) lines))

            (and (= lang "text") (not-any? signed-line? lines) (diagram? lines))
            (emit (show-fig lines))

            ;; Bare vertical arrow chains in old sheets have no box border.
            (and (:bare (meta b)) (not @in-article) (not @in-module) (bare-arrow-chain? lines))
            (emit (show-fig lines))

            (and (= lang "text") (not-any? signed-line? lines))
            ;; An unsigned fence that is no diagram is a block of code or file text: kept as written.
            (emit (code-html (target-lang @target) lines))

            ;; An unlabelled fence of signed lines that reads as Ethos or datom is code.
            (and (:bare (meta b)) (unsign-lines lines) (guess-code-language (unsign-lines lines)))
            (emit (signed-code-html (guess-code-language (unsign-lines lines)) lines))

            (= lang "text")
            (emit-panels (binding [*figures* (module-figures show-mermaid)]
                           (text-panels lines (= :per-line per-line)
                                        (when (and *proposal-images* @module-md (in-change?) (= :per-line per-line))
                                          take-proposal-image))))

            ;; Code written as a change: wholly added or removed takes one margin;
            ;; mixed, each side is highlighted whole and the lines interleave.
            :else
            (let [shown (if (= "" lang)
                          (or (some-> (unsign-lines lines) guess-code-language) "text")
                          lang)]
              (emit (or (signed-code-html shown lines) (code-html shown lines)))))))
        :else
        (render-prose i (second b)))))
    (doseq [[module sign line] (keys @images)]
      (*record-render-finding* "image placement unavailable" (str module " [" (name sign) "]: " line)))
    (close-rulings false)
    (close-record)
    (when @in-module (append! "</article>"))
    (when @in-article (append! "</article>"))
    (report-unused-figures! @nfig)
    (str (str/join "\n" (cond-> @out (not *move-context*) with-colour-key)) "\n" code))))

(defn- render-directory [directory {:keys [source images whole-module-replacement?]} code]
  (binding [*source-path* directory
            *proposal-images* (not-empty (group-by (juxt :module :sign :text) images))
            *changed-ethos-is-fragment* true
            *whole-module-replacement* whole-module-replacement?]
    (render-edit source code)))

(defn- probe-directory [directory root prior]
  (let [sink (atom (sorted-map))
        plan (book-proposal/directory-page directory root prior)
        code (slurp (str (fs/path script-dir "book-code.html")) :encoding "UTF-8")
        slots (binding [*figure-sink* sink
                        *record-render-finding* (fn [_ _])
                        *proposal-image-html* (fn [{:keys [slot]}]
                                                (str "<span data-proposal-image-slot=\"" slot "\"></span>"))]
                (render-directory directory plan code))]
    {:slots slots :images (:images plan) :manifest (:manifest plan) :figures @sink}))

(defn directory-figures
  "The figures the page of a proposal directory wants, {number {:lines :mermaid?}} in the
  builder's own numbering. Numbered SVGs are not read; the projection verifies
  the authored files and PNG placements when planning the drawings."
  ([directory] (directory-figures directory book-proposal/repository-root))
  ([directory root] (directory-figures directory root nil))
  ([directory root prior] (:figures (probe-directory directory root prior))))

(defn directory-page-faults
  "Check the source build, with numbered figures taken as present, and optionally the built artifact."
  ([directory artifact] (directory-page-faults directory artifact nil))
  ([directory artifact prior]
   (try
     (let [{:keys [slots images manifest]} (probe-directory directory book-proposal/repository-root prior)
           findings (book-check/check-built-page slots)]
       (if artifact
         (let [actual (try
                        (when (fs/regular-file? artifact) (slurp artifact :encoding "UTF-8"))
                        (catch java.io.IOException _ nil))]
           (if (and actual (not (blank? actual)))
             (into findings
                   (concat (book-check/check-built-page actual)
                           (book-check/check-publication-form manifest actual)
                           (book-check/check-proposal-artifact images slots actual)))
             (conj findings {:reason "proposal-artifact-unreadable-or-empty" :artifact artifact})))
         findings))
     (catch clojure.lang.ExceptionInfo e [{:reason (ex-message e)}])
     (catch java.io.IOException e [{:reason (ex-message e)}]))))

(defn read-text
  "Read a UTF-8 file with newlines normalised to \\n."
  [path]
  (str/replace (slurp (str path) :encoding "UTF-8") #"\r\n?" "\n"))

(defn- report-check! [context check]
  (try
    (when-let [findings (seq (check))]
      (report-finding! (str context " warning") (pr-str (vec findings))))
    (catch Exception e
      (report-finding! (str context " could not finish") (ex-message e)))))

(defn- render-module-edit [{:keys [body landed landed-read-failed?] :as page} code]
  (cond
    landed (try
             (module-comparison page code)
             (catch clojure.lang.ExceptionInfo error
               (*record-render-finding* "landed module comparison unavailable" (ex-message error))
               (markdown-page page code)))
    (:legacy? page) (render-edit (str/join "\n" body) code flush-para)
    :else (do (when-not landed-read-failed?
                (*record-render-finding* "landed module unavailable"
                                         "supply --landed-module to compare; showing the proposed Markdown"))
              (markdown-page page code))))

(def ^:private page-renderers
  {"Plain" markdown-page
   "NewModule" markdown-page
   "ModuleEdit" render-module-edit})

(defn- module-identity [name]
  (if-let [[_ kind topic version] (some->> (book-check/module-path name)
                                          (re-matches book-check/context-module)
                                          (re-matches #"([^/]+)/([^/]+)/([^/]+)\.md"))]
    (str "{ " (str/capitalize kind) " " topic " " version " }")
    (throw (ex-info (str "invalid module identity " (pr-str name)) {}))))

(defn build
  "Render Markdown with its front matter, optionally comparing it to a landed module."
  ([source code] (build source code {}))
  ([source code {:keys [new-module module landed-source landed-read-failed? creator drawer]}]
   (let [{:keys [type declared-type? edit-presentation] :as page} (read-page-source source)
         mode (cond
                declared-type? type
                new-module "NewModule"
                (or landed-source landed-read-failed?) "ModuleEdit"
                :else type)
         legacy? (and (not declared-type?) (not new-module) (not (or landed-source landed-read-failed?)) edit-presentation)
         contents #(update % :body source-comment-lines)
         page (cond-> (assoc (contents page) :type mode :legacy? legacy? :landed-read-failed? landed-read-failed?)
                (or new-module module) (assoc :module-identity (module-identity (or new-module module)))
                (and (= mode "ModuleEdit") landed-source) (assoc :landed (contents (read-page-source landed-source)))
                creator (assoc :signature (book-check/presentation-signature creator drawer)))]
     (str "<meta name=\"page-type\" content=\"" mode "\">\n"
          ((page-renderers mode) page code)))))

(defn- build-directory [directory root prior code]
  (let [{:keys [findings literal-source] :as page}
        (book-proposal/publication-page directory root prior)]
    (doseq [finding findings]
      (*record-render-finding* "proposal directory warning" finding))
    (if literal-source
      (str (literal-html (book-check/source-lines literal-source)) "\n" code)
      (render-directory directory page code))))

(defn- optional-prior [args]
  (try
    (book-proposal/prior-options args)
    (catch clojure.lang.ExceptionInfo error
      (*record-render-finding* "prior comparison unavailable" (ex-message error))
      nil)))

(defn- page-code [path]
  (try
    (read-text path)
    (catch java.io.IOException error
      (*record-render-finding* "page style unavailable" (ex-message error))
      "")))

(defn- markdown-options [args]
  (let [value (fn [option]
                (let [[_ value] (drop-while #(not= option %) args)]
                  (when (some #{option} args)
                    (when (or (nil? value) (str/starts-with? value "--"))
                      (throw (ex-info (str option " requires a value") {})))
                    value)))
        landed (value "--landed-module")
        comparison (when landed
                     (try {:landed-source (read-text landed)}
                          (catch java.io.IOException error
                            (*record-render-finding* "landed module could not be read"
                                                     (str landed ": " (ex-message error)))
                            {:landed-read-failed? true})))]
    (merge {:new-module (value "--new-module")
            :module (value "--module")
            :creator (value "--creator")
            :drawer (value "--drawer")}
           comparison)))

(defn- publish! [src-path out-path code-path args]
  (let [findings (volatile! [])
        directory? (fs/directory? src-path)
        html (binding [*record-render-finding* #(vswap! findings conj [%1 %2])
                       *record-ethos-finding* #(vswap! findings conj ["Ethos check warning" %])]
               (let [prior (optional-prior args)
                     code (page-code code-path)]
                 (if directory?
                   (build-directory src-path book-proposal/repository-root prior code)
                   (do (when prior
                         (*record-render-finding* "prior comparison unavailable"
                                                  "prior-proposal-requires-proposal-directory"))
                       (build (read-text src-path) code (markdown-options args))))))]
    (spit out-path html :encoding "UTF-8")
    (doseq [[context finding] @findings] (report-finding! context finding))
    (report-check! "built page check" #(book-check/check-built-page html))
    (when directory?
      (report-check! "proposal directory check" #(book-proposal/check-directory src-path book-proposal/repository-root)))))

(defn -main [& args]
  (let [args (vec args)]
    (when (< (count args) 2)
      (binding [*out* *err*]
        (println "usage: bb book-build.clj SOURCE.md|DIRECTORY OUT.html [--code book-code.html] [--figures DIR] [--ethos-zero REF] [--ethos-zero-real REF] [--prior-proposal STORE_DIRECTORY --prior-sha256 NAR_SRI] [--new-module TYPE:TOPIC:VERSION] [--landed-module LANDED.md] [--module TYPE:TOPIC:VERSION] [--creator MODEL --drawer MODEL]"))
      (System/exit 1))
    (let [[src-path out-path] args
          ci (.indexOf args "--code")
          code-path (if (>= ci 0)
                      (get args (inc ci))
                      (str (fs/path script-dir "book-code.html")))
          fi (.indexOf args "--figures")
          ei (.indexOf args "--ethos-zero")
          ri (.indexOf args "--ethos-zero-real")]
      (binding [*source-path* src-path
                *figures-dir* (when (>= fi 0) (get args (inc fi)))
                *ethos-zero* (if (>= ei 0) (get args (inc ei)) configured-ethos-zero)
                *ethos-zero-real* (if (>= ri 0) (get args (inc ri)) configured-ethos-zero)]
        (try
          (publish! src-path out-path code-path (drop 2 args))
          (catch clojure.lang.ExceptionInfo error
            (report-finding! "could not build" (ex-message error))
            (System/exit 1))
          (catch java.io.IOException error
            (report-finding! "could not build" (ex-message error))
            (System/exit 1)))))))


(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
