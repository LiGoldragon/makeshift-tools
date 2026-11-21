(ns book-bundle
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str])
  (:import [java.nio.file Files LinkOption]
           [java.security MessageDigest]
           [java.util Arrays HexFormat]))

(def limit-option "--bundle-limits")
(def page-name "index.html")
(def manifest-name "manifest.json")

(defn- refuse [reason facts]
  (throw (ex-info (str "book-bundle-" reason " " (pr-str facts)) facts)))

(defn limits [options]
  (let [option (some #(= limit-option %) options)]
    (when option
      (let [pairs (partition-all 2 options)
            flags (map first pairs)
            arguments (into {} (map vec) (filter #(= 2 (count %)) pairs))
            values (some->> (get arguments limit-option) (#(str/split % #"," -1))
                            (mapv parse-long))]
        (when-not (and (every? #(= 2 (count %)) pairs)
                       (= (count flags) (count (distinct flags)))
                       (every? #{limit-option "--prior-proposal" "--prior-sha256"} flags)
                       (= 4 (count values)) (every? #(and % (pos? %)) values))
          (refuse "options-require-page-binary-files-total-byte-limits" {}))
        (zipmap [:page :binary :files :total] values)))))

(defn image-name [{:keys [slot]}]
  (str "image-" slot ".png"))

(defn- sha256 [bytes]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes)))

(defn- describe-file [{:keys [path kind bytes]}]
  (array-map :path path :kind kind :bytes (alength ^bytes bytes) :sha256 (sha256 bytes)))

(defn- payload-size! [limits files]
  (let [size (reduce + (map :bytes files))]
    (doseq [{:keys [path kind bytes]} files]
      (when (> bytes (get limits kind))
        (refuse "file-over-limit" {:path path :bytes bytes :limit (get limits kind)})))
    (when (> (count files) (:files limits))
      (refuse "file-count-over-limit" {:files (count files) :limit (:files limits)}))
    (when (> size (:total limits))
      (refuse "total-over-limit" {:bytes size :limit (:total limits)}))
    size))

(defn prepare [limits page images]
  (let [entries (into [{:path page-name :kind :page :bytes (.getBytes ^String page "UTF-8")}]
                      (map #(array-map :path (image-name %) :kind :binary :bytes (:bytes %))) images)
        files (mapv describe-file entries)
        total (payload-size! limits files)
        manifest (array-map :page page-name :files files :totalBytes total)
        metadata {:path manifest-name
                  :bytes (.getBytes (str (json/generate-string manifest {:pretty true}) "\n") "UTF-8")}]
    (conj entries metadata)))

(defn check-page! [page]
  (let [document (org.jsoup.Jsoup/parse page)
        references (.select document "[href], [src], [srcset], [poster], [action], [data]")]
    (when (or (seq (.select document "base,iframe,object,embed,script[src],meta[http-equiv],link"))
              (some (fn [node]
                      (or (some #(.hasAttr node %) ["srcset" "poster" "action" "data"])
                          (and (.hasAttr node "href") (not (str/starts-with? (.attr node "href") "#")))
                          (and (.hasAttr node "src")
                               (not (and (= "img" (.tagName node))
                                         (re-matches #"image-[0-9]+\.png" (.attr node "src")))))))
                    references))
      (refuse "unsupported-page-reference" {}))))


(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn write-new! [directory entries]
  (let [directory (fs/normalize (fs/absolutize directory))
        parent (fs/parent directory)]
    (when (or (not= parent (fs/real-path parent)) (Files/exists directory no-follow))
      (refuse "output-needs-new-directory-in-canonical-parent" {:path (str directory)}))
    (fs/create-dir directory)
    (try
      (doseq [{:keys [path bytes]} entries]
        (with-open [out (java.io.FileOutputStream. (str (fs/path directory path)))]
          (.write out ^bytes bytes)))
      (catch Exception failure
        (fs/delete-tree directory)
        (throw failure)))))

(defn verify! [directory limits entries]
  (let [directory (fs/normalize (fs/absolutize directory))]
    (when-not (and (Files/isDirectory directory no-follow) (= directory (fs/real-path directory)))
      (refuse "unavailable-or-noncanonical-directory" {:path (str directory)}))
    (let [members (set (map (comp str fs/file-name) (fs/list-dir directory)))
          expected (set (map :path entries))]
      (when-not (= members expected)
        (refuse "membership-mismatch" {:expected (sort expected) :actual (sort members)})))
    (let [actual (mapv (fn [{:keys [path kind]}]
                         (let [file (fs/path directory path)]
                           (when-not (Files/isRegularFile file no-follow)
                             (refuse "not-a-regular-file" {:path path}))
                           {:path path :kind kind :bytes (Files/size file)}))
                       entries)]
      (payload-size! limits (filter :kind actual))
      (doseq [[{:keys [path bytes]} verified] (map vector entries actual)]
        (when (or (not= (alength ^bytes bytes) (:bytes verified))
                  (not (with-open [input (Files/newInputStream (fs/path directory path) no-follow)]
                         (Arrays/equals ^bytes bytes ^bytes (.readNBytes input (inc (alength ^bytes bytes)))))))
          (refuse "content-mismatch" {:path path}))))))
