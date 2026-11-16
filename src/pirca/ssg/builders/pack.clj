(ns pirca.ssg.builders.pack
  "Content pack builder: serializes every post into a single, gzipped, opaque
  EDN payload written to the output directory. The payload carries the post
  index (metadata) and bodies (org-exported HTML), so a client can inflate it
  once at runtime and render the whole site without per-page static files.

  The builder's component value is {:path PATH :hash HASH}, so a shell or
  layout component can reference it to know which pack a client should fetch."
  (:require
   [clojure.string :as str]
   [integrant.core :as ig]
   [pirca.ssg.config :as config]
   [pirca.ssg.core :as core]
   [pirca.ssg.post :as post]))

(def ^:private hash-length 12)

(defn- index-entry
  "Small, client-facing projection of a post used for lists/routing."
  [p]
  (cond-> {:slug  (post/post-slug p)
           :title (post/post-title p)
           :date  (str (post/post-date p))
           :tags  (vec (post/post-tags p))
           :kind  (if (post/post-ref p :projects) :project :blog)}
    (post/post-ref p :repo-name) (assoc :repo-name (post/post-ref p :repo-name))
    (post/post-ref p :synopsis)  (assoc :synopsis (post/post-ref p :synopsis))
    (post/post-ref p :license)   (assoc :license (post/post-ref p :license))))

(defn payload
  "Build the pack payload map from SITE metadata and POSTS."
  [site posts]
  {:site   (select-keys site [:title :fullname :email])
   :index  (mapv index-entry posts)
   :bodies (into {}
                 (map (fn [p] [(post/post-slug p) (post/post-content p)]))
                 posts)})

(defn- gzip
  ^bytes [^bytes body]
  (let [bos (java.io.ByteArrayOutputStream.)
        gz  (java.util.zip.GZIPOutputStream. bos)]
    (.write gz body)
    (.finish gz)
    (.close gz)
    (.toByteArray bos)))

(defn- sha1-hex
  [^bytes body]
  (let [md (java.security.MessageDigest/getInstance "SHA-1")
        ds (.digest md body)]
    (->> ds
         (map #(format "%02x" (bit-and % 0xff)))
         (apply str)
         (subs 0 hash-length))))

(defn pack-bytes
  "Serialize SITE and POSTS into gzipped EDN bytes."
  [site posts]
  (-> (pr-str (payload site posts))
      (.getBytes "UTF-8")
      gzip))

(defn- output-path
  "Insert HASH before the pack extension: content.pack -> content.<hash>.pack."
  [file hash]
  (let [base (str/replace file #"\.[^./]+$" "")]
    (str base "." hash ".pack")))

(defmethod ig/init-key ::builder
  [_ {:keys [config output posts]}]
  (when (and (config/enabled? config :builders :pack)
             (config/spa? config))
    (let [{:keys [file]} (config/opts config :builders :pack)
          site           (select-keys (:site config)
                                      [:title :fullname :email])
          packed         (pack-bytes site posts)
          hash           (sha1-hex packed)
          path           (output-path (or file "content.pack") hash)]
      (core/write-artifacts! output [{:path path :content packed}])
      {:path (str "/" path) :hash hash})))
