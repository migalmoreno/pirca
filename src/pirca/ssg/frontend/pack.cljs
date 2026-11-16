(ns pirca.ssg.frontend.pack
  "Content pack loader.

  The build emits one gzipped EDN payload at a content-hashed URL, holding the
  site metadata, the post index, and the post bodies keyed by slug. This
  namespace fetches it, inflates it (pako), reads the EDN, and caches the
  decoded result in IndexedDB keyed by the pack hash so revisits and offline
  loads need no network."
  (:require
   ["pako" :as pako]
   [cljs.reader :as reader]))

(def ^:private db-name "pirca-pack")
(def ^:private store-name "packs")

(defn- open-db!
  "Open (or create) the pack cache database. Resolves with an IDBDatabase."
  []
  (js/Promise.
   (fn [resolve reject]
     (let [req (.open js/indexedDB db-name 1)]
       (set! (.-onupgradeneeded req)
             (fn [] (.createObjectStore (.-result req) store-name)))
       (set! (.-onsuccess req) #(resolve (.-result req)))
       (set! (.-onerror req) #(reject (.-error req)))))))

(defn- cache-get
  "Read the decoded payload for HASH from IndexedDB, or nil on miss/error."
  [hash]
  (-> (open-db!)
      (.then (fn [db]
               (js/Promise.
                (fn [resolve _]
                  (let [tx  (.transaction db #js [store-name] "readonly")
                        req (.get (.objectStore tx store-name) hash)]
                    (set! (.-onsuccess req) #(resolve (.-result req)))
                    (set! (.-onerror req) #(resolve nil)))))))
      (.catch (fn [_] nil))))

(defn- cache-put!
  "Store the decoded payload under HASH. Best-effort: failures are ignored."
  [hash payload]
  (-> (open-db!)
      (.then (fn [db]
               (let [tx (.transaction db #js [store-name] "readwrite")]
                 (.put (.objectStore tx store-name) payload hash))))
      (.catch (fn [_] nil))))

(defn- inflate ^js
  [^js u8]
  (pako/inflate u8))

(defn- fetch-pack!
  "Fetch the pack at URL, inflate it, and decode its EDN payload."
  [url]
  (-> (js/fetch url)
      (.then #(.arrayBuffer %))
      (.then #(js/Uint8Array. %))
      (.then inflate)
      (.then (fn [^js buf]
               (-> (.decode (js/TextDecoder.) buf)
                   reader/read-string)))))

(defn load!
  "Load the pack identified by {:url URL :hash HASH}.

  Returns a Promise resolving to the decoded payload. Serves from IndexedDB
  when the hash is already cached, otherwise fetches and caches it."
  [{:keys [url hash]}]
  (-> (if hash (cache-get hash) (js/Promise.resolve nil))
      (.then (fn [cached]
               (or cached
                   (-> (fetch-pack! url)
                       (.then (fn [payload]
                                (when hash (cache-put! hash payload))
                                payload))))))))
