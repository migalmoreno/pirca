(ns pirca.ssg.builders.shell
  "SPA shell builder: writes the single index.html that boots the client-side
  app, plus the Cloudflare Pages _redirects rule and a 404.html fallback.

  Only active in :spa mode. It depends on the pack builder (to know which pack
  the client should fetch) and on the frontend builder options (routes, layout,
  styles, script path)."
  (:require
   [clojure.string :as str]
   [hiccup2.core :as h]
   [integrant.core :as ig]
   [reitit.core :as rf]
   [pirca.ssg.config :as config]
   [pirca.ssg.core :as core]))

(defn- json-str
  "Minimal JSON serializer for the shell config (strings, maps, vectors, nil)."
  [x]
  (cond
    (nil? x)    "null"
    (string? x) (str \" (str/replace x "\"" "\\\"") \")
    (keyword? x) (json-str (name x))
    (symbol? x) (json-str (str x))
    (map? x)    (str "{"
                     (str/join ","
                               (map (fn [[k v]]
                                      (str (json-str (if (keyword? k)
                                                       (name k)
                                                       (str k)))
                                           ":" (json-str v)))
                                    x))
                     "}")
    (sequential? x) (str "[" (str/join "," (map json-str x)) "]")
    :else       (json-str (str x))))

(defn- frontend-opts [config]
  (config/opts config :builders :frontend))

(defn- script-url [config]
  (let [opts (frontend-opts config)
        path (get opts :output-path "/assets/js")]
    (str path "/main.js")))

(defn- styles [config]
  (get (frontend-opts config) :styles []))

(defn- expand-routes
  "Normalise the (possibly nested) Reitit route tree into flat [path data]
  pairs and stringify the :view symbol so the result is JSON-encodable."
  [routes]
  (when (seq routes)
    (mapv (fn [[path data]]
            [path (cond-> data
                    (:view data) (update :view str))])
          (rf/routes (rf/router routes)))))

(defn- shell-config [config pack]
  {:pack     (:path pack)
   :packHash (:hash pack)
   :routes   (expand-routes (get (frontend-opts config) :routes []))
   :layout   (some-> (get (frontend-opts config) :layout) str)})

(defn- shell-html
  [config pack]
  (let [{:keys [title]} (:site config)]
    (str
     "<!doctype html>"
     (h/html
      [:html
       [:head
        [:meta {:charset "utf-8"}]
        [:meta {:name "viewport"
                :content "width=device-width,initial-scale=1"}]
        [:title (or title "")]
        (for [href (styles config)]
          [:link {:rel "stylesheet" :href href}])]
       [:body
        [:div#app]
        [:script (h/raw (str "window.__PIRCA_MODE__=" (json-str "spa")
                             ";window.__PIRCA_CONFIG__="
                             (json-str (shell-config config pack))
                             ";"))]
        [:script {:src (script-url config) :defer true}]]]))))

(defmethod ig/init-key ::builder
  [_ {:keys [config output pack]}]
  (when (config/spa? config)
    (let [file (get (frontend-opts config) :shell "index.html")
          html (shell-html config pack)]
      (core/write-artifacts!
       output
       [{:path file :content html}
        {:path "404.html" :content html}
        {:path "_redirects" :content "/* /index.html 200\n"}]))))
