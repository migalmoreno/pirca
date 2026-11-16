(ns pirca.ssg.frontend.spa
  "Generic full-SPA frontend.

  Boots from a single HTML shell, loads the content pack (see
  pirca.ssg.frontend.pack), and renders routes client-side with Reagent +
  Reitit.

  Routes are declared in config.edn under :builders/frontend/:routes as a
  (possibly nested) Reitit route tree whose nodes carry a :view reference:

    [[\"/blog\"
      [\"/:slug\" {:name :post :view #pirca/view amauta.templates/post-view}]]
     [\"/\" {:name :home :view #pirca/view amauta.templates/home-view}]]

  The build expands that tree with Reitit and serialises the flat [path data]
  pairs into the shell. The site supplies the actual components through
  pirca.ssg.frontend.core/configure-spa! as :components ({symbol component})
  and :layout (a symbol or component).

  Each view component receives {:payload PAYLOAD :params PATH-PARAMS}. Raw body
  HTML from the pack is injected via pirca.ssg.frontend.spa/raw-html."
  (:require
   [reagent.core :as r]
   [reagent.dom.client :as rdc]
   [reitit.frontend :as rf]
   [reitit.frontend.easy :as rfe]
   [pirca.ssg.frontend.pack :as pack]))

(defn raw-html
  "Hiccup for injecting raw (org-exported) HTML into a Reagent tree."
  [html]
  [:div {:dangerouslySetInnerHTML {:__html html}}])

(defn- shell-config
  "Read the config the shell injected into window.__PIRCA_CONFIG__."
  []
  (let [c (or (.-__PIRCA_CONFIG__ js/window) #js {})]
    {:pack-url  (.-pack c)
     :pack-hash (.-packHash c)
     :routes    (js->clj (or (.-routes c) #js []) :keywordize-keys true)}))

(defonce ^:private state
  (r/atom {:ready?  false
           :error   nil
           :payload nil
           :route   nil}))

(defn- build-router
  "Build a Reitit router from the expanded, flat route pairs produced by the
  build ([[path {:name .. :view \"ns/name\"}]]). Stringifies keys back to
  keywords/symbols as needed."
  [routes]
  (rf/router
   (mapv (fn [[path data]]
           [path (cond-> data
                   (:name data) (update :name keyword)
                   (:view data) (update :view symbol))])
         routes)))

(defn- resolve-component
  "Look up a view symbol in the site-provided :components map."
  [components sym]
  (get components sym))

(defn- layout-component
  "Resolve the configured layout (symbol or component) to a component fn."
  [{:keys [layout components]}]
  (cond
    (fn? layout)       layout
    (symbol? layout)   (resolve-component components layout)
    :else              nil))

(defn- view
  [{:keys [components] :as opts}]
  (let [{:keys [ready? error payload route]} @state]
    (cond
      error       [:div.error [:p "Failed to load content: " error]]
      (not ready?) [:div.loading [:p "Loading…"]]
      :else
      (let [vfn (some-> (get-in route [:data :view])
                        (resolve-component components))
            content (if vfn
                      [vfn {:payload payload
                            :params  (:path-params route)}]
                      [:div.not-found [:h1 "404"] [:h1 "Not found"]])
            layout  (layout-component opts)]
        (if layout [layout content] content)))))

(defn mount!
  "Load the content pack and start the SPA with OPTS.

  OPTS is {:components {symbol component} :layout symbol-or-component}."
  [opts]
  (let [{:keys [pack-url pack-hash routes]} (shell-config)
        router (build-router routes)
        el     (.querySelector js/document "#app")
        root   (rdc/create-root el)
        on-route (fn [match _] (swap! state assoc :route match))]
    (rdc/render root [view opts])
    (rfe/start! router on-route {:use-fragment false})
    (-> (pack/load! {:url pack-url :hash pack-hash})
        (.then (fn [payload]
                 (swap! state assoc :ready? true :payload payload)))
        (.catch (fn [e]
                  (swap! state assoc :error (or (.-message e) (str e))))))))
