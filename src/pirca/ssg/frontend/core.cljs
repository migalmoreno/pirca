(ns pirca.ssg.frontend.core
  "Frontend entry point (shadow :init-fn).

  Dispatches on the mode advertised by the host page (window.__PIRCA_MODE__):

    :static - per-page HTML; activate the repo viewer/clone widget in place
    :spa    - single shell; boot the client-side router over the content pack

  In :spa mode the site supplies its templates/layout through configure-spa!
  before mount-root runs (e.g. via a shadow :preloads namespace)."
  (:require
   [pirca.ssg.frontend.repo :as repo]
   [pirca.ssg.frontend.spa :as spa]))

(defonce ^:private spa-opts (atom nil))

(defn configure-spa!
  "Site hook: supply the components the SPA routes resolve to.

  OPTS is {:components {<symbol> <reagent-component>} :layout <symbol-or-component>}.
  The keys must match the view symbols declared in config.edn under
  :builders/frontend/:routes. Call this before mount-root (a shadow :preloads
  namespace is the usual place)."
  [opts]
  (reset! spa-opts opts))

(defn- spa-mode?
  []
  (= "spa" (some-> js/window .-__PIRCA_MODE__)))

(defn ^:dev/after-load mount-root
  []
  (if (spa-mode?)
    (spa/mount! @spa-opts)
    (repo/mount-root)))
