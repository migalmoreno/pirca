(ns pirca.ssg.builders.github
  "Mirrors project repos to GitHub via the gh CLI."
  (:require
   [clojure.set :as set]
   [clojure.string :as str]
   [pirca.ssg.process :as process]))

(defn setup-git-auth!
  "Configure git to authenticate to GitHub via the gh CLI (GH_TOKEN)."
  []
  (process/shell "gh" "auth" "setup-git"))

(defn update-profile!
  "Set the authenticated GitHub account's display name and external link."
  [fullname domain]
  (process/shell "gh"
                 "api"
                 "--method"
                 "PATCH"
                 "user"
                 "-f"
                 (str "name=" fullname)
                 "-f"
                 (str "blog=https://" domain)))

(defn- repo-exists?
  [owner repo-name]
  (-> (process/capture "gh" "repo" "view" (str owner "/" repo-name))
      :exit
      zero?))

(defn- create-repo!
  [owner repo-name]
  (process/shell "gh" "repo" "create" (str owner "/" repo-name) "--public"))

(defn- sync-settings!
  [owner repo-name synopsis actions? no-metrics?]
  (process/shell "gh"
                 "api"
                 "--method"
                 "PUT"
                 (str "repos/" owner "/" repo-name "/actions/permissions")
                 "-F"
                 (str "enabled=" (boolean actions?)))
  (apply process/shell
         "gh"
         "repo"
         "edit"
         (str owner "/" repo-name)
         "--description"
         synopsis
         (cond-> []
           no-metrics? (conj "--enable-issues=false"
                             "--enable-wiki=false"
                             "--enable-projects=false")))
  (when no-metrics?
    (process/shell "gh"
                   "api"
                   "--method"
                   "PATCH"
                   (str "repos/" owner "/" repo-name)
                   "-F"
                   "has_pull_requests=false")))

(defn- current-topics
  [owner repo-name]
  (->> (process/capture "gh" "repo" "view" (str owner "/" repo-name)
                        "--json" "repositoryTopics"
                        "--jq" ".repositoryTopics[].name")
       :out
       str/split-lines
       (remove str/blank?)
       set))

(defn- sync-topics!
  [owner repo-name tags]
  (let [current   (current-topics owner repo-name)
        desired   (set tags)
        to-add    (set/difference desired current)
        to-remove (set/difference current desired)]
    (when (seq to-add)
      (process/shell "gh" "repo" "edit" (str owner "/" repo-name)
                     "--add-topic" (str/join "," to-add)))
    (when (seq to-remove)
      (process/shell "gh" "repo" "edit" (str owner "/" repo-name)
                     "--remove-topic" (str/join "," to-remove)))))

(defn wipe-stars!
  [owner repo-name]
  (println "Wiping stars and watchers for" repo-name)
  (process/shell "gh" "repo" "edit" (str owner "/" repo-name)
                 "--visibility" "private"
                 "--accept-visibility-change-consequences")
  (process/shell "gh" "repo" "edit" (str owner "/" repo-name)
                 "--visibility" "public"
                 "--accept-visibility-change-consequences"))

(defn ensure-repo!
  "Create owner/repo-name on GitHub if it doesn't exist, then bring its
  description, issues, wiki, projects, and Actions settings in sync.
  actions? controls whether GitHub Actions is enabled for the repo. The repo's
  GitHub topics are reconciled with github-topics (added/removed via a diff
  against the repo's current topics), since gh only exposes additive and
  subtractive topic edits, not a replace-all. A missing github-topics clears
  all topics, mirroring config as the source of truth.

  When no-metrics? is true, the repo's social features are torn down: issues,
  pull requests, wiki, and projects are disabled, and its stars and watchers are
  erased (see wipe-stars!)."
  [owner repo-name synopsis actions? github-topics no-metrics?]
  (when-not (repo-exists? owner repo-name)
    (create-repo! owner repo-name))
  (sync-settings! owner repo-name synopsis actions? no-metrics?)
  (when no-metrics?
    (wipe-stars! owner repo-name))
  (sync-topics! owner repo-name (or github-topics [])))

(defn remove-followers!
  []
  (doseq [follower (->> (process/capture "gh" "api" "--paginate"
                                         "user/followers"
                                         "--jq" ".[].login")
                        :out
                        str/split-lines
                        (remove str/blank?))]
    (println "Removing follower" follower)
    (process/shell "gh" "api" "--method" "PUT"
                   (str "user/blocks/" follower))
    (process/shell "gh" "api" "--method" "DELETE"
                   (str "user/blocks/" follower))))

(defn- list-repos
  [owner]
  (->> (process/capture "gh" "repo" "list" owner "--limit" "1000"
                        "--json" "name" "--jq" ".[].name")
       :out
       str/split-lines
       (remove str/blank?)
       set))

(defn prune-repos!
  "Delete every repo owned by owner that isn't in KEEP (the set of repo-names
  declared in config.edn), so the GitHub account stays a pure mirror of the
  site. Requires a token with the delete_repo scope."
  [owner keep]
  (doseq [repo-name (set/difference (list-repos owner) (set keep))]
    (println "Deleting stale GitHub repo" repo-name)
    (process/shell "gh" "repo" "delete" (str owner "/" repo-name) "--yes")))

(defn push-branch!
  "Force-push git-dir's current branch to owner/repo-name on GitHub under
  that same branch name, rather than mirroring every local ref (e.g. the
  internal `public` bookkeeping branch used by the publish builder)."
  [git-dir owner repo-name]
  (let [branch (-> (process/capture "git" "-C" git-dir "symbolic-ref" "--short"
                                    "HEAD")
                   :out
                   str/trim)]
    (process/shell "git"
                   "-C"
                   git-dir
                   "push"
                   "--force"
                   (str "https://github.com/" owner "/" repo-name ".git")
                   (str "refs/heads/" branch ":refs/heads/" branch))))
