;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.module
  "A directory of shell scripts as hive-shape's IndexAnswer, and the sites of
   one indexed function as a RefsAnswer. The only namespace here that reads
   the filesystem.

   Addresses: a file's module is its root-relative path; its :script form is
   the node whose id IS that path (label \"Module\"), and a function's id is
   `<path>/<key>` (label \"Function\"). Edges:
     :imports  form -> the module id of a statically sourced file that exists
     :calls    form -> a function id, in its own file or a file it sources
     :usage    form -> \"program:<head>\" for an external program it runs"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-bash.imports :as im]
            [hive-shape-bash.index :as ix]
            [hive-shape-bash.refs :as refs]))

(def shell-names #{"sh" "bash" "dash" "ksh" "ash" "zsh"})

(defn shebang-shell?
  "True when `first-line` is a sh/bash-family shebang."
  [first-line]
  (boolean (when-let [[_ prog arg] (re-find #"^#!\s*(\S+)(?:\s+(\S+))?" (str first-line))]
             (let [base (last (str/split prog #"/"))]
               (or (shell-names base)
                   (and (= "env" base) (shell-names arg)))))))

(defn- first-line [^java.io.File f]
  (try (with-open [r (io/reader f)] (.readLine ^java.io.BufferedReader r))
       (catch Exception _ nil)))

(defn script-file?
  [^java.io.File f]
  (let [n (.getName f)]
    (and (.isFile f)
         (or (str/ends-with? n ".sh") (str/ends-with? n ".bash")
             (and (not (str/includes? n ".")) (shebang-shell? (first-line f)))))))

(defn- rel [root ^java.io.File f]
  (str (.relativize (.toPath (io/file root)) (.toPath f))))

(def skip-dirs
  "Directory names never entered: build output and vendored dependencies."
  #{"node_modules" "target" "zig-cache" "zig-out"})

(defn script-files
  "Root-relative paths of every shell script under `root`. Hidden entries at
   any depth, build and dependency directories (`skip-dirs`) and symlinked
   directories are not entered."
  [root]
  (let [walk (fn walk [^java.io.File d]
               (mapcat (fn [^java.io.File f]
                         (let [n (.getName f)]
                           (cond
                             (str/starts-with? n ".") nil
                             (.isDirectory f)
                             (when-not (or (skip-dirs n)
                                           (java.nio.file.Files/isSymbolicLink (.toPath f)))
                               (walk f))
                             (script-file? f) [f])))
                       (.listFiles d)))]
    (->> (walk (io/file root)) (map #(rel root %)) sort vec)))

(defn- resolve-source
  "The indexed file `path`, sourced from file `from`, names; or nil."
  [files from path]
  (let [dir  (str (.getParent (io/file (str "./" from))))
        cand [(str (.normalize (.toPath (io/file dir path))))
              (str (.normalize (.toPath (io/file path))))]]
    (some #(files (str/replace % #"^\./" "")) cand)))

(defn- file-entry [root files path]
  (let [text  (slurp (io/file root path))
        forms (ix/forms text)]
    {:path path :text text :forms forms
     :imports (keep #(when-let [t (resolve-source files path (:path %))] (assoc % :target t))
                    (im/form-imports text forms))}))

(defn module-name
  "The module address of the script at root-relative `path`: the path with
   `/` spelled `.`, so a qualified name `<module>/<function>` has one `/`."
  [path]
  (str/replace (str path) "/" "."))

(defn- form-id [path form] (if (= :script (:kind form)) path (str path "/" (:key form))))

(defn- node-of [path form]
  {:id (form-id path form)
   :label (if (= :script (:kind form)) "Module" "Function")
   :name (or (:name form) (last (str/split path #"/")))
   :module (module-name path) :file path
   :line (:line form) :end-line (:end-line form)
   :exported true :test false})

(defn- edges-of [by-path {:keys [path forms imports]}]
  (let [visible (into {} (for [t (cons path (map :target imports))
                               f (:forms (by-path t)) :when (:name f)]
                           [(:name f) (form-id t f)]))
        known   (set (keys visible))]
    (concat
     (for [i imports] {:from (form-id path (or (first (filter #(= (:form i) (:key %)) forms)) {:kind :script}))
                       :to (:target i) :rel :imports :line (:line i)})
     (for [f forms
           :let [{:keys [calls programs]} (refs/form-refs f known)]
           e (concat (map #(hash-map :to (visible %) :rel :calls :confidence 0.9) calls)
                     (map #(hash-map :to (str "program:" %) :rel :usage :confidence 1.0) programs))]
       (assoc e :from (form-id path f))))))

(defn index-module
  "Index every shell script under `root`. `{:probe? true}` answers
   `{:available? true}`: the tier needs no external tool."
  [root opts]
  (if (:probe? opts)
    {:available? true}
    (try
      (let [paths   (script-files root)
            files   (set paths)
            entries (mapv #(file-entry root files %) paths)
            by-path (into {} (map (juxt :path identity)) entries)
            nodes   (vec (for [{:keys [path forms]} entries f forms] (node-of path f)))
            edges   (vec (mapcat #(edges-of by-path %) entries))]
        {:root (str root) :language :bash :module nil
         :packages (mapv (fn [p] {:module (module-name p) :dir (or (.getParent (io/file p)) "") :name p
                                  :files 1 :test-files 0}) paths)
         :nodes nodes :edges edges :errors []
         :stats {:nodes (count nodes) :packages (count paths) :edges (count edges) :errors 0}})
      (catch Exception e {:error (ex-message e) :reason :index/threw}))))

(defn refs
  "Every site of the function `id` names (`<path>/<name>`, or
   `<module-name>/<name>`): its definition and the command heads naming it in
   its own file and in files that source it.
   Resolution is LEXICAL by name, so a same-named function in another file
   shares :use sites; each is reported at confidence 0.8, the definition at 1.0."
  [root id _opts]
  (let [i (some-> id (str/last-index-of "/"))]
    (if-not i
      {:error :refs/not-a-function-id :reason (str id " names a module, not a function")}
      (try
        (let [named (subs id 0 i)
              nm    (str/replace (subs id (inc i)) #"@\d+$" "")
              paths (script-files root)
              files (set paths)
              path  (or (files named) (first (filter #(= named (module-name %)) paths)) named)
              users (filter #(or (= % path)
                                 (some (fn [s] (= path (resolve-source files % (:path s))))
                                       (im/sources (slurp (io/file root %)))))
                            paths)
              sites (vec (for [p users
                               s (refs/name-sites (slurp (io/file root p)) nm)
                               :when (or (= p path) (= :use (:kind s)))]
                           (assoc s :file p :confidence (if (= :def (:kind s)) 1.0 0.8))))]
          (if (contains? files path)
            {:root (str root) :id (str id) :name nm :sites sites :errors []}
            {:error :refs/unknown-file :reason (str named " is not an indexed script")}))
        (catch Exception e {:error :refs/threw :reason (ex-message e)})))))
