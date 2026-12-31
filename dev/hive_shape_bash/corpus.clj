(ns hive-shape-bash.corpus
  "Differential check of the parser against bash itself over real scripts.

   clojure -X:corpus :root '\"..\"'

   Every shell script under `root` is parsed here and by `bash -n`. A script
   bash accepts and this parser reports a diagnostic for is a parser defect;
   those are listed."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-bash.parse :as p]))

(def ^:private skip-dirs #{"node_modules" "target" ".git" ".cpcache" ".shadow-cljs" "zig-cache" ".zig-cache"})

(defn- shell-script?
  [^java.io.File f]
  (and (.isFile f)
       (< (.length f) 400000)
       (or (str/ends-with? (.getName f) ".sh")
           (when (and (.canExecute f) (not (str/includes? (.getName f) ".")))
             (with-open [r (io/reader f)]
               (let [l (try (.readLine r) (catch Exception _ nil))]
                 (boolean (and l (re-find #"^#!.*\b(ba)?sh\b" l)))))))))

(defn scripts
  "Shell scripts under `root`, build and dependency directories skipped."
  [root]
  (let [walk (fn walk [^java.io.File d depth]
               (when (< depth 8)
                 (mapcat (fn [^java.io.File f]
                           (cond
                             (java.nio.file.Files/isSymbolicLink (.toPath f)) nil
                             (.isDirectory f) (when-not (skip-dirs (.getName f)) (walk f (inc depth)))
                             (shell-script? f) [f]))
                         (.listFiles d))))]
    (vec (walk (io/file root) 0))))

(defn check
  "{:file :bash-ok? :diagnostics} for one script."
  [^java.io.File f]
  (let [text (slurp f)
        r    (p/parse text)]
    {:file        (str f)
     :bash-ok?    (zero? (:exit (sh/sh "bash" "-n" (str f))))
     :diagnostics (mapv #(merge % (p/line-col text (:offset %))) (:diagnostics r))}))

(defn report
  [{:keys [root limit] :or {root ".." limit 40}}]
  (let [rs       (mapv check (scripts root))
        accepted (filter :bash-ok? rs)
        clean    (filter (comp empty? :diagnostics) accepted)
        dirty    (remove (comp empty? :diagnostics) accepted)]
    (println "scripts" (count rs) "| bash accepts" (count accepted)
             "| parsed clean" (count clean)
             (format "| %.1f%%" (if (seq accepted) (* 100.0 (/ (count clean) (count accepted))) 100.0)))
    (doseq [{:keys [file diagnostics]} (take limit dirty)]
      (println file)
      (doseq [d (take 3 diagnostics)]
        (println "  " (:line d) ":" (:col d) (:message d))))
    (shutdown-agents)))
