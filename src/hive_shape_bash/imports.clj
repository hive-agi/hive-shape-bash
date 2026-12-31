;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.imports
  "A script's dependency declarations: `source f` and `. f`.

   (sources text) => [{:path :line :span :top-level?}]
   (edit-imports text ImportOps) => {:ok text} | {:error :reason}

   Only a STATIC path word counts; `source \"$DIR/x.sh\"` names no file
   until run time and is not reported."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as ls]
            [hive-shape-bash.parse :as p]
            [hive-shape-bash.word :as w]))

(def source-heads #{"source" "."})

(defn- simple-nodes
  [ast]
  (filter #(and (map? %) (= :simple (:type %)))
          (tree-seq coll? #(if (map? %) (filter coll? (vals %)) (filter coll? %)) ast)))

(defn- source-path
  "The static path a :simple node sources, or nil."
  [node]
  (let [[h a] (:words node)]
    (when (and h a (source-heads (w/bare h)) (w/static? a))
      (let [s (w/word-str a)] (when-not (str/blank? s) s)))))

(defn- top-level-spans
  "Spans of the simple commands that are, alone, a top-level item."
  [ast]
  (into #{}
        (keep (fn [{:keys [node]}]
                (let [stages (get-in node [:first :stages])]
                  (when (and (empty? (:rest node)) (= 1 (count stages))
                             (= :simple (:type (first stages))))
                    (:span (first stages))))))
        (:items ast)))

(defn sources
  "Every static `source`/`.` target in `text`, in source order."
  [text]
  (let [text (str text)
        ast  (:ok (p/parse text))
        tops (top-level-spans ast)]
    (->> (simple-nodes ast)
         (keep (fn [n]
                 (when-let [path (source-path n)]
                   {:path path
                    :line (:line (p/line-col text (first (:span n))))
                    :span (:span n)
                    :top-level? (contains? tops (:span n))})))
         (sort-by (comp first :span))
         vec)))

(defn imported
  "Every static path `text` sources, distinct, in source order."
  [text]
  (vec (distinct (map :path (sources text)))))

(defn- own-line?
  "True when the command at `span` is the only thing on its line."
  [text [s e]]
  (let [ls (str/split-lines text)
        {:keys [line]} (p/line-col text s)]
    (= (str/trim (subs text s e)) (str/trim (get ls (dec line) "")))))

(defn- drop-paths
  [text paths]
  (let [gone  (set paths)
        lines (set (keep #(when (and (gone (:path %)) (:top-level? %) (own-line? text (:span %)))
                            (:line %))
                         (sources text)))]
    (if (empty? lines)
      text
      (->> (str/split text #"\n" -1)
           (keep-indexed (fn [i l] (when-not (lines (inc i)) l)))
           (str/join "\n")))))

(defn- quote-path
  [path]
  (if (re-matches #"[A-Za-z0-9_./@%+=:,~-]+" path)
    path
    (str "'" (str/replace path "'" "'\\''") "'")))

(defn- add-paths
  [text paths]
  (let [wanted (remove (set (imported text)) (distinct paths))]
    (if (empty? wanted)
      text
      (let [ls*  (vec (str/split text #"\n" -1))
            last-src (some->> (sources text) (filter :top-level?) last :line)
            at   (cond last-src last-src
                       (str/starts-with? text "#!") 1
                       :else 0)
            new  (mapv #(str "source " (quote-path %)) wanted)]
        (str/join "\n" (concat (subvec ls* 0 (min at (count ls*))) new
                               (subvec ls* (min at (count ls*)))))))))

(defn edit-imports
  "Apply ImportOps `ops` to `text`: `:remove` drops top-level `source`/`.`
   lines naming a path, `:add` appends `source path` after the last one."
  [text ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    {:ok (-> (str text) (drop-paths (:remove ops)) (add-paths (:add ops)))}))

(defn form-imports
  "`sources` of `text`, each tagged with the :key of the innermost form of
   `forms` (index/forms) that contains it."
  [text forms]
  (let [fns (filter #(= :function (:kind %)) forms)]
    (mapv (fn [{[s] :span :as imp}]
            (let [owner (last (filter (fn [{[a b] :span}] (<= a s (dec b))) fns))]
              (assoc imp :form (if owner (:key owner) ""))))
          (sources text))))
