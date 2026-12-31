;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.index
  "Shell text -> its addressable forms.

   (forms text) => [form]

   One :function form per function definition, wherever it is defined, and
   one :script form for the file itself, first in the vector:
     {:kind :function|:script
      :name string|nil      nil for the :script form
      :key  string          unique within the file: the name, or name@line
                            for a redefinition; \"\" for the :script form
      :line n :end-line n   1-based, inclusive
      :span [start end]     character offsets
      :src string           the form's own text
      :body [command]       the commands the form runs itself: a function's
                            body, or the top-level items that are not
                            function definitions}
   Pure and total."
  (:require [clojure.string :as str]
            [hive-shape-bash.parse :as p]))

(defn- children
  "Every map or vector directly inside `x`."
  [x]
  (cond
    (map? x)        (filter coll? (vals x))
    (sequential? x) (filter coll? x)
    :else           nil))

(defn function-nodes
  "Every :function node in `ast`, outermost first, in source order."
  [ast]
  (->> (tree-seq coll? children ast)
       (filter #(and (map? %) (= :function (:type %)) (:name %) (:span %)))
       (sort-by (comp first :span))
       vec))

(defn- end-line
  "Line of the last character before offset `end`."
  [text start end]
  (:line (p/line-col text (max start (dec end)))))

(defn- function-form
  [text node]
  (let [[s e] (:span node)]
    {:kind     :function
     :name     (:name node)
     :line     (:line (p/line-col text s))
     :end-line (end-line text s e)
     :span     [s e]
     :src      (subs text s (min e (count text)))
     :body     [(:body node)]}))

(defn- top-level-function?
  [item]
  (let [{:keys [first rest]} (:node item)
        stages (:stages first)]
    (and (empty? rest) (= 1 (count stages)) (= :function (:type (clojure.core/first stages))))))

(defn- script-form
  [text ast]
  (let [n (count text)]
    {:kind     :script
     :name     nil
     :key      ""
     :line     1
     :end-line (max 1 (end-line text 0 n))
     :span     [0 n]
     :src      text
     :body     [{:type :list :items (vec (remove top-level-function? (:items ast)))}]}))

(defn- keyed
  "Give each function form a :key unique within the file."
  [fforms]
  (first
   (reduce (fn [[acc seen] f]
             (let [k (if (seen (:name f)) (str (:name f) "@" (:line f)) (:name f))]
               [(conj acc (assoc f :key k)) (conj seen (:name f))]))
           [[] #{}]
           fforms)))

(defn forms
  "The forms of shell text `text`: the :script form, then every function."
  [text]
  (let [text (str text)
        ast  (:ok (p/parse text))]
    (into [(script-form text ast)]
          (keyed (mapv #(function-form text %) (function-nodes ast))))))

(defn form-at
  "The innermost :function form whose first line is `line`, else nil."
  [fs line]
  (last (filter #(and (= :function (:kind %)) (= line (:line %))) fs)))

(defn line-count
  "Number of lines in `text`, a trailing newline not opening another."
  [text]
  (count (str/split-lines (str text))))
