;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.refs
  "What a form refers to, and where a function's name occurs. Pure.

   (form-refs form known)  => {:calls [name] :programs [head]}
     `known` is the set of function names visible to the form: those defined
     in its file and in the files it sources. A head in `known` is a call;
     any other static head that is not a shell builtin or keyword is an
     external program. Wrappers (`sudo`, `env`, `timeout` ...) are removed
     first, so `sudo f` calls f.
   (name-sites text name)  => [{:line :col :end-col :kind :def|:use :text}]"
  (:require [clojure.string :as str]
            [hive-shape-bash.effects :as fx]
            [hive-shape-bash.index :as ix]
            [hive-shape-bash.parse :as p]
            [hive-shape-bash.word :as w]))

(def builtins
  "Heads the shell runs itself: no program is executed."
  #{"." ":" "[" "alias" "bg" "bind" "break" "builtin" "caller" "cd" "command"
    "compgen" "complete" "continue" "declare" "dirs" "disown" "echo" "enable"
    "eval" "exec" "exit" "export" "false" "fc" "fg" "getopts" "hash" "help"
    "history" "jobs" "kill" "let" "local" "logout" "mapfile" "popd" "printf"
    "pushd" "pwd" "read" "readarray" "readonly" "return" "set" "shift" "shopt"
    "source" "suspend" "test" "times" "trap" "true" "type" "typeset" "ulimit"
    "umask" "unalias" "unset" "wait"})

(defn- own-simples
  "The :simple nodes `x` runs itself, not descending into nested function
   definitions, which are forms of their own."
  [x]
  (cond
    (and (map? x) (= :function (:type x))) []
    (and (map? x) (= :simple (:type x)))
    (cons x (mapcat own-simples (vals (dissoc x :type))))
    (map? x)        (mapcat own-simples (vals x))
    (sequential? x) (mapcat own-simples x)
    :else           []))

(defn- head-word
  "The word naming what `node` runs once wrappers are removed, or nil."
  [node]
  (let [words (:words node)
        argv  (mapv w/word-str words)
        real  (:argv (fx/unwrap argv))]
    (when (seq real)
      (let [i (- (count argv) (count real))
            wd (nth words i nil)]
        (when (and wd (w/static? wd)) wd)))))

(defn form-refs
  [form known]
  (let [heads (keep #(some-> (head-word %) w/word-str) (own-simples (:body form)))]
    {:calls    (vec (distinct (filter known heads)))
     :programs (vec (distinct (map fx/basename
                                   (remove #(or (known %) (builtins %) (str/blank? %)) heads))))}))

(defn- site
  [text offset name kind]
  (let [{:keys [line col]} (p/line-col text offset)]
    {:line line :col col :end-col (+ col (count name)) :kind kind :text name}))

(defn- own-simples-all
  "Every :simple node anywhere in `ast`, nested functions included."
  [ast]
  (filter #(and (map? %) (= :simple (:type %)))
          (tree-seq coll? #(if (map? %) (filter coll? (vals %)) (filter coll? %)) ast)))

(defn- def-offset
  "Offset of `name` in the function definition starting at `s`."
  [text s name]
  (let [from (if (str/starts-with? (subs text s) "function") (+ s 8) s)]
    (str/index-of text name from)))

(defn name-sites
  "Every definition and command-head use of function `name` in `text`.
   A use is a command whose head, wrappers removed, is exactly `name`."
  [text name]
  (let [text (str text)
        ast  (:ok (p/parse text))
        defs (for [n (ix/function-nodes ast)
                   :when (= name (:name n))
                   :let [i (def-offset text (first (:span n)) name)]
                   :when i]
               (site text i name :def))
        uses (for [n (own-simples-all ast)
                   :let [wd (head-word n)]
                   :when (and wd (= name (w/word-str wd)) (:span wd))]
               (site text (first (:span wd)) name :use))]
    (vec (sort-by (juxt :line :col) (concat defs uses)))))
