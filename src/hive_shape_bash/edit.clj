;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.edit
  "Text edits over a script's function definitions, addressed by the 1-based
   line a definition starts on. Every answer is a value: {:source text}, or
   a map carrying :error. Pure.

   A definition is edited by WHOLE LINES, so one that shares a line with
   other commands (`x; f() { ..; }`) is refused, never half-spliced."
  (:require [clojure.string :as str]
            [hive-shape-bash.index :as ix]
            [hive-shape-bash.parse :as p]))

(defn verify
  "`source` when it parses with no diagnostic, else {:error :reason}."
  [source]
  (let [{:keys [diagnostics]} (p/parse (str source))]
    (if (empty? diagnostics)
      source
      {:error :verify/parse-diagnostics
       :reason (str/join "; " (map #(str (:line (p/line-col source (:offset %))) ": " (:message %))
                                   diagnostics))
       :diagnostics diagnostics})))

(defn- lines [s] (str/split (str s) #"\n" -1))

(defn- decl-at
  "The outermost function form starting on `line`, or an error map."
  [source line]
  (let [n (ix/line-count source)]
    (if-not (and (integer? line) (<= 1 line n))
      {:error :extent/out-of-range :reason (str "line " line " is outside a " n "-line source")}
      (if-let [f (first (filter #(and (= :function (:kind %)) (= line (:line %)))
                                (ix/forms source)))]
        f
        {:error :extent/no-declaration :reason (str "no function definition starts on line " line)}))))

(defn decl-extent
  "{:start-line :end-line} of the function defined on `line`, or an error."
  ([source line] (decl-extent source line nil))
  ([source line _opts]
   (let [f (decl-at source line)]
     (if (:error f) f {:start-line (:line f) :end-line (:end-line f)}))))

(defn- alone?
  "True when the form's text is everything on its lines, blanks aside."
  [source {:keys [line end-line src]}]
  (= (str/trim src)
     (str/trim (str/join "\n" (subvec (vec (lines source)) (dec line) end-line)))))

(defn- splice
  "`source` with lines a..b (1-based, inclusive; b = a-1 inserts) replaced
   by `new-lines`, re-verified."
  [source a b new-lines]
  (let [ls  (vec (lines source))
        out (str/join "\n" (concat (subvec ls 0 (dec a)) new-lines (subvec ls b)))
        v   (verify out)]
    (if (:error v)
      (assoc v :error :edit/output-does-not-verify)
      {:source out})))

(defn- with-decl
  [source line f]
  (let [d (decl-at source line)]
    (cond
      (:error d) d
      (not (alone? source d))
      {:error :edit/shares-line
       :reason (str "the definition on line " line " shares its lines with other commands")}
      :else (f d))))

(defn- text-lines [t] (lines (str/replace (str t) #"\n+$" "")))

(defn replace-decl
  "Replace the function defined on `line` with `new-text`."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text _opts]
   (with-decl source line
     #(splice source (:line %) (:end-line %) (text-lines new-text)))))

(defn replace-decl-with
  "Replace the function defined on `line` with the text of form `node`."
  [source line node]
  (if (and (map? node) (string? (:src node)))
    (replace-decl source line (:src node))
    {:error :edit/not-a-form :reason (str "not a hive-shape-bash form: " (pr-str node))}))

(defn insert-decl-after
  "Insert `new-text` on the lines after the function defined on `line`."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text _opts]
   (with-decl source line
     #(splice source (inc (:end-line %)) (:end-line %) (text-lines new-text)))))

(defn delete-decl
  "Remove the function defined on `line`."
  ([source line] (delete-decl source line nil))
  ([source line _opts]
   (with-decl source line
     #(splice source (:line %) (:end-line %) []))))
