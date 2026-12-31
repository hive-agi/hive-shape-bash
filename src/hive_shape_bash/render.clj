;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.render
  "The tier's form data and its way back to text.

   A form is what `hive-shape-bash.index/forms` answers: a map carrying its
   own source text. `parse` answers the forms of a file; `render-file` gives
   the file back and `render` one form back, both BYTE-PRESERVING: they emit
   the text each form holds and never re-layout it. There is no shell
   formatter this tier claims to agree with."
  (:require [hive-shape-bash.index :as ix]))

(defn node?
  "True when `x` is one of this tier's forms."
  [x]
  (boolean (and (map? x)
                (contains? #{:script :function} (:kind x))
                (string? (:src x))
                (vector? (:span x)))))

(defn parse
  "Shell text -> its forms, the :script form first. Never refuses: what the
   parser could not read is in the script's text all the same."
  ([source] (parse source nil))
  ([source _opts] (ix/forms (str source))))

(defn render
  "One form -> its source text."
  [node]
  (if (node? node)
    (:src node)
    (throw (ex-info "not a hive-shape-bash form" {:value node}))))

(defn render-file
  "The forms `parse` answered -> the file text."
  [forms]
  (if-let [script (first (filter #(= :script (:kind %)) forms))]
    (:src script)
    (throw (ex-info "no :script form to render a file from" {:count (count forms)}))))
