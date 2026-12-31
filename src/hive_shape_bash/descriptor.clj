;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.descriptor
  "What hive-shape-bash can do for shell scripts, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Entry points are SYMBOLS; the consumer resolves them.

   Extensionless scripts are found by `hive-shape-bash.module/index-module`
   through their shebang when a directory is indexed; LangTier routes a single
   PATH by extension only, so `:extensions` names just sh and bash.

   Omitted on purpose: `:formatter` (no shell formatter is an oracle here),
   `:check`, `:pattern` and `:evidence` (shell has no module gate, no
   pattern reader yet, and no kernel-typed functions)."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  {:language   :bash
   :extensions #{"sh" "bash"}
   :comment    {:line "#"}
   :render     {:file 'hive-shape-bash.render/render-file
                :node 'hive-shape-bash.render/render}
   :extent     'hive-shape-bash.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-bash.edit/replace-decl
                :replace-decl-with 'hive-shape-bash.edit/replace-decl-with
                :insert-decl-after 'hive-shape-bash.edit/insert-decl-after
                :delete-decl       'hive-shape-bash.edit/delete-decl}
   :verify     'hive-shape-bash.edit/verify
   :validate   'hive-shape-bash.render/node?
   :formatter  nil
   :parse      'hive-shape-bash.render/parse
   :index      'hive-shape-bash.module/index-module
   :refs       'hive-shape-bash.module/refs
   :imports    'hive-shape-bash.imports/edit-imports})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector."
  [d]
  (ls/entry-symbols d))
