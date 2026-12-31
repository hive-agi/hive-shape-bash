;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.parse
  "Shell text -> AST, for POSIX sh and the bash constructs scripts use.

   (parse s) => {:ok script :diagnostics [{:offset n :message string}]}

   Total: any string parses, and what could not be read is a diagnostic beside
   the part that could. Node :type is one of
     :script   {:items [item]}             item = {:node and-or :background? bool}
     :list     {:items [item]}
     :and-or   {:first pipeline :rest [{:op \"&&\"|\"||\" :pipeline p}]}
     :pipeline {:negated? bool :stages [command]}
     :simple   {:assigns [word] :words [word] :redirects [redirect]}
     :subshell :group      {:body list :redirects [..]}
     :if       {:clauses [{:cond list :then list}] :else list|nil}
     :while :until         {:cond list :body list}
     :for      {:var string :words [word]|nil :body list}   (also `select`)
     :for-arith {:header string :body list}
     :case     {:word word :arms [{:patterns [word] :body list :term string|nil}]}
     :function {:name string :body command}
     :cond     {:words [word]}             the inside of [[ ... ]]
     :arith    {:text string}              the inside of (( ... ))
     :redirect {:fd string|nil :op string :target word, heredocs add :body}"
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-shape-bash.word :as w]))

(declare parse-list parse-command parse)

;;; ===========================================================================
;;; Blank space, newlines, here-documents
;;; ---------------------------------------------------------------------------

(defn- skip-blank
  "Past spaces, tabs, line continuations and a comment; stops AT a newline."
  [ctx i]
  (loop [i i]
    (let [c (w/ch ctx i)]
      (cond
        (contains? #{\space \tab \return} c)             (recur (inc i))
        (and (= c \\) (= (w/ch ctx (inc i)) \newline))   (recur (+ i 2))
        (= c \#) (or (str/index-of (:s ctx) "\n" i) (:n ctx))
        :else i))))

(defn- read-heredocs!
  "Consume the bodies of the here-documents opened on the line that just
   ended. `i` is the offset after its newline. Returns the offset after them."
  [ctx i]
  (let [pending @(:pending ctx)
        s       (:s ctx)
        n       (:n ctx)]
    (reset! (:pending ctx) [])
    (reduce (fn [i {:keys [id delim strip?]}]
              (loop [j i lines []]
                (if (>= j n)
                  (do (w/diag! ctx i (str "here-document " delim " never closed"))
                      (swap! (:heredocs ctx) assoc id (str/join "\n" lines))
                      n)
                  (let [e    (or (str/index-of s "\n" j) n)
                        line (subs s j e)
                        nxt  (min (inc e) n)]
                    (if (= delim (if strip? (str/replace line #"^\t+" "") line))
                      (do (swap! (:heredocs ctx) assoc id (str/join "\n" lines)) nxt)
                      (recur nxt (conj lines line)))))))
            i pending)))

(defn- skip-newlines
  "Past blank space AND newlines, reading pending here-documents on the way."
  [ctx i]
  (loop [i (skip-blank ctx i)]
    (if (= (w/ch ctx i) \newline)
      (recur (skip-blank ctx (read-heredocs! ctx (inc i))))
      i)))

(defn- peek-bare
  "The unquoted literal word at `i`, or nil. Reserved words are read this way."
  [ctx i]
  (let [j (loop [j i] (if (w/meta? (w/ch ctx j)) j (recur (inc j))))
        t (subs (:s ctx) i j)]
    (when (and (seq t) (not (re-find #"['\"$\\`]" t))) t)))

(defn- expect
  "Offset after reserved word `word`, which must come next; a diagnostic and
   the same offset when it does not."
  [ctx i word]
  (let [i (skip-newlines ctx i)]
    (if (= word (peek-bare ctx i))
      (+ i (count word))
      (do (w/diag! ctx i (str "expected `" word "`")) i))))

(defn- skip-semi
  [ctx i]
  (let [i (skip-blank ctx i)]
    (skip-newlines ctx (if (and (= (w/ch ctx i) \;) (not= (w/ch ctx (inc i)) \;)) (inc i) i))))

;;; ===========================================================================
;;; Redirections and simple commands
;;; ---------------------------------------------------------------------------

(def ^:private redirect-ops
  ["&>>" "&>" "<<<" "<<-" "<<" "<>" "<&" ">>" ">&" ">|" "<" ">"])

(defn- parse-redirect
  "The redirection at `i` as [redirect end], or nil when none starts there."
  [ctx i]
  (let [s      (:s ctx)
        fd-end (loop [j i] (if (some-> (w/ch ctx j) str (->> (re-matches #"[0-9]"))) (recur (inc j)) j))
        head   (subs s fd-end (min (:n ctx) (+ fd-end 3)))
        op     (some #(when (str/starts-with? head %) %) redirect-ops)]
    (when (and op
               (not (and (contains? #{"<" ">"} op) (= (w/ch ctx (inc fd-end)) \())))
      (let [fd       (when (> fd-end i) (subs s i fd-end))
            j        (skip-blank ctx (+ fd-end (count op)))
            [target k] (w/parse-word ctx j)]
        (cond
          (nil? target)
          (do (w/diag! ctx j (str "redirection `" op "` has no target"))
              [{:type :redirect :fd fd :op op :target nil} j])

          (contains? #{"<<" "<<-"} op)
          (let [id (swap! (:next-id ctx) inc)]
            (swap! (:pending ctx) conj {:id id :delim (w/word-str target) :strip? (= op "<<-")})
            [{:type :redirect :fd fd :op op :target target
              :heredoc-id id :quoted? (nil? (w/bare target))} k])

          :else [{:type :redirect :fd fd :op op :target target} k])))))

(defn- parse-redirects
  [ctx i]
  (loop [i i rs []]
    (let [j (skip-blank ctx i)]
      (if-let [[r k] (parse-redirect ctx j)]
        (recur k (conj rs r))
        [rs i]))))

(defn- assignment?
  [word]
  (let [p (first (:parts word))]
    (boolean (and (= :lit (:kind p))
                  (re-find #"^[A-Za-z_][A-Za-z0-9_]*(\[[^\]]*\])?\+?=" (:text p))))))

(defn- parse-simple
  [ctx i]
  (loop [j i assigns [] words [] redirects []]
    (let [k (skip-blank ctx j)]
      (if-let [[r m] (parse-redirect ctx k)]
        (recur m assigns words (conj redirects r))
        (if-let [[wd m] (w/parse-word ctx k)]
          (if (and (empty? words) (assignment? wd))
            (recur m (conj assigns wd) words redirects)
            (recur m assigns (conj words wd) redirects))
          (when (or (seq assigns) (seq words) (seq redirects))
            [{:type :simple :assigns assigns :words words :redirects redirects :span [i j]} j]))))))

;;; ===========================================================================
;;; Compound commands
;;; ---------------------------------------------------------------------------

(defn- finish
  "`node` with the redirections that follow a compound command."
  [ctx node i]
  (let [[rs j] (parse-redirects ctx i)]
    [(assoc node :redirects rs) j]))

(defn- parse-if
  [ctx i]
  (loop [j (+ i 2) clauses []]
    (let [[cnd k]  (parse-list ctx j #{"then"})
          k        (expect ctx k "then")
          [body m] (parse-list ctx k #{"elif" "else" "fi"})
          clauses  (conj clauses {:cond cnd :then body})
          t        (peek-bare ctx m)]
      (cond
        (= t "elif") (recur (+ m 4) clauses)
        (= t "else") (let [[eb p] (parse-list ctx (+ m 4) #{"fi"})]
                       [{:type :if :clauses clauses :else eb} (expect ctx p "fi")])
        :else        [{:type :if :clauses clauses :else nil} (expect ctx m "fi")]))))

(defn- parse-loop
  [ctx i kw]
  (let [[cnd k]  (parse-list ctx (+ i (count kw)) #{"do"})
        k        (expect ctx k "do")
        [body m] (parse-list ctx k #{"done"})]
    [{:type (keyword kw) :cond cnd :body body} (expect ctx m "done")]))

(defn- parse-do-body
  [ctx i]
  (let [k        (expect ctx (skip-semi ctx i) "do")
        [body m] (parse-list ctx k #{"done"})]
    [body (expect ctx m "done")]))

(defn- parse-for
  [ctx i kw]
  (let [j (skip-blank ctx (+ i (count kw)))]
    (if (and (= (w/ch ctx j) \() (= (w/ch ctx (inc j)) \())
      (let [e        (or (w/scan-balanced ctx (+ j 2) \( \)) (dec (:n ctx)))
            k        (if (= (w/ch ctx (inc e)) \)) (+ e 2) (inc e))
            [body m] (parse-do-body ctx k)]
        [{:type :for-arith :header (subs (:s ctx) (+ j 2) (max (+ j 2) e)) :body body} m])
      (let [[v k]    (or (w/parse-word ctx j) [nil j])
            k        (skip-newlines ctx k)
            in?      (= "in" (peek-bare ctx k))
            [ws k]   (if in?
                       (loop [k (+ k 2) ws []]
                         (let [k (skip-blank ctx k)]
                           (if-let [[wd m] (w/parse-word ctx k)]
                             (recur m (conj ws wd))
                             [ws k])))
                       [nil k])
            [body m] (parse-do-body ctx k)]
        [{:type :for :var (some-> v w/word-str) :words ws :body body} m]))))

(defn- case-terminator
  [ctx i]
  (let [head (subs (:s ctx) i (min (:n ctx) (+ i 3)))]
    (some #(when (str/starts-with? head %) %) [";;&" ";;" ";&"])))

(defn- parse-case-patterns
  [ctx i]
  (loop [m i pats []]
    (let [m (skip-blank ctx m)]
      (if-let [[p q] (w/parse-word ctx m)]
        (let [q (skip-blank ctx q)]
          (if (= (w/ch ctx q) \|)
            (recur (inc q) (conj pats p))
            [(conj pats p) q]))
        [pats m]))))

(defn- parse-case
  [ctx i]
  (let [j           (skip-blank ctx (+ i 4))
        [subject k] (or (w/parse-word ctx j) [nil j])
        k           (expect ctx k "in")]
    (loop [k (skip-newlines ctx k) arms []]
      (cond
        (= "esac" (peek-bare ctx k))
        [{:type :case :word subject :arms arms} (+ k 4)]

        (nil? (w/ch ctx k))
        (do (w/diag! ctx i "`case` without `esac`")
            [{:type :case :word subject :arms arms} k])

        :else
        (let [k0       (if (= (w/ch ctx k) \() (inc k) k)
              [pats m] (parse-case-patterns ctx k0)
              m        (if (= (w/ch ctx m) \))
                         (inc m)
                         (do (w/diag! ctx m "expected `)` after case pattern") m))
              [body p] (parse-list ctx m #{"esac"})
              term     (case-terminator ctx p)
              p        (skip-newlines ctx (+ p (count term)))]
          (if (> p k)
            (recur p (conj arms {:patterns pats :body body :term term}))
            (do (w/diag! ctx k "cannot read case arm")
                [{:type :case :word subject :arms arms} (inc k)])))))))

(defn- parse-cond
  "`[[ ... ]]` starting at `i`."
  [ctx i]
  (loop [j (+ i 2) words []]
    (let [j (skip-newlines ctx j)]
      (cond
        (nil? (w/ch ctx j))
        (do (w/diag! ctx i "`[[` without `]]`") [{:type :cond :words words} j])

        (= "]]" (peek-bare ctx j))
        [{:type :cond :words words} (+ j 2)]

        :else
        (if-let [[wd k] (w/parse-word ctx j)]
          (recur k (conj words wd))
          (recur (inc j) words))))))

(defn- parse-function-body
  [ctx i fn-name]
  (let [[body j] (parse-command ctx (skip-newlines ctx i))]
    (when-not body (w/diag! ctx i (str "function " fn-name " has no body")))
    [{:type :function :name fn-name :body body} j]))

(defn- parse-function-keyword
  [ctx i]
  (let [j        (skip-blank ctx (+ i 8))
        [nm k]   (or (w/parse-word ctx j) [nil j])
        k        (skip-blank ctx k)
        k        (if (= (w/ch ctx k) \()
                   (let [m (skip-blank ctx (inc k))] (if (= (w/ch ctx m) \)) (inc m) m))
                   k)]
    (parse-function-body ctx k (some-> nm w/word-str))))

(defn- function-parens
  "Offset after the `()` that makes the simple command ending at `i` a function
   definition, or nil."
  [ctx i]
  (let [j (skip-blank ctx i)]
    (when (= (w/ch ctx j) \()
      (let [k (skip-blank ctx (inc j))]
        (when (= (w/ch ctx k) \)) (inc k))))))

(defn- parse-command
  "The command at `i` as [node end]; [nil i] when none starts there. Every
   node answered carries :span [start end], compound and function ones too."
  [ctx i]
  (let [i (skip-blank ctx i)
        c (w/ch ctx i)
        t (peek-bare ctx i)
        [node j :as r]
        (cond
          (and (= c \() (= (w/ch ctx (inc i)) \()
               (when-let [e (w/scan-balanced ctx (+ i 2) \( \))] (= (w/ch ctx (inc e)) \))))
          (let [e (w/scan-balanced ctx (+ i 2) \( \))]
            (finish ctx {:type :arith :text (subs (:s ctx) (+ i 2) e)} (+ e 2)))

          (= c \()
          (let [[body j] (parse-list ctx (inc i) #{})
                j        (if (= (w/ch ctx j) \))
                           (inc j)
                           (do (w/diag! ctx i "`(` without `)`") j))]
            (finish ctx {:type :subshell :body body} j))

          (= t "{")
          (let [[body j] (parse-list ctx (inc i) #{"}"})]
            (finish ctx {:type :group :body body} (expect ctx j "}")))

          (= t "if")                      (let [[n j] (parse-if ctx i)] (finish ctx n j))
          (contains? #{"while" "until"} t) (let [[n j] (parse-loop ctx i t)] (finish ctx n j))
          (contains? #{"for" "select"} t)  (let [[n j] (parse-for ctx i t)] (finish ctx n j))
          (= t "case")                    (let [[n j] (parse-case ctx i)] (finish ctx n j))
          (= t "function")                (parse-function-keyword ctx i)
          (= t "[[")                      (let [[n j] (parse-cond ctx i)] (finish ctx n j))

          :else
          (if-let [[cmd j] (parse-simple ctx i)]
            (let [nm (when (and (= 1 (count (:words cmd)))
                                (empty? (:assigns cmd)) (empty? (:redirects cmd)))
                       (w/bare (first (:words cmd))))]
              (if-let [k (and nm (function-parens ctx j))]
                (parse-function-body ctx k nm)
                [cmd j]))
            [nil i]))]
    (if (and node (not (:span node)))
      [(assoc node :span [i j]) j]
      r)))

;;; ===========================================================================
;;; Pipelines, and-or lists, lists
;;; ---------------------------------------------------------------------------

(defn- parse-pipeline
  [ctx i]
  (let [i     (skip-blank ctx i)
        neg?  (= "!" (peek-bare ctx i))
        i     (if neg? (skip-blank ctx (inc i)) i)
        [c j] (parse-command ctx i)]
    (if (nil? c)
      [nil i]
      (loop [j j stages [c]]
        (let [k  (skip-blank ctx j)
              c1 (w/ch ctx k)
              c2 (w/ch ctx (inc k))]
          (if (and (= c1 \|) (not= c2 \|))
            (let [k'      (skip-newlines ctx (if (= c2 \&) (+ k 2) (inc k)))
                  [c' m]  (parse-command ctx k')]
              (if c'
                (recur m (conj stages c'))
                (do (w/diag! ctx k "`|` with nothing after it")
                    [{:type :pipeline :negated? neg? :stages stages} k'])))
            [{:type :pipeline :negated? neg? :stages stages} j]))))))

(defn- parse-and-or
  [ctx i]
  (let [[p j] (parse-pipeline ctx i)]
    (if (nil? p)
      [nil i]
      (loop [j j more []]
        (let [k  (skip-blank ctx j)
              c1 (w/ch ctx k)
              c2 (w/ch ctx (inc k))]
          (if (and (contains? #{\& \|} c1) (= c1 c2))
            (let [k'    (skip-newlines ctx (+ k 2))
                  [q m] (parse-pipeline ctx k')]
              (if q
                (recur m (conj more {:op (str c1 c2) :pipeline q}))
                (do (w/diag! ctx k (str "`" c1 c2 "` with nothing after it"))
                    [{:type :and-or :first p :rest more} k'])))
            [{:type :and-or :first p :rest more} j]))))))

(defn- at-stop?
  [ctx i stops]
  (let [c (w/ch ctx i)]
    (or (nil? c)
        (= c \))
        (and (= c \;) (contains? #{\; \&} (w/ch ctx (inc i))))
        (contains? stops (peek-bare ctx i)))))

(defn parse-list
  "The list starting at `i`, up to end of input, a closing `)`, a case
   terminator, or one of the reserved words in `stops`. Returns [list end]."
  [ctx i stops]
  (loop [i (skip-newlines ctx i) items []]
    (if (at-stop? ctx i stops)
      [{:type :list :items items} i]
      (let [[node j] (parse-and-or ctx i)]
        (if (or (nil? node) (= j i))
          [{:type :list :items items} i]
          (let [j  (skip-blank ctx j)
                c1 (w/ch ctx j)
                c2 (w/ch ctx (inc j))]
            (cond
              (and (= c1 \;) (not (contains? #{\; \&} c2)))
              (recur (skip-newlines ctx (inc j)) (conj items {:node node :background? false}))

              (and (= c1 \&) (not= c2 \&))
              (recur (skip-newlines ctx (inc j)) (conj items {:node node :background? true}))

              :else
              (recur (skip-newlines ctx j) (conj items {:node node :background? false})))))))))

;;; ===========================================================================
;;; Entry
;;; ---------------------------------------------------------------------------

(defn- attach-heredocs
  [ast bodies]
  (walk/postwalk (fn [x]
                   (if (and (map? x) (:heredoc-id x))
                     (-> x (assoc :body (get bodies (:heredoc-id x))) (dissoc :heredoc-id))
                     x))
                 ast))

(defn- new-ctx
  [s]
  {:s s :n (count s)
   :diags (atom []) :pending (atom []) :heredocs (atom {}) :next-id (atom 0)
   :parse-list parse-list
   :reparse (fn [inner] (let [{:keys [ok]} (parse inner)] {:type :list :items (:items ok)}))})

(defn parse
  "Parse shell text `s`. Returns {:ok script :diagnostics [...]}; never throws."
  [s]
  (try
    (let [s     (str s)
          ctx   (new-ctx s)
          items (loop [i 0 items []]
                  (let [[l j] (parse-list ctx i #{})
                        items (into items (:items l))]
                    (if (>= j (:n ctx))
                      items
                      (do (w/diag! ctx j (str "unexpected `" (w/ch ctx j) "`"))
                          (recur (inc j) items)))))]
      {:ok          (attach-heredocs {:type :script :items items} @(:heredocs ctx))
       :diagnostics @(:diags ctx)})
    (catch #?(:clj Throwable :cljs :default) e
      {:ok          {:type :script :items []}
       :diagnostics [{:offset 0 :message (str "parser failure: " (ex-message e))}]})))

(defn line-col
  "1-based {:line :col} of `offset` in `s`."
  [s offset]
  (let [before (subs s 0 (min (max 0 offset) (count s)))
        nl     (str/last-index-of before "\n")]
    {:line (inc (count (filter #(= \newline %) before)))
     :col  (- (count before) (if nl (inc nl) 0) -1)}))
