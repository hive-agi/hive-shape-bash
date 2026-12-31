;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.word
  "Shell words: the parts one word is made of, and the text it stands for.

   A word is {:type :word :parts [part] :raw string :span [start end]}. A part
   has a :kind and its :raw source text:
     :lit :esc :sq :ansi   literal text, in :text
     :dq                   a double-quoted span, in :parts
     :param                $x or ${...}, with :name
     :arith                $((...)), in :text
     :cmdsub :backtick     a command substitution, its parsed :body
     :procsub              <(...) or >(...), with :dir and :body

   The parse context `ctx` is {:s source :n length :diags atom :parse-list f
   :reparse f}; the two fns are how a word reaches back into the command
   grammar without this namespace requiring it."
  (:require [clojure.string :as str]))

(defn ch
  "The character at offset `i` of the source, or nil past its end."
  [ctx i]
  (when (and (<= 0 i) (< i (:n ctx)))
    #?(:clj (.charAt ^String (:s ctx) (int i))
       :cljs (.charAt (:s ctx) i))))

(defn diag!
  "Record a diagnostic at offset `i`. Returns nil."
  [ctx i message]
  (swap! (:diags ctx) conj {:offset i :message message})
  nil)

(def meta-chars #{\space \tab \newline \; \& \| \( \) \< \>})

(defn meta?
  "True at a character that ends an unquoted word, and at end of input."
  [c]
  (or (nil? c) (contains? meta-chars c)))

(defn- name-start? [c] (boolean (and c (re-matches #"[A-Za-z_]" (str c)))))
(defn- name-char? [c] (boolean (and c (re-matches #"[A-Za-z0-9_]" (str c)))))
(defn- special-param? [c] (boolean (and c (re-matches #"[0-9@*#?$!-]" (str c)))))

(def ^:private assign-prefix #"[A-Za-z_][A-Za-z0-9_]*(\[[^\]]*\])?\+?=")

(defn scan-balanced
  "Offset of the `close` matching an `open` already consumed, scanning from
   `i`. Quotes and backslashes are respected. nil when it is never closed."
  [ctx i open close]
  (loop [i i depth 1 q nil]
    (let [c (ch ctx i)]
      (cond
        (nil? c)                        nil
        (and (= c \\) (not= q \'))      (recur (+ i 2) depth q)
        q                               (recur (inc i) depth (when-not (= c q) q))
        (or (= c \') (= c \"))          (recur (inc i) depth c)
        (= c open)                      (recur (inc i) (inc depth) nil)
        (= c close)                     (if (= depth 1) i (recur (inc i) (dec depth) nil))
        :else                           (recur (inc i) depth nil)))))

(defn- src [ctx i j] (subs (:s ctx) i (min j (:n ctx))))

(declare parse-dq)

(defn- parse-sq
  [ctx i]
  (let [j (or (str/index-of (:s ctx) "'" (inc i))
              (do (diag! ctx i "unterminated single quote") (:n ctx)))]
    [{:kind :sq :text (src ctx (inc i) j) :raw (src ctx i (inc j))} (min (inc j) (:n ctx))]))

(defn- parse-ansi
  "`$'...'` starting at the `$`."
  [ctx i]
  (let [j (loop [j (+ i 2)]
            (let [c (ch ctx j)]
              (cond (nil? c) (do (diag! ctx i "unterminated $'...'") (:n ctx))
                    (= c \\) (recur (+ j 2))
                    (= c \') j
                    :else    (recur (inc j)))))
        j (min j (:n ctx))]
    [{:kind :ansi :text (src ctx (+ i 2) j) :raw (src ctx i (inc j))} (min (inc j) (:n ctx))]))

(defn- parse-cmdsub
  "`$(...)` starting at the `$`."
  [ctx i]
  (let [[body j] ((:parse-list ctx) (dissoc ctx :dq?) (+ i 2) #{")"})
        end      (if (= (ch ctx j) \))
                   (inc j)
                   (do (diag! ctx i "unterminated $(...)") j))]
    [{:kind :cmdsub :body body :raw (src ctx i end)} end]))

(defn- parse-dollar
  "Whatever a `$` at offset `i` starts. Returns [part end]."
  [ctx i]
  (let [c1 (ch ctx (inc i))
        c2 (ch ctx (+ i 2))]
    (cond
      (and (= c1 \() (= c2 \())
      (let [j (scan-balanced ctx (+ i 3) \( \))]
        (if (and j (= (ch ctx (inc j)) \)))
          [{:kind :arith :text (src ctx (+ i 3) j) :raw (src ctx i (+ j 2))} (+ j 2)]
          (parse-cmdsub ctx i)))

      (= c1 \() (parse-cmdsub ctx i)

      (= c1 \{)
      (let [j   (or (scan-balanced ctx (+ i 2) \{ \})
                    (do (diag! ctx i "unterminated ${...}") (dec (:n ctx))))
            end (min (inc j) (:n ctx))]
        [{:kind :param
          :name (re-find #"[A-Za-z_][A-Za-z0-9_]*|[0-9@*#?$!-]" (src ctx (+ i 2) j))
          :raw  (src ctx i end)}
         end])

      (and (= c1 \') (not (:dq? ctx)))  (parse-ansi ctx i)
      (and (= c1 \") (not (:dq? ctx)))  (parse-dq ctx (inc i))

      (name-start? c1)
      (let [j (loop [j (+ i 2)] (if (name-char? (ch ctx j)) (recur (inc j)) j))]
        [{:kind :param :name (src ctx (inc i) j) :raw (src ctx i j)} j])

      (special-param? c1)
      [{:kind :param :name (str c1) :raw (src ctx i (+ i 2))} (+ i 2)]

      :else [{:kind :lit :text "$" :raw "$"} (inc i)])))

(defn- parse-backtick
  [ctx i]
  (let [j     (loop [j (inc i)]
                (let [c (ch ctx j)]
                  (cond (nil? c) (do (diag! ctx i "unterminated backtick") (:n ctx))
                        (= c \\) (recur (+ j 2))
                        (= c \`) j
                        :else    (recur (inc j)))))
        j     (min j (:n ctx))
        inner (-> (src ctx (inc i) j)
                  (str/replace #"\\([`\\$])" "$1"))
        end   (min (inc j) (:n ctx))]
    [{:kind :backtick :body ((:reparse ctx) inner) :raw (src ctx i end)} end]))

(defn- add-lit [parts text raw]
  (let [p (peek parts)]
    (if (= :lit (:kind p))
      (conj (pop parts) {:kind :lit :text (str (:text p) text) :raw (str (:raw p) raw)})
      (conj parts {:kind :lit :text text :raw raw}))))

(defn- parse-dq
  "A double-quoted span starting at its opening quote."
  [ctx i]
  (loop [j (inc i) parts []]
    (let [c (ch ctx j)]
      (cond
        (nil? c)
        (do (diag! ctx i "unterminated double quote")
            [{:kind :dq :parts parts :raw (src ctx i j)} j])

        (= c \")
        [{:kind :dq :parts parts :raw (src ctx i (inc j))} (inc j)]

        (= c \\)
        (let [c2 (ch ctx (inc j))]
          (cond
            (nil? c2)                    (recur (inc j) (add-lit parts "\\" "\\"))
            (= c2 \newline)              (recur (+ j 2) parts)
            (contains? #{\$ \` \" \\} c2) (recur (+ j 2) (add-lit parts (str c2) (str c c2)))
            :else                        (recur (+ j 2) (add-lit parts (str c c2) (str c c2)))))

        (= c \$)
        (let [[p k] (parse-dollar (assoc ctx :dq? true) j)]
          (recur k (if (= :lit (:kind p)) (add-lit parts (:text p) (:raw p)) (conj parts p))))

        (= c \`)
        (let [[p k] (parse-backtick ctx j)] (recur k (conj parts p)))

        :else (recur (inc j) (add-lit parts (str c) (str c)))))))

(defn parse-word
  "The word starting at offset `i`, as [word end], or nil when no word starts
   there."
  [ctx i]
  (loop [j i parts []]
    (let [c    (ch ctx j)
          lit  (let [p (peek parts)] (when (= :lit (:kind p)) (:text p)))
          take (fn [[p k]]
                 [(if (= :lit (:kind p)) (add-lit parts (:text p) (:raw p)) (conj parts p)) k])]
      (cond
        (and (or (= c \<) (= c \>)) (= (ch ctx (inc j)) \())
        (let [[body k] ((:parse-list ctx) ctx (+ j 2) #{")"})
              end      (if (= (ch ctx k) \)) (inc k) (do (diag! ctx j "unterminated process substitution") k))]
          (recur end (conj parts {:kind :procsub :dir (str c) :body body :raw (src ctx j end)})))

        (and (= c \() lit
             (or (re-find #"[@?*+!]$" lit)
                 (and (= 1 (count parts)) (re-matches assign-prefix lit))))
        (if-let [k (scan-balanced ctx (inc j) \( \))]
          (recur (inc k) (add-lit parts (src ctx j (inc k)) (src ctx j (inc k))))
          (do (diag! ctx j "unterminated (") (recur (:n ctx) parts)))

        (meta? c)
        (when (> j i)
          [{:type :word :parts parts :raw (src ctx i j) :span [i j]} j])

        (= c \\)
        (let [c2 (ch ctx (inc j))]
          (cond
            (nil? c2)       (recur (inc j) (add-lit parts "\\" "\\"))
            (= c2 \newline) (recur (+ j 2) parts)
            :else           (recur (+ j 2) (conj parts {:kind :esc :text (str c2) :raw (str c c2)}))))

        (= c \')  (let [[ps k] (take (parse-sq ctx j))] (recur k ps))
        (= c \")  (let [[ps k] (take (parse-dq ctx j))] (recur k ps))
        (= c \$)  (let [[ps k] (take (parse-dollar ctx j))] (recur k ps))
        (= c \`)  (let [[ps k] (take (parse-backtick ctx j))] (recur k ps))
        :else     (recur (inc j) (add-lit parts (str c) (str c)))))))

;;; ===========================================================================
;;; Reading a word
;;; ---------------------------------------------------------------------------

(def ^:private literal-kinds #{:lit :esc :sq :ansi})

(defn- part-str [p]
  (cond
    (literal-kinds (:kind p)) (:text p)
    (= :dq (:kind p))         (apply str (map part-str (:parts p)))
    :else                     (:raw p)))

(defn word-str
  "The text `word` stands for: quotes removed, and every expansion left as its
   source text (`\"$T/x.txt\"` reads `$T/x.txt`)."
  [word]
  (apply str (map part-str (:parts word))))

(defn static?
  "True when `word` holds no expansion, so `word-str` is its exact value."
  [word]
  (every? (fn static-part? [p]
            (or (literal-kinds (:kind p))
                (and (= :dq (:kind p)) (every? static-part? (:parts p)))))
          (:parts word)))

(defn bare
  "The text of a word that is one unquoted literal, else nil. A reserved word
   is only reserved when it is bare."
  [word]
  (let [ps (:parts word)]
    (when (and (= 1 (count ps)) (= :lit (:kind (first ps))))
      (:text (first ps)))))

(defn sub-bodies
  "The parsed bodies of every command and process substitution inside `word`."
  [word]
  (mapcat (fn bodies [p]
            (case (:kind p)
              (:cmdsub :backtick :procsub) [(:body p)]
              :dq                          (mapcat bodies (:parts p))
              nil))
          (:parts word)))
