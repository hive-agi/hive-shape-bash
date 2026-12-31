;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.effects
  "What shell text DOES, read off its AST: every command it would run.

   (analyze text opts) => {:invocations [inv] :unresolved [..] :diagnostics [..]}

   An invocation is
     {:argv [string]        the command, wrappers removed (`nohup x` is `x`)
      :head string          basename of argv[0]
      :wrappers [string]    the wrapper heads it was read through
      :bound-s number|nil   seconds of the `timeout` that bounds it
      :background? bool     a `&` puts it in the background
      :pipeline int         invocations of one pipeline share this id
      :redirects [{:op :fd :target}]
      :via kw|nil           how it was reached: :c-payload :script :eval
                            :substitution :find-exec, nil when spelled directly
      :script path|nil      the script file it comes from
      :depth int}           script nesting depth, 0 for the text itself

   Reaching into a script file goes through the `IScriptSource` port, so this
   namespace touches no filesystem. Pure and total."
  (:require [clojure.string :as str]
            [hive-shape-bash.parse :as p]
            [hive-shape-bash.word :as w]))

(defprotocol IScriptSource
  (script-text [this path]
    "The text of the script at `path`, or nil when it cannot be read."))

(defrecord NoScripts []
  IScriptSource
  (script-text [_ _] nil))

(defrecord MapScripts [scripts]
  IScriptSource
  (script-text [_ path] (get scripts path)))

(defrecord FnScripts [read-script]
  IScriptSource
  (script-text [_ path] (read-script path)))

;;; ===========================================================================
;;; Wrappers: heads that run their arguments as the real command
;;; ---------------------------------------------------------------------------

(def shell-heads #{"sh" "bash" "zsh" "dash" "ksh" "ash"})

(def timeout-heads #{"timeout" "gtimeout"})

(def wrapper-flag-args
  "Wrapper head -> the flags of it that take a separate argument."
  {"env"      #{"-u" "--unset" "-C" "--chdir" "-S" "--split-string"}
   "nice"     #{"-n" "--adjustment"}
   "ionice"   #{"-c" "-n" "-p" "--class" "--classdata"}
   "timeout"  #{"-k" "--kill-after" "-s" "--signal"}
   "gtimeout" #{"-k" "--kill-after" "-s" "--signal"}
   "stdbuf"   #{"-i" "-o" "-e"}
   "sudo"     #{"-u" "-g" "-C" "-h" "-p" "-U" "-D" "-R" "-T"}
   "doas"     #{"-u" "-C"}
   "exec"     #{"-a"}
   "time"     #{"-o" "-f"}
   "xargs"    #{"-I" "-n" "-P" "-d" "-L" "-E" "-s" "-a"}
   "nohup"    #{}
   "setsid"   #{}
   "command"  #{}
   "builtin"  #{}})

(defn basename
  [s]
  (let [i (str/last-index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn duration-s
  "Seconds in a `timeout` DURATION (`600`, `10m`, `1.5h`, `2d`), or nil."
  [s]
  (when-let [[_ n unit] (and s (re-matches #"([0-9]*\.?[0-9]+)([smhd]?)" s))]
    (* #?(:clj (Double/parseDouble n) :cljs (js/parseFloat n))
       (case unit "m" 60 "h" 3600 "d" 86400 1))))

(defn- assignment-token? [t] (boolean (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" t)))

(defn- unwrap-step
  "One wrapper peeled off `argv`: {:argv rest :wrapper head :bound-s n}, or nil
   when its head is no wrapper. `command -v x` runs nothing, so its rest is
   empty."
  [argv]
  (let [head (basename (first argv))]
    (when-let [takes-arg (wrapper-flag-args head)]
      (let [more (loop [ts (rest argv)]
                   (let [t (first ts)]
                     (cond
                       (nil? t)                              ts
                       (= "--" t)                            (rest ts)
                       (and (= "command" head) (#{"-v" "-V"} t)) nil
                       (takes-arg t)                         (recur (drop 2 ts))
                       (str/starts-with? t "-")              (recur (rest ts))
                       (and (= "env" head) (assignment-token? t)) (recur (rest ts))
                       :else                                 ts)))
            bound (when (timeout-heads head) (duration-s (first more)))
            more  (if (timeout-heads head) (rest more) more)]
        {:argv (vec more) :wrapper head :bound-s bound}))))

(defn unwrap
  "`argv` read through every leading wrapper:
   {:argv [..] :wrappers [head..] :bound-s seconds|nil}. The bound is the
   tightest `timeout` met on the way."
  [argv]
  (loop [argv (vec argv) wrappers [] bound nil]
    (if-let [{:keys [wrapper bound-s] :as step} (and (seq argv) (unwrap-step argv))]
      (recur (:argv step) (conj wrappers wrapper)
             (cond (nil? bound-s) bound (nil? bound) bound-s :else (min bound bound-s)))
      {:argv argv :wrappers wrappers :bound-s bound})))

;;; ===========================================================================
;;; Walking the AST
;;; ---------------------------------------------------------------------------

(declare list-invs command-invs text-invs)

(def ^:private var-ref #"\$\{([A-Za-z_][A-Za-z0-9_]*)\}|\$([A-Za-z_][A-Za-z0-9_]*)")

(defn expand-path
  "`path` with `~/` and every `$NAME` / `${NAME}` that `vars` knows replaced.
   nil when a variable it cannot resolve remains."
  [vars path]
  (when path
    (let [home (get vars "HOME")
          p    (if (and home (str/starts-with? path "~/")) (str home (subs path 1)) path)
          p    (str/replace p var-ref (fn [[m a b]] (or (get vars (or a b)) m)))]
      (when-not (str/includes? p "$") p))))

(defn resolve-path
  "`path` made absolute against the directory `cwd`, with `.`, `..` and
   doubled `/` folded away. An absolute `path` ignores `cwd`; a relative one
   with no `cwd` comes back unchanged. nil for nil."
  [cwd path]
  (cond
    (nil? path) nil
    (and (not (str/starts-with? path "/")) (str/blank? cwd)) path
    :else
    (let [full  (if (str/starts-with? path "/") path (str cwd "/" path))
          parts (reduce (fn [acc seg]
                          (case seg
                            ("" ".") acc
                            ".."     (if (seq acc) (pop acc) acc)
                            (conj acc seg)))
                        [] (str/split full #"/"))]
      (str "/" (str/join "/" parts)))))

(defn- script-invs
  "What running the script at `path` does. A relative `path` is read from the
   shell's current directory, `:cwd` in `env`, when that is known. Variables
   the text assigned earlier (`env` `:vars`) resolve the path as `opts` ones do."
  [opts path env]
  (let [resolved (resolve-path (:cwd env) (expand-path (merge (:vars opts) (:vars env)) path))
        depth    (inc (:depth env 0))]
    (cond
      (nil? path) []

      (nil? resolved)
      [{:unresolved path :reason :unknown-variable :depth (:depth env 0)}]

      (contains? (:seen env) resolved) []

      (> depth (:max-depth opts))
      [{:unresolved resolved :reason :too-deep :depth (:depth env 0)}]

      :else
      (if-let [text (script-text (:source opts) resolved)]
        (text-invs opts text (assoc env
                                    :via :script :script resolved :depth depth
                                    :seen (conj (:seen env #{}) resolved)))
        [{:unresolved resolved :reason :unreadable :depth (:depth env 0)}]))))

(defn noexec?
  "True when shell ARGS read commands without executing them: among the
   shell's own leading options (before the first operand or `--`), `-n` alone
   or in a single-dash cluster (`-nx`), `--noexec`, or `-o noexec`. A `-n`
   after the script operand is the script's argument, not the shell's."
  [args]
  (loop [[t & more] (seq args)]
    (cond
      (or (nil? t) (= "--" t) (not (str/starts-with? t "-"))) false
      (= "--noexec" t)                                       true
      (and (= "-o" t) (= "noexec" (first more)))             true
      (#{"-o" "-O"} t)                                       (recur (rest more))
      (re-matches #"-[a-zA-Z]*n[a-zA-Z]*" t)                 true
      :else                                                  (recur more))))

(defn- shell-nested
  "What `sh ARGS` runs: its `-c` payload, else its script file, whose path
   `script-invs` resolves through the variables the text assigned. A shell
   told `noexec?` among its own leading options (`-n`, `-en`, `--noexec`,
   `-o noexec`: `bash -n x.sh`, a syntax check) only parses its input: it runs
   nothing, so nothing is followed."
  [opts args env]
  (let [c-flag? (fn [t] (boolean (re-matches #"-[a-zA-Z]*c[a-zA-Z]*" t)))
        payload (second (drop-while (complement c-flag?) args))
        script  (loop [ts args]
                  (let [t (first ts)]
                    (cond (nil? t)                 nil
                          (= "--" t)               (second ts)
                          (#{"-o" "-O"} t)         (recur (drop 2 ts))
                          (str/starts-with? t "-") (recur (rest ts))
                          :else                    t)))]
    (cond
      (noexec? args)      []
      (some c-flag? args) (if payload (text-invs opts payload (assoc env :via :c-payload)) [])
      script              (script-invs opts script env)
      :else               [])))

(defn find-selection
  "The files a `find` argv selects, as globs: each `-path`/`-ipath` pattern as
   given, and each root (`.` when none) joined with `**/` and each
   `-name`/`-iname` pattern, or with `*` when nothing narrows it."
  [argv]
  (let [args  (vec (rest argv))
        roots (take-while #(not (or (str/starts-with? % "-") (#{"(" "\\(" "!" ")" "\\)"} %))) args)
        roots (if (seq roots) roots ["."])
        pairs (partition 2 1 args)
        names (keep (fn [[a b]] (when (#{"-name" "-iname"} a) b)) pairs)
        paths (keep (fn [[a b]] (when (#{"-path" "-ipath" "-wholename"} a) b)) pairs)
        under (fn [r n] (str (if (str/ends-with? r "/") r (str r "/")) "**/" n))]
    (vec (distinct (concat paths
                           (for [r roots
                                 n (if (or (seq names) (seq paths)) names ["*"])]
                             (under r n)))))))

(defn- find-exec-invs
  "What a `find` runs besides itself: each `-exec`/`-execdir`/`-ok`/`-okdir`
   command once per selected glob, `{}` bound to that glob, and `-delete` as an
   `rm` of the selection."
  [opts argv env]
  (let [sel    (find-selection argv)
        bind   (fn [cmd s] (mapv #(str/replace % "{}" s) cmd))
        run    (fn [via argv'] ((:argv-invs opts) opts argv' [] (assoc env :via via)))
        execs  (loop [ts (rest argv) out []]
                 (if-let [more (seq (drop-while (complement #{"-exec" "-execdir" "-ok" "-okdir"}) ts))]
                   (let [[cmd after] (split-with (complement #{";" "\\;" "+"}) (rest more))]
                     (recur after (cond-> out (seq cmd) (conj (vec cmd)))))
                   out))]
    (vec (concat
          (for [cmd execs s sel inv (run :find-exec (bind cmd s))] inv)
          (when (some #{"-delete"} argv)
            (for [s sel inv (run :find-delete ["rm" "-f" s])] inv))))))

(defn- shell-script?
  "True when the file at `path` with text `text` is a shell script: a `.sh` or
   `.bash` name, or a first line `#!...` naming a shell head (`#!/bin/bash`,
   `#!/usr/bin/env bash`). A binary or another language's script is not."
  [path text]
  (or (str/ends-with? (str path) ".sh")
      (str/ends-with? (str path) ".bash")
      (let [line (first (str/split-lines (str text)))]
        (boolean
         (and line (str/starts-with? line "#!")
              (some #(contains? shell-heads (basename %))
                    (remove str/blank? (seq (.split ^String (subs line 2) " ")))))))))

(defn- exec-script-invs
  "What running the file `path` as the command word itself does (`./x.sh`,
   `/abs/x.sh`). A shell script is followed like `bash x.sh`; anything else,
   a binary included, answers [] (it is judged by its own invocation only).
   an earlier bug report: `./kc-fiscal.sh`, which read a
   Secret's .data, passed the guard that refused the same command inline."
  [opts path env]
  (let [resolved (resolve-path (:cwd env) (expand-path (:vars opts) path))
        text     (when (and resolved
                            (not (contains? (:seen env) resolved))
                            (<= (inc (:depth env 0)) (:max-depth opts)))
                   (script-text (:source opts) resolved))]
    (if (and text (shell-script? resolved text))
      (script-invs opts path env)
      [])))

(defn- argv-invs
  [opts argv redirects env]
  (let [{:keys [argv wrappers bound-s]} (unwrap argv)
        env  (cond-> env
               bound-s (update :bound-s #(if % (min % bound-s) bound-s)))
        head (some-> (first argv) basename)
        inv  (when head
               {:argv argv :head head :wrappers wrappers :redirects redirects
                :bound-s (:bound-s env) :background? (boolean (:background? env))
                :pipeline (:pipeline env) :via (:via env) :script (:script env)
                :depth (:depth env 0)})]
    (cond
      (nil? head)                    []
      (shell-heads head)             (into [inv] (shell-nested opts (rest argv) env))
      (contains? #{"source" "."} head) (into [inv] (script-invs opts (second argv) env))
      (= "eval" head)                (into [inv] (text-invs opts (str/join " " (rest argv))
                                                            (assoc env :via :eval)))
      (= "find" head)                (into [inv] (find-exec-invs opts argv env))
      (str/includes? (first argv) "/") (into [inv] (exec-script-invs opts (first argv) env))
      :else                          [inv])))

(defn- word-sub-invs
  [opts words env]
  (mapcat #(list-invs opts % (assoc env :via (or (:via env) :substitution)))
          (mapcat w/sub-bodies words)))

(defn- redirect-data
  [r]
  {:op (:op r) :fd (:fd r) :target (some-> (:target r) w/word-str)})

(defn- simple-invs
  [opts cmd env]
  (let [words (concat (:assigns cmd) (:words cmd) (keep :target (:redirects cmd)))
        argv  (mapv w/word-str (:words cmd))
        vars  (reduce (fn [vs a]
                        (let [[_ k v] (re-matches #"(?s)([A-Za-z_][A-Za-z0-9_]*)=(.*)" (w/word-str a))
                              v       (expand-path vs v)]
                          (if (and k v) (assoc vs k v) vs)))
                      (:vars opts)
                      (:assigns cmd))]
    (into (vec (word-sub-invs opts words env))
          (when (seq argv)
            (argv-invs (assoc opts :vars vars) argv
                       (mapv redirect-data (:redirects cmd)) env)))))

(defn- pipeline-invs
  [opts pipeline env]
  (let [env (assoc env :pipeline (swap! (:pipeline-ids opts) inc))]
    (mapcat #(command-invs opts % env) (:stages pipeline))))

(defn- cd-target
  "Where a pipeline that is a bare `cd` moves the shell, as {:cwd dir}; nil
   when the pipeline is not a `cd`. `:cwd` is nil when the target cannot be
   known (`cd -`, an unknown variable, a relative target with no cwd)."
  [opts env pipeline]
  (let [[stage & more] (:stages pipeline)]
    (when (and (nil? more) (= :simple (:type stage)))
      (let [argv (mapv w/word-str (:words stage))]
        (when (= "cd" (first argv))
          (let [ops    (remove #(str/starts-with? % "-") (rest argv))
                target (cond (some #{"-"} (rest argv)) nil
                             (empty? ops)              (get (:vars opts) "HOME")
                             :else                     (expand-path (:vars opts) (first ops)))
                dir    (resolve-path (:cwd env) target)]
            {:cwd (when (and dir (str/starts-with? dir "/")) dir)}))))))

(defn- assigned-vars
  "The shell variables a pipeline that only assigns sets for the commands
   after it (`U=/srv; ...`, `export U=/srv; ...`), as {name value}; nil when
   it is not such a pipeline. A value naming an unknown variable is dropped."
  [opts env pipeline]
  (let [[stage & more] (:stages pipeline)]
    (when (and (nil? more) (= :simple (:type stage)))
      (let [argv (mapv w/word-str (:words stage))
            toks (cond (empty? argv)                              (map w/word-str (:assigns stage))
                       (#{"export" "declare" "local" "readonly"} (first argv)) (rest argv))]
        (when toks
          (reduce (fn [vs t]
                    (let [[_ k v] (re-matches #"(?s)([A-Za-z_][A-Za-z0-9_]*)=(.*)" t)
                          v       (expand-path (merge (:vars opts) (:vars env) vs) v)]
                      (if (and k v) (assoc vs k v) vs)))
                  {}
                  toks))))))

(defn- and-or-invs
  "[invocations env'] for one and-or list: its pipelines in order, each bare
   `cd` moving `:cwd` and each bare assignment setting `:vars` for the
   pipelines after it."
  [opts node env]
  (reduce (fn [[out env] pl]
            [(into out (pipeline-invs opts pl env))
             (let [env (if-let [{:keys [cwd]} (cd-target opts env pl)] (assoc env :cwd cwd) env)]
               (if-let [vs (not-empty (assigned-vars opts env pl))]
                 (update env :vars merge vs)
                 env))])
          [[] env]
          (cons (:first node) (map :pipeline (:rest node)))))

(defn- list-invs
  "The invocations of a command list, its items in order. A `cd` in one item
   moves `:cwd` for the items after it, unless that item runs in the
   background."
  [opts node env]
  (first
   (reduce (fn [[out env] {:keys [node background?]}]
             (let [[invs env'] (and-or-invs opts node (cond-> env background? (assoc :background? true)))]
               [(into out invs) (if background? env env')]))
           [[] env]
           (:items node))))

(defn- command-invs
  [opts cmd env]
  (case (:type cmd)
    :simple            (simple-invs opts cmd env)
    (:subshell :group) (list-invs opts (:body cmd) env)
    :if                (concat (mapcat (fn [{:keys [cond then]}]
                                         (concat (list-invs opts cond env) (list-invs opts then env)))
                                       (:clauses cmd))
                               (when (:else cmd) (list-invs opts (:else cmd) env)))
    (:while :until)    (concat (list-invs opts (:cond cmd) env) (list-invs opts (:body cmd) env))
    :for               (concat (word-sub-invs opts (:words cmd) env) (list-invs opts (:body cmd) env))
    :for-arith         (list-invs opts (:body cmd) env)
    :case              (concat (word-sub-invs opts (keep identity [(:word cmd)]) env)
                               (mapcat #(list-invs opts (:body %) env) (:arms cmd)))
    :function          (command-invs opts (:body cmd) env)
    :cond              (word-sub-invs opts (:words cmd) env)
    []))

(defn- text-invs
  [opts text env]
  (let [{:keys [ok diagnostics]} (p/parse text)]
    (swap! (:diags opts) into (map #(assoc % :script (:script env)) diagnostics))
    (list-invs opts ok env)))

;;; ===========================================================================
;;; Entry and views
;;; ---------------------------------------------------------------------------

(defn analyze
  "Everything shell text `text` would run.

   opts:
     :source       an IScriptSource; scripts are not followed without one
     :read-script  (fn [path] -> text|nil), for a caller that would rather
                   hand over a fn than implement the protocol
     :vars         {\"HOME\" \"/srv/u\" ...} used to resolve a script path
     :cwd          absolute directory the text runs in; a relative script
                   path is read from it, and a bare `cd` moves it for the
                   commands after it
     :max-depth    script nesting bound, default 4

   Returns {:invocations [..] :unresolved [..] :diagnostics [..]}. A script the
   source cannot read, or a path naming an unknown variable, is listed under
   :unresolved and never guessed at."
  ([text] (analyze text {}))
  ([text {:keys [source read-script vars cwd max-depth]}]
   (let [opts {:source       (or source
                                 (when read-script (->FnScripts read-script))
                                 (->NoScripts))
               :vars         (or vars {})
               :max-depth    (or max-depth 4)
               :pipeline-ids (atom 0)
               :diags        (atom [])
               :argv-invs    argv-invs}
         all  (try (vec (text-invs opts (str text) {:depth 0 :seen #{} :cwd cwd}))
                   (catch #?(:clj Throwable :cljs :default) e
                     (swap! (:diags opts) conj {:offset 0 :message (str "analysis failure: " (ex-message e))})
                     []))]
     {:invocations (filterv :argv all)
      :unresolved  (filterv :unresolved all)
      :diagnostics @(:diags opts)})))

(def ^:private write-ops #{">" ">>" ">|" "&>" "&>>" "<>"})

(def ^:private dest-verbs #{"cp" "mv" "install" "ln" "rsync"})

(defn- operands [argv] (vec (remove #(str/starts-with? % "-") (rest argv))))

(defn writes
  "Paths the invocations put bytes into: redirection targets, `tee` operands,
   `dd of=`, the destination of cp/mv/install/ln/rsync, and the files an
   in-place sed/perl edits."
  [invocations]
  (vec
   (distinct
    (mapcat
     (fn [{:keys [argv head redirects]}]
       (concat
        (keep (fn [{:keys [op target]}]
                (cond
                  (write-ops op) target
                  (and (= ">&" op) target (not (re-matches #"[0-9]+|-" target))) target))
              redirects)
        (case head
          "tee"  (operands argv)
          "dd"   (keep #(second (re-matches #"of=(.+)" %)) (rest argv))
          ("sed" "perl") (when (some #(re-matches #"--in-place(=.*)?|-[a-zA-Z]*i.*" %) (rest argv))
                           (rest (operands argv)))
          (when (dest-verbs head) (some-> (peek (operands argv)) vector)))))
     invocations))))

(def ^:private reader-verbs
  #{"cat" "head" "tail" "less" "more" "nl" "tac" "bat" "batcat"})

(def ^:private program-then-file-verbs
  #{"sed" "awk" "gawk" "grep" "egrep" "fgrep" "rg"})

(defn reads
  "Paths whose CONTENT the invocations put on stdout: `<` redirections, the
   operands of cat/head/tail and friends, and the file operands of
   sed/awk/grep (everything after the program or pattern)."
  [invocations]
  (vec
   (distinct
    (mapcat
     (fn [{:keys [argv head redirects]}]
       (concat
        (keep (fn [{:keys [op target]}] (when (= "<" op) target)) redirects)
        (cond
          (reader-verbs head) (operands argv)
          (program-then-file-verbs head)
          (if (some #{"-e" "-f" "--regexp" "--file" "--expression"} (rest argv))
            (operands argv)
            (rest (operands argv)))
          :else nil)))
     invocations))))

(defn heads
  "The set of program names the invocations run."
  [invocations]
  (into #{} (map :head) invocations))

(defn unbounded-background
  "Backgrounded invocations no `timeout` bounds. A pipeline is bounded when any
   of its stages is, since killing one stage ends the rest."
  [invocations]
  (let [bounded (into #{} (comp (filter :bound-s) (map :pipeline)) invocations)]
    (filterv #(and (:background? %) (not (:bound-s %)) (not (bounded (:pipeline %))))
             invocations)))

(defn segments
  "The invocations as token vectors, the form a tokenizing matcher reads:
   argv followed by each redirection as an operator token and its target."
  [invocations]
  (mapv (fn [{:keys [argv redirects]}]
          (into (vec argv)
                (mapcat (fn [{:keys [fd op target]}]
                          (cond-> [(str fd op)] target (conj target))))
                redirects))
        invocations))
