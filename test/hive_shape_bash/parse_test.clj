(ns hive-shape-bash.parse-test
  (:require [clojure.test :refer [deftest is are testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-bash.parse :as p]
            [hive-shape-bash.word :as w]))

(defn- ok [s] (:ok (p/parse s)))
(defn- diags [s] (:diagnostics (p/parse s)))
(defn- first-node [s] (:node (first (:items (ok s)))))
(defn- first-cmd [s] (-> (first-node s) :first :stages first))
(defn- argv [cmd] (mapv w/word-str (:words cmd)))

(deftest well-formed-text-has-no-diagnostics
  (are [s] (= [] (diags s))
    ""
    "ls"
    "ls -la /tmp"
    "a && b || c; d & e"
    "a | b |& c"
    "! grep -q x f"
    "echo 'a & b' \"c ; d\" e\\ f"
    "echo $HOME ${X:-y} ${#arr[@]} $1 $@ $? $$"
    "x=$(ls | wc -l) y=`date` z=$((1 + 2))"
    "diff <(sort a) <(sort b)"
    "make > log 2>&1 &"
    "cmd &> all.txt; cmd 2>/dev/null >>out <in"
    "cat <<EOF\nhello $x\nEOF\necho after"
    "cat <<-'EOF'\n\tbody\n\tEOF\n"
    "grep -q x <<< \"$y\""
    "(cd x && make) > log"
    "{ a; b; }"
    "if a; then b; elif c; then d; else e; fi"
    "while read -r d; do echo \"$d\"; done < f | sort -rn > g"
    "until test -f x; do sleep 1; done"
    "for f in *.sh a b; do echo $f; done"
    "for f; do echo $f; done"
    "for ((i=0; i<3; i++)); do echo $i; done"
    "case $x in a|b) echo ab ;; *.txt) echo t ;& *) : ;; esac"
    "f() { echo hi; }\nfunction g { echo g; }\nf; g"
    "[[ -f x && $y == z* ]] && echo ok"
    "(( n++ )); echo $n"
    "arr=(a b c); arr+=(d); echo ${arr[1]}"
    "echo @(a|b) !(c)"
    "# a comment\nls # trailing\n"
    "a \\\n  b"
    "find . \\( -name a -o -name b \\) -prune -o -type d -print"
    "X=1 Y=2 env Z=3 cmd arg"
    "echo \"a $(echo \"nested $(date)\") b\""
    "bash -c 'until x; do sleep 1; done'"))

(deftest broken-text-is-a-diagnostic-not-a-throw
  (are [s] (seq (diags s))
    "echo 'open"
    "echo \"open"
    "echo $(ls"
    "if a; then b"
    "( a; b"
    "a |"
    "a &&"
    "case x in a) b"
    "cat <<EOF\nno end"
    ")"))

(deftest simple-command-shape
  (let [c (first-cmd "X=1 Y=\"two\" cmd -a 'b c' \"d $e\" >out 2>&1")]
    (is (= :simple (:type c)))
    (is (= ["X=1" "Y=two"] (mapv w/word-str (:assigns c))))
    (is (= ["cmd" "-a" "b c" "d $e"] (argv c)))
    (is (= [[nil ">" "out"] ["2" ">&" "1"]]
           (mapv (juxt :fd :op (comp w/word-str :target)) (:redirects c))))))

(deftest quoting-decides-what-a-word-is
  (testing "a quoted operator is text"
    (is (= ["echo" "a & b"] (argv (first-cmd "echo 'a & b'"))))
    (is (= 1 (count (:items (ok "echo \"sleep 600 &\""))))))
  (testing "static? separates literals from expansions"
    (let [[a b c] (:words (first-cmd "x 'lit' \"$v\""))]
      (is (w/static? a))
      (is (w/static? b))
      (is (not (w/static? c)))))
  (testing "a reserved word is reserved only when bare"
    (is (= :simple (:type (first-cmd "'if' x"))))
    (is (= :if (:type (first-cmd "if x; then y; fi"))))))

(deftest a-dollar-before-a-closing-quote-is-a-literal
  (testing "inside double quotes `$\"` and `$'` start nothing"
    (are [s] (= [] (diags s))
      "grep -q \"^${NAME}$\""
      "grep -v \"\\-rc0$\" || true"
      "echo \"it's $'not ansi' here\""
      "if ! docker ps | grep -q \"^${C}$\"; then exit 1; fi")
    (is (= ["grep" "-q" "^${NAME}$"] (argv (first-cmd "grep -q \"^${NAME}$\"")))))
  (testing "outside quotes they still do"
    (is (= ["echo" "a\\tb"] (argv (first-cmd "echo $'a\\tb'"))))))

(deftest list-structure
  (let [items (:items (ok "a && b || c; d & e"))]
    (is (= [false true false] (mapv :background? items)))
    (is (= ["&&" "||"] (mapv :op (:rest (:node (first items)))))))
  (is (= 3 (count (:stages (:first (first-node "a | b |& c"))))))
  (is (true? (:negated? (:first (first-node "! a"))))))

(deftest heredoc-bodies-attach-to-their-redirection
  (let [c (first-cmd "cat <<EOF\nline 1\nline 2\nEOF\necho after")
        r (first (:redirects c))]
    (is (= "line 1\nline 2" (:body r)))
    (is (false? (:quoted? r)))
    (is (= 2 (count (:items (ok "cat <<EOF\nline 1\nEOF\necho after"))))))
  (is (= "\tbody" (:body (first (:redirects (first-cmd "cat <<-'E'\n\tbody\n\tE\n"))))))
  (is (true? (:quoted? (first (:redirects (first-cmd "cat <<'E'\nx\nE\n")))))))

(deftest compound-commands
  (let [c (first-cmd "if a; then b; elif c; then d; else e; fi")]
    (is (= :if (:type c)))
    (is (= 2 (count (:clauses c))))
    (is (some? (:else c))))
  (let [c (first-cmd "for f in a b c; do echo $f; done")]
    (is (= [:for "f" 3] [(:type c) (:var c) (count (:words c))])))
  (let [c (first-cmd "case $x in a|b) one ;; *) two ;; esac")]
    (is (= :case (:type c)))
    (is (= [2 1] (mapv (comp count :patterns) (:arms c))))
    (is (= [";;" ";;"] (mapv :term (:arms c)))))
  (let [c (first-cmd "f() { echo hi; }")]
    (is (= [:function "f" :group] [(:type c) (:name c) (:type (:body c))])))
  (let [c (first-cmd "while a; do b; done < in > out")]
    (is (= :while (:type c)))
    (is (= ["<" ">"] (mapv :op (:redirects c))))))

(deftest substitutions-carry-their-parsed-body
  (let [c    (first-cmd "echo $(ls | wc -l) `date` <(sort a)")
        subs (mapcat w/sub-bodies (:words c))]
    (is (= 3 (count subs)))
    (is (= 2 (count (:stages (:first (:node (first (:items (first subs)))))))))))

(deftest line-col-is-one-based
  (is (= {:line 1 :col 1} (p/line-col "ab\ncd" 0)))
  (is (= {:line 2 :col 2} (p/line-col "ab\ncd" 4))))

(defspec parse-is-total 300
  (prop/for-all [s (gen/fmap #(apply str %)
                             (gen/vector (gen/elements (seq "ab $(){}[]<>|&;'\"`\\\n\t#=!-")) 0 40))]
    (let [r (p/parse s)]
      (and (map? (:ok r)) (vector? (:diagnostics r))))))
