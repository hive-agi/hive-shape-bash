(ns hive-shape-bash.effects-test
  (:require [clojure.test :refer [deftest is are testing]]
            [hive-shape-bash.effects :as fx]))

(defn- invs
  ([s] (invs s {}))
  ([s opts] (:invocations (fx/analyze s opts))))

(defn- heads [s] (mapv :head (invs s)))

(def scan-script
  "#!/usr/bin/env bash
T=\"${CLAUDE_JOB_DIR:?}/tmp\"
find \"$HOME/PP\" -xdev \\( -name node_modules -o -name .git \\) -prune -o -type d \\
  \\( -name target -o -name zig-out \\) -prune -print 2>/dev/null \\
  > \"$T/builddirs.txt\"
while read -r d; do
  n=$(basename \"$d\"); p=$(dirname \"$d\")
  if [ \"$n\" = target ] && [ ! -f \"$p/Cargo.toml\" ]; then continue; fi
  du -s \"$d\" 2>/dev/null
done < \"$T/builddirs.txt\" | sort -rn > \"$T/buildsizes.txt\"
wc -l < \"$T/buildsizes.txt\"
awk '{s+=$1} END {printf \"total %.1f GB\\n\", s/1048576}' \"$T/buildsizes.txt\"
")

(def root "/srv/u")

(def source
  (fx/->MapScripts {(str root "/x/scan.sh")   scan-script
                    (str root "/x/commit.sh") "git add -A\ngit commit -m wip\n"
                    (str root "/x/a.sh")      (str "bash " root "/x/b.sh\necho a\n")
                    (str root "/x/b.sh")      (str "source " root "/x/a.sh\necho b\n")}))

(def opts {:source source :vars {"HOME" root}})

(deftest a-script-is-judged-by-what-it-runs
  (let [{:keys [invocations unresolved diagnostics]}
        (fx/analyze "timeout 1700 bash \"$HOME/x/scan.sh\"" opts)]
    (is (= [] diagnostics))
    (is (= [] unresolved))
    (testing "the outer call and every command of the script are seen"
      (is (= #{"bash" "find" "read" "basename" "dirname" "[" "continue" "du" "sort" "wc" "awk"}
             (fx/heads invocations))))
    (testing "no git anywhere"
      (is (not (contains? (fx/heads invocations) "git"))))
    (testing "the timeout bounds the script's own commands"
      (is (every? #(= 1700.0 (:bound-s %)) invocations)))
    (testing "what the script writes"
      (is (= ["/dev/null" "$T/builddirs.txt" "$T/buildsizes.txt"] (fx/writes invocations))))
    (testing "script commands say where they came from"
      (is (= #{(str root "/x/scan.sh")} (into #{} (keep :script) invocations)))
      (is (= :script (:via (first (filter #(= "find" (:head %)) invocations))))))))

(deftest a-noexec-shell-runs-nothing
  (let [git? #(contains? (fx/heads (invs % opts)) "git")]
    (testing "a syntax check parses the script and runs none of it"
      (are [cmd] (not (git? cmd))
        "bash -n $HOME/x/commit.sh"
        "sh -n $HOME/x/commit.sh"
        "bash -nx $HOME/x/commit.sh"
        "bash -xn $HOME/x/commit.sh"
        "bash --noexec $HOME/x/commit.sh"
        "bash -o noexec $HOME/x/commit.sh"
        "timeout 30 bash -n $HOME/x/commit.sh"
        "bash -n -c 'git push'"))
    (testing "the shell itself is still an invocation"
      (is (= ["bash"] (heads "bash -n /srv/u/x/commit.sh"))))
    (testing "anything that runs the script is still followed"
      (are [cmd] (git? cmd)
        "bash $HOME/x/commit.sh"
        "bash $HOME/x/commit.sh -n"
        "bash -x $HOME/x/commit.sh"
        "bash -o pipefail $HOME/x/commit.sh"
        "source $HOME/x/commit.sh"
        ". $HOME/x/commit.sh"
        "bash -c 'git push'"
        "bash -n /dev/null; bash $HOME/x/commit.sh"))
    (testing "noexec? reads only the shell's own leading options"
      (is (true? (fx/noexec? ["-n" "f.sh"])))
      (is (false? (fx/noexec? ["f.sh" "-n"])))
      (is (false? (fx/noexec? ["--" "-n"])))
      (is (false? (fx/noexec? ["-o" "pipefail" "f.sh"])))
      (is (false? (fx/noexec? ["--norc" "f.sh"]))))))

(deftest a-syntax-check-of-a-script-runs-nothing-in-it
  (testing "trifecta: bash -n / -o noexec parses the script and executes none of it"
    (are [cmd] (= ["bash"] (mapv :head (invs cmd opts)))
      "bash -n /srv/u/x/commit.sh"
      "bash -en /srv/u/x/commit.sh"
      "bash -o noexec /srv/u/x/commit.sh"))
  (testing "teeth: a shell that executes the script is still judged by what it runs"
    (are [cmd] (= ["bash" "git" "git"] (mapv :head (invs cmd opts)))
      "bash /srv/u/x/commit.sh"
      "bash -e /srv/u/x/commit.sh"
      "bash -o pipefail /srv/u/x/commit.sh")))

(deftest a-script-path-in-a-variable-the-command-assigned-is-followed
  (testing "trifecta+teeth: the path is resolved however the variable was set"
    (are [cmd] (= ["git" "git"] (filterv #{"git"} (mapv :head (invs cmd opts))))
      "U=/srv/u/x; bash $U/commit.sh"
      "U=/srv/u/x && bash \"$U/commit.sh\""
      "export U=/srv/u/x; sh ${U}/commit.sh"
      "U=/srv/u; V=$U/x; . $V/commit.sh"))
  (testing "a variable nobody assigned stays unresolved, never guessed"
    (let [{:keys [invocations unresolved]} (fx/analyze "bash $NOPE/commit.sh" opts)]
      (is (= ["bash"] (mapv :head invocations)))
      (is (= [:unknown-variable] (mapv :reason unresolved))))))

(deftest a-relative-script-is-read-from-the-current-directory
  (let [git? #(contains? (fx/heads (:invocations (fx/analyze % (assoc opts :cwd (str root "/x"))))) "git")]
    (testing "the call's own directory"
      (is (git? "bash commit.sh"))
      (is (git? "bash ./commit.sh"))
      (is (git? "source ../x/commit.sh")))
    (testing "a cd earlier in the same and-or list, or the same command list"
      (is (git? "cd /srv/u/x && bash commit.sh"))
      (is (git? "cd /srv && cd u/x && bash commit.sh"))
      (is (git? "cd /srv/u/x; bash commit.sh"))
      (is (git? "cd .. && cd x && bash commit.sh")))
    (testing "a cd that does not reach the later command"
      (is (not (git? "cd /elsewhere && bash commit.sh")))
      (is (not (git? "(cd /elsewhere) && bash ../elsewhere/commit.sh")))
      (is (git? "(cd /elsewhere) && bash commit.sh") "a subshell cd stays inside it")
      (is (git? "cd /elsewhere & bash commit.sh") "a backgrounded cd moves nothing")
      (is (not (git? "cd - && bash commit.sh")) "an unknowable target is not guessed"))
    (testing "no cwd: a relative path stays unresolved"
      (let [{:keys [unresolved invocations]} (fx/analyze "bash commit.sh" opts)]
        (is (not (contains? (fx/heads invocations) "git")))
        (is (= [:unreadable] (mapv :reason unresolved)))))))

(deftest a-script-run-as-the-command-word-is-followed
  ;; an earlier bug report: `./kc-fiscal.sh` read a Secret's
  ;; .data and passed, while the same command inline was refused, because only
  ;; `bash x.sh` / `source x` were followed.
  (let [src  (fx/->MapScripts {(str root "/x/commit.sh")  "git add -A\ngit commit -m wip\n"
                               (str root "/bin/deploy")   "#!/usr/bin/env bash\ngit push\n"
                               (str root "/bin/shdeploy") "#!/bin/sh -e\ngit push\n"
                               (str root "/bin/py")       "#!/usr/bin/python3\ngit push\n"
                               (str root "/bin/blob")     "git push\n"})
        o    {:source src :vars {"HOME" root} :cwd (str root "/x")}
        git? #(contains? (fx/heads (:invocations (fx/analyze % o))) "git")]
    (testing "a .sh run by path, relative or absolute"
      (is (git? "./commit.sh"))
      (is (git? (str root "/x/commit.sh")))
      (is (git? "timeout 60 ./commit.sh") "through a wrapper"))
    (testing "a shell shebang makes an extensionless file a script"
      (is (git? (str root "/bin/deploy")))
      (is (git? (str root "/bin/shdeploy"))))
    (testing "not a shell script: not followed"
      (is (not (git? (str root "/bin/py"))) "another language's shebang")
      (is (not (git? (str root "/bin/blob"))) "no shebang, no .sh"))
    (testing "a bare command name is not a path"
      (is (not (git? "commit.sh"))))
    (testing "an unreadable path answers nothing extra, not an unresolved"
      (is (= [] (:unresolved (fx/analyze "/usr/bin/true" o)))))))

(deftest resolve-path-folds-dots
  (are [cwd path out] (= out (fx/resolve-path cwd path))
    "/a/b" "c.sh"       "/a/b/c.sh"
    "/a/b" "./c.sh"     "/a/b/c.sh"
    "/a/b" "../c.sh"    "/a/c.sh"
    "/a/b" "/z//y.sh"   "/z/y.sh"
    nil    "c.sh"       "c.sh"
    "/a"   nil          nil
    "/"    "../../x"    "/x"))

(deftest a-script-that-runs-git-shows-git
  (let [is* (invs "cd /r && bash ~/x/commit.sh" opts)]
    (is (= [["git" "add" "-A"] ["git" "commit" "-m" "wip"]]
           (mapv :argv (filter #(= "git" (:head %)) is*))))))

(deftest a-script-path-resolves-through-prefix-assignments-and-a-plain-fn
  (let [read-script (fn [path] (when (= path (str root "/jobs/1/tmp/scan.sh")) "find . -type d\ndu -s .\n"))
        o           {:read-script read-script :vars {"HOME" root}}]
    (testing "a command-prefix assignment feeds the path of the script it runs"
      (is (= ["bash" "find" "du"]
             (mapv :head (invs "JOB=\"$HOME/jobs/1\" timeout 1700 bash \"$JOB/tmp/scan.sh\"" o)))))
    (testing "the assignment does not outlive its command"
      (is (= [:unknown-variable]
             (mapv :reason (:unresolved (fx/analyze "JOB=/x true; bash \"$JOB/tmp/scan.sh\"" o))))))))

(deftest unreadable-and-unknown-scripts-are-reported-not-guessed
  (is (= [{:unresolved "/nope.sh" :reason :unreadable :depth 0}]
         (:unresolved (fx/analyze "bash /nope.sh" opts))))
  (is (= [{:unresolved "$WHERE/x.sh" :reason :unknown-variable :depth 0}]
         (:unresolved (fx/analyze "bash $WHERE/x.sh" opts))))
  (is (= [] (:unresolved (fx/analyze "bash -c 'ls'" opts)))))

(deftest script-cycles-end
  (let [r (fx/analyze (str "bash " root "/x/a.sh") opts)]
    (is (= ["bash" "bash" "source" "echo" "echo"] (mapv :head (:invocations r))))))

(deftest depth-is-bounded
  (is (= [:too-deep]
         (mapv :reason (:unresolved (fx/analyze (str "bash " root "/x/a.sh")
                                                (assoc opts :max-depth 1)))))))

(deftest wrappers-are-read-through
  (are [s argv wrappers] (= [argv wrappers] ((juxt :argv :wrappers) (first (invs s))))
    "nohup sleep 600"               ["sleep" "600"]   ["nohup"]
    "env FOO=1 nice -n 5 sleep 9"   ["sleep" "9"]     ["env" "nice"]
    "timeout -k 5 600 make -j4"     ["make" "-j4"]    ["timeout"]
    "sudo -u bob stdbuf -oL cmd x"  ["cmd" "x"]       ["sudo" "stdbuf"]
    "/usr/bin/time -f %e ls"        ["ls"]            ["time"]
    "exec setsid cmd"               ["cmd"]           ["exec" "setsid"])
  (is (= [] (invs "command -v rg")))
  (is (= 600.0 (:bound-s (first (invs "timeout 10m make")))))
  (is (= 5.0 (:bound-s (first (invs "timeout 600 timeout 5 make"))))))

(deftest nested-commands-are-found
  (is (= ["bash" "git"] (heads "bash -c 'git add -A'")))
  (is (= ["sh" "git"] (heads "sh -lc \"git push --force\"")))
  (is (= ["git" "echo"] (heads "echo $(git rev-parse HEAD)")))
  (is (= ["date" "echo"] (heads "echo `date`")))
  (is (= ["sort" "sort" "diff"] (heads "diff <(sort a) <(sort b)")))
  (is (= ["find" "rm"] (heads "find . -name '*.tmp' -exec rm -f {} \\;")))
  (is (= ["find" "grep"] (heads "find . -type f | xargs grep -l foo")))
  (is (= ["grep" "-l" "foo"] (:argv (second (invs "find . -type f | xargs grep -l foo")))))
  (is (= ["eval" "git"] (heads "eval 'git status'")))
  (is (= ["echo"] (heads "echo 'git add -A'")))
  (is (= ["a" "b" "c" "d" "e"] (heads "if a; then b; else c; fi; for x in 1; do d; done; f() { e; }"))))

(deftest find-binds-its-placeholder-to-what-it-selects
  (testing "the selection, as globs"
    (are [cmd sel] (= sel (fx/find-selection (:argv (first (invs cmd)))))
      "find src -name '*.clj'"                 ["src/**/*.clj"]
      "find . -type f"                         ["./**/*"]
      "find a/ b -iname '*.SH'"                ["a/**/*.SH" "b/**/*.SH"]
      "find -name x"                           ["./**/x"]
      "find . -path './src/*.clj' -print"      ["./src/*.clj"]
      "find / -xdev \\( -name a -o -name b \\)" ["/**/a" "/**/b"]))
  (testing "-exec runs once per glob, {} bound to it"
    (is (= [["sed" "-i" "s/a/b/" "src/**/*.clj"]]
           (mapv :argv (filter #(= :find-exec (:via %))
                               (invs "find src -name '*.clj' -exec sed -i s/a/b/ {} +")))))
    (is (= ["find" "sh" "git"] (heads "find . -name x -exec sh -c 'git add {}' \\;"))))
  (testing "-delete is an rm of the selection"
    (is (= [["rm" "-f" "./**/*.orig"]]
           (mapv :argv (filter #(= :find-delete (:via %)) (invs "find . -name '*.orig' -delete"))))))
  (testing "a read-only walk runs nothing else"
    (is (= ["find"] (heads "find / -xdev -maxdepth 3 -size +100M -print0")))))

(deftest unbounded-background-reads-the-effect
  (are [s expected] (= expected (mapv :head (fx/unbounded-background (invs s))))
    "sleep 600 &"                        ["sleep"]
    "timeout 9 sleep 600 &"              []
    "make > log 2>&1 &"                  ["make"]
    "timeout 600 make 2>&1 | tail -5 &"  []
    "make 2>&1 | tail &"                 ["make" "tail"]
    "echo 'a & b'"                       []
    "echo \"sleep 600\" &"               ["echo"]
    "ls"                                 []
    "(cd x && timeout 9 make) &"         ["cd"]))

(deftest reads-and-writes
  (is (= ["src/a.clj"] (fx/reads (invs "sed -n 1,5p src/a.clj"))))
  (is (= ["a" "b"] (fx/reads (invs "cat a b | grep x"))))
  (is (= ["f"] (fx/reads (invs "grep -n foo f"))))
  (is (= ["in"] (fx/reads (invs "wc -l < in"))))
  (is (= ["out"] (fx/writes (invs "echo x > out"))))
  (is (= ["a.clj"] (fx/writes (invs "sed -i s/a/b/ a.clj"))))
  (is (= ["dst"] (fx/writes (invs "cp -r src dst"))))
  (is (= ["f" "log"] (fx/writes (invs "make 2>&1 | tee log >> f"))))
  (is (= [] (fx/writes (invs "make 2>&1 >&2")))))

(deftest segments-are-what-a-tokenizing-matcher-reads
  (is (= [["git" "add" "-A"] ["tee" "src/a.clj" ">" "/dev/null" "2>&" "1"]]
         (fx/segments (invs "git add -A; tee src/a.clj > /dev/null 2>&1")))))

(deftest analysis-is-total
  (are [s] (map? (fx/analyze s opts))
    nil "" "(((" "echo $(" "bash" "bash -c" "source" "timeout" "find -exec"))
