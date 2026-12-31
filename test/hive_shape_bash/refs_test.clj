(ns hive-shape-bash.refs-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-bash.index :as ix]
            [hive-shape-bash.refs :as r]))

(def ^:private text
  (str "#!/bin/bash\n"
       "log() { echo \"$@\" >&2; }\n"
       "function build {\n"
       "  log building\n"
       "  sudo make -j4 | tee out.txt\n"
       "  helper_from_lib\n"
       "  inner() { git status; }\n"
       "}\n"
       "build && log done\n"
       "timeout 5 curl -s http://x\n"))

(deftest calls-and-programs-per-form
  (let [fs    (ix/forms text)
        known (into #{"helper_from_lib"} (keep :name fs))
        by    (into {} (map (juxt :key #(r/form-refs % known))) fs)]
    (testing "the script body calls functions and runs curl, wrapper removed"
      (is (= {:calls ["build" "log"] :programs ["curl"]} (get by ""))))
    (testing "a function's calls include ones from sourced files; nested defs are their own form"
      (is (= {:calls ["log" "helper_from_lib"] :programs ["make" "tee"]} (get by "build"))))
    (is (= {:calls [] :programs ["git"]} (get by "inner")))
    (testing "builtins are neither calls nor programs"
      (is (= {:calls [] :programs []} (get by "log"))))))

(deftest name-sites-slice-to-the-name
  (let [sites (r/name-sites text "log")
        lines (vec (clojure.string/split-lines text))]
    (is (= [:def :use :use] (mapv :kind sites)))
    (doseq [{:keys [line col end-col]} sites]
      (is (= "log" (subs (lines (dec line)) (dec col) (dec end-col)))))
    (is (= [:def :use] (mapv :kind (r/name-sites text "build"))))
    (is (= 10 (:col (first (r/name-sites text "build")))))))
