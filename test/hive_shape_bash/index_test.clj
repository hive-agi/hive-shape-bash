(ns hive-shape-bash.index-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-bash.index :as ix]))

(def ^:private text
  (str "#!/bin/bash\n"            ; 1
       "set -e\n"                 ; 2
       "greet() {\n"              ; 3
       "  echo \"hi $1\"\n"       ; 4
       "}\n"                      ; 5
       "function build {\n"       ; 6
       "  inner() { make; }\n"    ; 7
       "  inner\n"                ; 8
       "}\n"                      ; 9
       "greet world\n"            ; 10
       "build\n"))                ; 11

(deftest one-form-per-function-plus-the-script
  (let [fs (ix/forms text)]
    (is (= [:script :function :function :function] (mapv :kind fs)))
    (is (= [nil "greet" "build" "inner"] (mapv :name fs)))
    (testing "lines are 1-based and inclusive"
      (is (= [[1 11] [3 5] [6 9] [7 7]] (mapv (juxt :line :end-line) fs))))
    (testing "source text is the definition itself"
      (is (= "greet() {\n  echo \"hi $1\"\n}" (:src (second fs))))
      (is (= "inner() { make; }" (:src (nth fs 3)))))))

(deftest the-script-body-leaves-out-function-definitions
  (let [items (-> (ix/forms text) first :body first :items)]
    (is (= 3 (count items)))))

(deftest a-redefinition-gets-its-own-key
  (let [fs (ix/forms "f() { a; }\nf() { b; }\n")]
    (is (= ["" "f" "f@2"] (mapv :key fs)))))

(deftest form-at-finds-the-function-starting-on-a-line
  (let [fs (ix/forms text)]
    (is (= "build" (:name (ix/form-at fs 6))))
    (is (nil? (ix/form-at fs 4)))))

(deftest total-on-garbage
  (is (= :script (:kind (first (ix/forms "if then ((( fi } )"))))))
