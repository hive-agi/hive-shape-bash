(ns hive-shape-bash.imports-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-bash.imports :as im]
            [hive-shape-bash.index :as ix]))

(def ^:private text
  (str "#!/bin/sh\n"
       "source ./lib.sh\n"
       ". common.sh\n"
       "source \"$DIR/dyn.sh\"\n"
       "f() {\n"
       "  . ./inner.sh\n"
       "}\n"))

(deftest static-source-targets-only
  (is (= ["./lib.sh" "common.sh" "./inner.sh"] (im/imported text)))
  (is (= [2 3 6] (mapv :line (im/sources text))))
  (is (= [true true false] (mapv :top-level? (im/sources text)))))

(deftest imports-know-their-form
  (is (= ["" "" "f"] (mapv :form (im/form-imports text (ix/forms text))))))

(deftest edit-imports-laws
  (testing "the empty edit is the identity"
    (is (= {:ok text} (im/edit-imports text {}))))
  (testing "removing an absent path is a no-op"
    (is (= {:ok text} (im/edit-imports text {:remove ["nope.sh"]}))))
  (testing "remove drops the line, add lands after the last top-level source"
    (let [out (:ok (im/edit-imports text {:remove ["common.sh"] :add ["x y.sh"]}))]
      (is (= ["./lib.sh" "x y.sh" "./inner.sh"] (im/imported out)))
      (is (re-find #"source 'x y.sh'" out))))
  (testing "not ImportOps is refused"
    (is (:error (im/edit-imports text {:bogus ["x"]})))
    (is (:error (im/edit-imports text {:remove [""]})))))
