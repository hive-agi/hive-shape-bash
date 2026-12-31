(ns hive-shape-bash.module-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-bash.module :as module]))

(defn- with-root
  "Run `f` with a temp directory holding `files` (root-relative path -> text)."
  [files f]
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "shape-bash-module-" (System/nanoTime)))
              (.mkdirs))]
    (try
      (doseq [[rel text] files]
        (let [file (io/file dir rel)]
          (.mkdirs (.getParentFile file))
          (spit file text)))
      (f (.getAbsolutePath dir))
      (finally
        (doseq [^java.io.File g (reverse (file-seq dir))] (.delete g))))))

(def script "#!/bin/sh\ngreet() { echo hi; }\ngreet\n")

(deftest a-module-address-has-no-slash
  (with-root {"bin/tool.sh" script}
    (fn [root]
      (let [{:keys [nodes packages]} (module/index-module root {})]
        (is (= #{"bin.tool.sh"} (set (map :module nodes))))
        (is (= ["bin.tool.sh"] (mapv :module packages)))
        (testing "node ids and files stay paths, so edges and reads still resolve"
          (is (contains? (set (map :id nodes)) "bin/tool.sh/greet"))
          (is (= #{"bin/tool.sh"} (set (map :file nodes)))))))))

(deftest refs-accepts-the-path-or-the-module-name
  (with-root {"bin/tool.sh" script}
    (fn [root]
      (let [by-path   (module/refs root "bin/tool.sh/greet" {})
            by-module (module/refs root "bin.tool.sh/greet" {})]
        (is (nil? (:error by-path)))
        (is (= (:sites by-path) (:sites by-module)))
        (is (= 2 (count (:sites by-module))))))))
