(ns hive-shape-bash.bash-init-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [hive-shape-bash.bash-init :as init]
            [hive-shape-bash.descriptor :as d]))

(deftest the-manifest-names-this-constructor
  (let [m (edn/read-string (slurp (io/resource "META-INF/hive-addons/hive-shape-bash.edn")))]
    (is (= "hive.shape.bash" (:addon/id m)))
    (is (= init/addon-ctor
           @(requiring-resolve (symbol (:addon/init-ns m) (:addon/init-fn m)))))))

(deftest lifecycle-registers-and-retracts-the-tier
  (tiers/unregister! :bash)
  (let [a (init/addon-ctor {})]
    (is (= "hive.shape.bash" (proto/addon-id a)))
    (is (= :down (:status (proto/health a))))
    (is (:success? (proto/initialize! a {})))
    (testing "a .sh path routes to this tier"
      (is (= d/descriptor (tiers/tier-for-path "x/build.sh"))))
    (is (:already-initialized? (proto/initialize! a {})))
    (is (= :ok (:status (proto/health a))))
    (proto/shutdown! a)
    (is (nil? (tiers/tier :bash)))))
