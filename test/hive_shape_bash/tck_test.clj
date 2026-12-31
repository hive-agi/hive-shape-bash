(ns hive-shape-bash.tck-test
  "hive-shape's tier conformance kit, run against the bash tier."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.tck :as tck]
            [hive-shape-bash.descriptor :as d]
            [hive-shape-bash.module :as module]))

(def ^:private source
  (str "#!/bin/bash\n"
       "source ./lib.sh\n"
       "\n"
       "greet() {\n"
       "  echo \"hi $1\"\n"
       "}\n"
       "\n"
       "greet world\n"))

(def ^:private root "test-resources/tck-module")

(def ^:private fixture
  {:source        source
   :decl-line     4
   :new-text      "greet() {\n  printf 'hello %s\\n' \"$1\"\n}\n"
   :absent-import "never/sourced.sh"
   :root          root
   :ref-id        "lib/util.sh/greet"})

(def ^:private expected-skips
  "Laws that cannot run, by the tier's own declared limits."
  #{:check/conforms-to-check-answer
    :evidence/contract-is-a-malli-function-schema
    :evidence/lowering-names-distinct-parameters
    :evidence/contract-arity-matches-the-lowering
    :evidence/the-provable-declaration-is-provable
    :evidence/the-unprovable-declaration-is-refused-with-a-reason
    :evidence/lift-answers-readable-kernel-forms})

(deftest the-descriptor-is-a-langtier
  (is (d/valid-descriptor? d/descriptor)))

(deftest the-tier-conforms
  (let [r (tck/conform d/descriptor fixture)]
    (is (:ok r) (str/join "\n" (tck/explain r)))
    (testing "only the declared limits are skipped"
      (is (= expected-skips (set (map :law (:skips r))))))
    (testing "every rung ran something and failed nothing"
      (doseq [[rung {:keys [ran failed]}] (:rungs r)]
        (is (pos? ran) (str rung " ran nothing"))
        (is (zero? failed) (str rung " failed " failed))))))

(deftest the-module-index-sees-what-the-scripts-say
  (let [{:keys [nodes edges]} (module/index-module root {})
        ids (set (map :id nodes))]
    (testing "extensionless shebang scripts are indexed, other files are not"
      (is (contains? ids "deploy"))
      (is (not (contains? ids "README"))))
    (is (contains? (set edges) {:from "run.sh" :to "lib/util.sh" :rel :imports :line 2}))
    (is (some #(= [:calls "run.sh/main" "lib/util.sh/greet"] [(:rel %) (:from %) (:to %)]) edges))
    (is (some #(= [:usage "run.sh/main" "program:curl"] [(:rel %) (:from %) (:to %)]) edges))))
