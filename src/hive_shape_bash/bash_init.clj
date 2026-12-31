;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
;; This file is part of hive-shape-bash.
;; See LICENSE.
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-bash.bash-init
  "The `hive.shape.bash` IAddon: the shell tier, plugged into hive-shape's
   language-tier registry. An adapter and nothing else; it registers nothing
   at load. Discovered from META-INF/hive-addons/hive-shape-bash.edn."
  (:require [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [hive-shape-bash.descriptor :as d]))

(def ^:private language (:language d/descriptor))

(defn- ours? [] (= d/descriptor (tiers/tier language)))

(defn- make-addon
  [_constructor-config]
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon
      (addon-id [_] "hive.shape.bash")
      (addon-type [_] :native)
      (capabilities [_] #{:shape/lang-tier :health-reporting})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (try
            (tiers/register! d/descriptor)
            (reset! state {:initialized? true})
            {:success? true
             :errors []
             :metadata {:language language
                        :file-extensions (:extensions d/descriptor)
                        :entry-points (count (d/entry-symbols d/descriptor))}}
            (catch clojure.lang.ExceptionInfo e
              {:success? false
               :errors [(str "hive-shape-bash could not register the bash tier: "
                             (ex-message e))]
               :metadata (ex-data e)}))))

      (shutdown! [_]
        (when (and (:initialized? @state) (ours?))
          (tiers/unregister! language))
        (reset! state {:initialized? false})
        nil)

      (tools [_] [])
      (excluded-tools [_] #{})
      (schema-extensions [_] {})

      (health [_]
        (cond
          (not (:initialized? @state)) {:status :down :details {:reason "not initialized"}}
          (ours?)                      {:status :ok :details {:language language}}
          :else {:status :degraded
                 :details {:reason "another tier holds this language" :language language}}))

      (hooks [_] {}))))

(defn addon-ctor
  "Pure manifest constructor: config -> IAddon. The host owns lifecycle."
  [config]
  (make-addon config))
