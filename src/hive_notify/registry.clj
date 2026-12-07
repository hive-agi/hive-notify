(ns hive-notify.registry
  "Backend registry + notify-fanout!. Holds the active INotify backends and
   delivers a notification to every backend that is both available AND accepts
   its :event-type. Fail-soft: a backend that is unavailable, filters the event,
   or throws is isolated — fanout never throws and always makes progress."
  (:require [hive-spi.notify :as notify]
            [hive-notify.os :as os]
            [hive-notify.backends.desktop :as desktop]
            [hive-notify.backends.sound :as sound]
            [hive-notify.backends.cli :as cli]
            [hive-notify.backends.widget :as widget]
            [hive-dsl.result :refer [rescue]]
            [hive-notify.ask :as ask]
            [hive-notify.backends.ntfy :as ntfy]
            [hive-notify.backends.dialog :as dialog]
            [hive-notify.inbox :as inbox]))

;; SPDX-License-Identifier: MIT
;; Copyright (c) 2026 hive-agi contributors

(defn default-backends
  "The core backend set for `os-kind` (default detect-os): desktop, sound,
   widget, dialog (asks through a clickable window), ntfy when configured (see
   hive-notify.backends.ntfy/config-file), and the always-available cli
   fallback last."
  ([] (default-backends (os/detect-os)))
  ([os-kind]
   (let [phone (ntfy/configured-backend)]
     (cond-> [(desktop/desktop-backend {:os-kind os-kind})
              (sound/sound-backend {:os-kind os-kind})
              (widget/widget-backend)
              (inbox/backend (dialog/dialog-backend))]
       phone (conj phone)
       true  (conj (cli/cli-backend))))))

(defonce ^:private backends (atom nil))

(defn set-backends!
  "Pin the active backends to `bs`. nil unpins, so each call gets a fresh
   (default-backends)."
  [bs]
  (reset! backends (some-> bs vec))
  :ok)
(defn current-backends
  "The pinned backends, else (default-backends) built now from the code
   currently loaded."
  []
  (or @backends (default-backends)))

(defn- available-and-accepts? [b event-type]
  (and (rescue false (notify/backend-available? b))
       (rescue false (notify/accepts? b event-type))))

(defn- deliver-through [b notification]
  (rescue {:delivered? false
           :backend (rescue :unknown (notify/notify-id b))
           :detail {:reason :notify-threw}}
          (notify/notify! b notification)))

(defn notify-fanout!
  "Deliver `notification` through each backend in `bs` that is available and
   accepts its :event-type. Never throws. Returns
     {:event-type <kw> :attempted [<backend-kw>] :delivered [<backend-kw>]
      :results [<per-backend result map>]}."
  ([notification] (notify-fanout! (current-backends) notification))
  ([bs notification]
   (let [et      (:event-type notification)
         results (into [] (comp (filter #(available-and-accepts? % et))
                                (map #(deliver-through % notification)))
                       bs)]
     {:event-type et
      :attempted  (mapv :backend results)
      :delivered  (mapv :backend (filter :delivered? results))
      :results    results})))

(defn- asker?
  "True when `b` can ask `question` now: it implements IAsk, takes the
   question's kind (a :text question skips button-only backends instead of
   holding a buttonless notification open) and is available."
  [question b]
  (and (satisfies? ask/IAsk b)
       (rescue false (ask/can-ask? b question))
       (rescue false (notify/backend-available? b))))

(defn ask-first!
  "Ask `question` (see hive-notify.ask) through every backend in `bs` that is
   available and can ask, all at once, and return the first answer:
     {:answer <choice id or nil> :backend <backend-kw or nil> :asked [<backend-kw>]
      :human-surface? <bool>}.
   :human-surface? is `ask/human-surface?` of the backend object that answered,
   never a key of its answer; false when nothing answered.
   The remaining askers are cancelled once one answers. An invalid question, no
   capable backend, no answer before the question's timeout, or backends that
   all fail give :answer nil. Never throws."
  ([question] (ask-first! (current-backends) question))
  ([bs question]
   (if-not (ask/valid-question? question)
     {:answer nil :backend nil :asked [] :human-surface? false
      :detail {:reason :invalid-question}}
     (let [askers (filterv (partial asker? question) bs)
           first! (promise)
           futs   (mapv (fn [b]
                          (future
                            (let [r (rescue {:answer nil} (ask/ask! b question))]
                              (when (:answer r) (deliver first! [b r]))
                              r)))
                        askers)
           joined (future (doseq [f futs] (rescue nil @f)) (deliver first! nil))
           asked  (mapv #(rescue :unknown (notify/notify-id %)) askers)]
       (try
         (let [[b r] (deref first! (+ (ask/timeout-ms question) 1000) nil)]
           {:answer         (:answer r)
            :backend        (when b (rescue (:backend r) (notify/notify-id b)))
            :asked          asked
            :human-surface? (boolean (and b (rescue false (ask/human-surface? b))))})
         (catch InterruptedException interrupted
           (.interrupt (Thread/currentThread))
           {:answer nil :backend nil :asked asked :human-surface? false
            :detail {:reason :interrupted}})
         (finally
           (future-cancel joined)
           (doseq [f futs] (future-cancel f))))))))
