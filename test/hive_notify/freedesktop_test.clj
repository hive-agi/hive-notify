(ns hive-notify.freedesktop-test
  "The D-Bus ask over a FAKE bus connection. Nothing here touches a real
   session bus: signals are delivered by calling the handlers the code under
   test registered on the fake, with the sender the test chooses."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-notify.ask :as ask]
            [hive-notify.backends.desktop :as desktop]
            [hive-notify.backends.freedesktop :as fd])
  (:import [org.freedesktop.dbus.types UInt32]))

(def ^:private question
  {:summary "Waiver for rule x?" :choices [[:allow "Allow"] [:deny "Deny"]] :timeout-ms 400})

(def ^:private daemon ":1.7")
(def ^:private nid 42)

(defn- fake-bus
  "A fake INotificationBus. `owner` answers owner-of (a fn of the name, which
   may throw). `script` runs on another thread once Notify has returned, with
   `emit!` ((fn [member sender params])) that delivers a signal to every
   handler registered for `member`. Records every call in `calls`."
  [{:keys [owner script]}]
  (let [calls    (atom [])
        handlers (atom {})
        emit!    (fn [member sender params]
                   (doseq [f (vals (get @handlers member))]
                     (f {:sender sender :params params})))]
    [calls
     (reify fd/INotificationBus
       (owner-of [_ bus-name]
         (swap! calls conj [:owner-of bus-name])
         (owner bus-name))
       (call! [_ member _ args]
         (swap! calls conj [member args])
         (case member
           "Notify" (do (when script
                          (future (Thread/sleep 30) (script emit!)))
                        [(UInt32. nid)])
           []))
       (subscribe! [_ member f]
         (let [k (Object.)]
           (swap! handlers assoc-in [member k] f)
           (reify java.lang.AutoCloseable
             (close [_] (swap! handlers update member dissoc k))))))]))

(defn- members [calls] (mapv first @calls))

(deftest the-daemons-signal-is-accepted
  (let [[calls bus] (fake-bus {:owner  {fd/service daemon}
                               :script #(% "ActionInvoked" daemon [(UInt32. nid) "allow"])})]
    (is (= {:status :answered :raw "allow"} (fd/ask-on! bus question "hive" 2000)))
    (is (= [:owner-of "Notify"] (members calls))
        "the owner is resolved before anything is shown")
    (is (= [:owner-of fd/service] (first @calls)))))

(deftest a-signal-from-another-sender-is-ignored-and-the-ask-times-out
  (doseq [forger [":1.99" fd/service "" nil]]
    (testing (pr-str forger)
      (let [[calls bus] (fake-bus {:owner  {fd/service daemon}
                                   :script #(% "ActionInvoked" forger [(UInt32. nid) "allow"])})
            t0          (System/currentTimeMillis)]
        (is (= {:status :timed-out} (fd/ask-on! bus question "hive" 400)))
        (is (>= (- (System/currentTimeMillis) t0) 350) "it waited out the deadline")
        (is (= "CloseNotification" (last (members calls))) "and closed the notification")))))

(deftest a-forged-close-is-ignored-too
  (let [[_ bus] (fake-bus {:owner  {fd/service daemon}
                           :script #(% "NotificationClosed" ":1.99" [(UInt32. nid) (UInt32. 2)])})]
    (is (= {:status :timed-out} (fd/ask-on! bus question "hive" 300)))))

(deftest a-forged-allow-before-the-daemons-deny-does-not-win
  (let [[_ bus] (fake-bus {:owner  {fd/service daemon}
                           :script (fn [emit!]
                                     (emit! "ActionInvoked" ":1.99" [(UInt32. nid) "allow"])
                                     (Thread/sleep 20)
                                     (emit! "ActionInvoked" daemon [(UInt32. nid) "deny"]))})]
    (is (= {:status :answered :raw "deny"} (fd/ask-on! bus question "hive" 2000)))))

(deftest the-daemons-signal-about-another-notification-is-ignored
  (let [[_ bus] (fake-bus {:owner  {fd/service daemon}
                           :script #(% "ActionInvoked" daemon [(UInt32. (inc nid)) "allow"])})]
    (is (= {:status :timed-out} (fd/ask-on! bus question "hive" 300)))))

(deftest the-daemons-close-is-a-dismissal
  (let [[_ bus] (fake-bus {:owner  {fd/service daemon}
                           :script #(% "NotificationClosed" daemon [(UInt32. nid) (UInt32. 2)])})]
    (is (= {:status :dismissed :reason 2} (fd/ask-on! bus question "hive" 2000)))))

(deftest an-unresolvable-owner-refuses-and-shows-nothing
  (doseq [[why owner] [["no owner"           (constantly nil)]
                       ["lookup throws"      (fn [_] (throw (ex-info "NameHasNoOwner" {})))]
                       ["not a unique name"  (constantly fd/service)]
                       ["blank"              (constantly "")]]]
    (testing why
      (let [[calls bus] (fake-bus {:owner  owner
                                   :script #(% "ActionInvoked" daemon [(UInt32. nid) "allow"])})]
        (is (= {:status :refused :reason :daemon-unresolved}
               (fd/ask-on! bus question "hive" 300)))
        (is (= [:owner-of] (members calls)) "no Notify, no subscription answers")))))

(deftest unique-names
  (is (fd/unique-name? ":1.7"))
  (is (fd/unique-name? ":1.1042"))
  (doseq [s [nil "" ":" ":1" "org.freedesktop.Notifications" "1.7" 7]]
    (is (not (fd/unique-name? s)) (pr-str s))))

(deftest the-desktop-backend-gives-no-answer-on-a-refusal-and-does-not-fall-back
  (let [[_ bus]  (fake-bus {:owner (constantly nil)})
        fallback (atom 0)
        b        (desktop/desktop-backend
                  {:os-kind   :linux
                   :ask-buses [[:dbus (fn [q app t] (fd/ask-on! bus q app t))]
                               [:notify-send (fn [_ _ _] (swap! fallback inc)
                                               {:status :answered :raw "allow"})]]})
        r        (ask/ask! b question)]
    (is (nil? (:answer r)))
    (is (= {:status :refused :reason :daemon-unresolved :bus :dbus} (:detail r)))
    (is (zero? @fallback) "a refusal is not an unavailable bus")))

(deftest the-desktop-backend-answers-from-the-daemon-only
  (let [[_ bus] (fake-bus {:owner  {fd/service daemon}
                           :script (fn [emit!]
                                     (emit! "ActionInvoked" ":1.99" [(UInt32. nid) "allow"])
                                     (emit! "ActionInvoked" daemon [(UInt32. nid) "deny"]))})
        b       (desktop/desktop-backend
                 {:os-kind :linux :ask-buses [[:dbus (fn [q app t] (fd/ask-on! bus q app t))]]})]
    (is (= :deny (:answer (ask/ask! b (assoc question :timeout-ms 2000)))))))
