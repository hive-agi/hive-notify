(ns hive-notify.backends.freedesktop
  "freedesktop Notifications over the session D-Bus, in-process (dbus-java).
   `ask!` sends Notify with one action per choice and waits on the SAME
   connection for ActionInvoked / NotificationClosed on that id.

   Only the notification daemon may answer. Before Notify, the owner of
   org.freedesktop.Notifications is resolved to its unique bus name (\":1.42\");
   a signal counts only when its sender is that name. Any other process on the
   session bus can emit an ActionInvoked signal (dbus-send, gdbus emit), and
   the bus daemon stamps each signal with its real sender, so the sender is
   what tells the daemon's answer from a forged one. When the owner cannot be
   resolved, nothing is shown and the ask is refused.

   The bus is a port (`INotificationBus`), so `ask-on!` runs over a fake
   connection in tests: no test sends anything on a real bus."
  (:require [hive-dsl.result :refer [rescue]])
  (:import [org.freedesktop.dbus.connections.impl DBusConnection DBusConnectionBuilder]
           [org.freedesktop.dbus.interfaces DBusSigHandler]
           [org.freedesktop.dbus.matchrules DBusMatchRuleBuilder]
           [org.freedesktop.dbus.messages DBusSignal Message MethodCall]
           [org.freedesktop.dbus.types UInt32 Variant]
           [java.util HashMap]
           [java.util.concurrent CompletableFuture TimeUnit TimeoutException]))

;; SPDX-License-Identifier: MIT
;; Copyright (c) 2026 hive-agi contributors

(def service "org.freedesktop.Notifications")
(def ^:private object-path "/org/freedesktop/Notifications")
(def ^:private call-timeout-ms 5000)

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol INotificationBus
  (owner-of [bus bus-name]
    "The unique bus name that owns the well-known `bus-name` now, or nil. May
     throw when the name has no owner.")
  (call! [bus member sig args]
    "Call `member` on the notification service with `args` (a vector); returns
     the reply parameters as a vector. Throws on an error reply or no reply.")
  (subscribe! [bus member f]
    "Register `f` for `member` signals of the notification interface. `f`
     receives {:sender <unique name of the connection that sent the signal>
     :params [...]}. Returns an AutoCloseable that unregisters it."))

(defn unique-name?
  "True for a unique bus name (\":1.42\"), which the bus daemon assigns to one
   connection and never reuses; false for a well-known name or anything else."
  [s]
  (boolean (and (string? s) (re-matches #":[A-Za-z0-9_-]+(\.[A-Za-z0-9_-]+)+" s))))

(defn from-daemon?
  "True when a signal's `sender` is the notification daemon's unique name
   `daemon`, resolved at ask time."
  [daemon sender]
  (and (unique-name? daemon) (= daemon sender)))

;; =============================================================================
;; The connection adapter
;; =============================================================================

(deftype ConnectionBus [^DBusConnection conn]
  INotificationBus
  (owner-of [_ bus-name]
    (.getDBusOwnerName conn ^String bus-name))

  (call! [_ member sig args]
    (let [^MethodCall mc (.createMethodCall (.getMessageFactory conn)
                                            service object-path service member
                                            (byte 0) sig (object-array args))]
      (.sendMessage conn mc)
      (let [^Message reply (.getReply mc (long call-timeout-ms))]
        (cond
          (nil? reply)
          (throw (ex-info "no reply" {:member member}))

          (instance? org.freedesktop.dbus.messages.Error reply)
          (throw (ex-info "error reply" {:member member :name (.getName reply)}))

          :else (vec (.getParameters reply))))))

  (subscribe! [_ member f]
    (.addGenericSigHandler conn
                           (-> (DBusMatchRuleBuilder/create)
                               (.withInterface service)
                               (.withMember member)
                               (.build))
                           (reify DBusSigHandler
                             (handle [_ s]
                               (f {:sender (.getSource ^DBusSignal s)
                                   :params (vec (.getParameters ^DBusSignal s))}))))))

;; =============================================================================
;; Ask
;; =============================================================================

(defn- notify-params [{:keys [summary body choices]} app timeout-ms]
  (let [hints (doto (HashMap.) (.put "urgency" (Variant. (byte 2))))]
    [(str app) (UInt32. 0) "dialog-question" (str summary) (str body)
     (into-array String (mapcat (fn [[id label]] [(name id) (str label)]) choices))
     hints (int timeout-ms)]))

(defn available?
  "True when a session bus is reachable and the notification service answers
   GetCapabilities with 'actions'. Never throws."
  []
  (rescue false
    (with-open [conn (.build (DBusConnectionBuilder/forSessionBus))]
      (let [[caps] (call! (->ConnectionBus conn) "GetCapabilities" "" [])]
        (boolean (some #{"actions"} caps))))))

(defn ask-on!
  "Ask over `bus` (an `INotificationBus`). Resolves the daemon's unique name
   first and refuses, showing nothing, when it cannot:
   {:status :refused :reason :daemon-unresolved}. Then shows `question` and
   blocks until the DAEMON reports a click or a close of this notification, or
   `timeout-ms` passes; a signal from any other sender, or about another
   notification, is ignored. On the deadline or an interrupt (another surface
   answered) the notification is closed. Returns {:status :answered :raw id}
   | {:status :dismissed :reason n} | {:status :timed-out}
   | {:status :cancelled} | {:status :refused :reason kw}."
  [bus question app timeout-ms]
  (let [daemon (rescue nil (owner-of bus service))]
    (if-not (unique-name? daemon)
      {:status :refused :reason :daemon-unresolved}
      (let [result (CompletableFuture.)
            nid    (promise)
            ours?  (fn [{:keys [sender params]}]
                     (and (from-daemon? daemon sender)
                          (rescue false
                            (= (.longValue ^Number (first params))
                               (deref nid call-timeout-ms -1)))))]
        (with-open [_ (subscribe! bus "ActionInvoked"
                                  (fn [{[_ action] :params :as sig}]
                                    (when (ours? sig)
                                      (.complete result {:status :answered :raw (str action)}))))
                    _ (subscribe! bus "NotificationClosed"
                                  (fn [{[_ reason] :params :as sig}]
                                    (when (ours? sig)
                                      (.complete result {:status :dismissed
                                                         :reason (rescue nil (.longValue ^Number reason))}))))]
          (let [[id]   (call! bus "Notify" "susssasa{sv}i"
                              (notify-params question app timeout-ms))
                close! #(rescue nil (call! bus "CloseNotification" "u" [id]))]
            (deliver nid (.longValue ^Number id))
            (try
              (.get result (long timeout-ms) TimeUnit/MILLISECONDS)
              (catch TimeoutException _
                (close!)
                {:status :timed-out})
              (catch InterruptedException _
                (close!)
                (.interrupt (Thread/currentThread))
                {:status :cancelled}))))))))

(defn ask!
  "`ask-on!` over a fresh session bus connection. {:status :unavailable} when
   no session bus can be reached or the call fails. Never throws."
  [question app timeout-ms]
  (rescue {:status :unavailable}
    (with-open [conn (.build (DBusConnectionBuilder/forSessionBus))]
      (ask-on! (->ConnectionBus conn) question app timeout-ms))))
