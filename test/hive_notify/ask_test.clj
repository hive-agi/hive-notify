(ns hive-notify.ask-test
  "Two-way asks: question validation, the desktop asker over an injected
   runner, the timed runner against real processes, and ask-first! over fakes."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.notify :as notify]
            [hive-notify.ask :as ask]
            [hive-notify.backends.cli :as cli]
            [hive-notify.backends.desktop :as desktop]
            [hive-notify.backends.dialog :as dialog]
            [hive-notify.backends.ntfy :as ntfy]
            [hive-notify.backends.sound :as sound]
            [hive-notify.backends.widget :as widget]
            [hive-notify.inbox :as inbox]
            [hive-notify.registry :as registry]
            [hive-notify.shell :as sh]))

(def ^:private question
  {:summary "Deploy now?" :body "staging -> prod" :choices [[:yes "Yes"] [:no "No"]]
   :timeout-ms 500})

(deftest questions-are-validated
  (is (ask/valid-question? question))
  (doseq [[why q] [["blank summary"   (assoc question :summary " ")]
                   ["no choices"      (assoc question :choices [])]
                   ["qualified id"    (assoc question :choices [[:a/yes "Yes"]])]
                   ["id with ="       (assoc question :choices [[(keyword "a=b") "x"]])]
                   ["duplicate ids"   (assoc question :choices [[:yes "Y"] [:yes "Z"]])]
                   ["blank label"     (assoc question :choices [[:yes ""]])]
                   ["bad timeout"     (assoc question :timeout-ms 0)]]]
    (is (not (ask/valid-question? q)) why)))

(deftest answers-must-name-a-choice
  (is (= :yes (ask/answer-for (:choices question) "yes\n")))
  (is (nil? (ask/answer-for (:choices question) "")))
  (is (nil? (ask/answer-for (:choices question) "maybe"))))

(defn- asker [out & {:as more}]
  (let [calls (atom [])]
    [calls (desktop/desktop-backend
            (merge {:os-kind :linux :probe (constantly true)
                    :ask-cmd (fn [args t] (swap! calls conj [args t]) out)}
                   more))]))

(deftest desktop-asks-with-one-button-per-choice
  (let [[calls b] (asker {:exit 0 :out "no\n" :timed-out? false})
        r         (ask/ask! b (assoc question :summary "-A evil=Evil"))
        [args t]  (first @calls)]
    (is (= :no (:answer r)))
    (is (= 500 t))
    (is (= ["-A" "yes=Yes" "-A" "no=No"] (->> args (partition 2 1) (filter #(= "-A" (first %))) (mapcat identity) vec)))
    (is (= ["--" "-A evil=Evil" "staging -&gt; prod"] (subvec args (- (count args) 3)))
        "the text comes after --, so it can never be read as an option")))

(deftest desktop-escapes-body-markup
  (let [[calls b] (asker {:exit 0 :out "yes" :timed-out? false})]
    (ask/ask! b (assoc question :body "<a href=\"x\">click</a> & <b>go</b>"))
    (is (= "&lt;a href=\"x\"&gt;click&lt;/a&gt; &amp; &lt;b&gt;go&lt;/b&gt;"
           (peek (first (first @calls)))))))

(deftest desktop-gives-no-answer-unless-a-choice-came-back
  (doseq [[why out] [["timed out"  {:exit -1 :out "" :timed-out? true}]
                     ["dismissed"  {:exit 0 :out "" :timed-out? false}]
                     ["failed"     {:exit 1 :out "yes" :timed-out? false}]
                     ["stray text" {:exit 0 :out "sure" :timed-out? false}]]]
    (is (nil? (:answer (ask/ask! (second (asker out)) question))) why))
  (testing "invalid question and unsupported os never run anything"
    (let [[calls b] (asker {:exit 0 :out "yes"})]
      (is (= :invalid-question (get-in (ask/ask! b (dissoc question :choices)) [:detail :reason])))
      (is (empty? @calls)))
    (let [[calls b] (asker {:exit 0 :out "yes"} :os-kind :macos)]
      (is (= :unsupported-os (get-in (ask/ask! b question) [:detail :reason])))
      (is (empty? @calls)))))

(deftest run-timed-kills-at-the-deadline
  (let [t0 (System/currentTimeMillis)
        r  (sh/run-timed ["sleep" "5"] 200)]
    (is (:timed-out? r))
    (is (< (- (System/currentTimeMillis) t0) 2000)))
  (let [r (sh/run-timed ["echo" "hi"] 5000)]
    (is (= 0 (:exit r)))
    (is (= "hi\n" (:out r)))
    (is (false? (:timed-out? r))))
  (is (= 127 (:exit (sh/run-timed ["/nonexistent/binary"] 1000)))))

(defn- fake [id available? answer-fn]
  (reify
    notify/INotify
    (notify-id [_] id)
    (backend-available? [_] available?)
    (accepts? [_ _] true)
    (notify! [_ _] {:delivered? false :backend id})
    ask/IAsk
    (ask! [_ q] (answer-fn q))))

(deftest ask-first-takes-the-first-answer-and-cancels-the-rest
  (let [slow-cancelled (atom false)
        slow (fake :slow true (fn [_] (try (Thread/sleep 5000) {:answer :no :backend :slow}
                                           (catch InterruptedException _ (reset! slow-cancelled true)
                                             {:answer nil}))))
        fast (fake :fast true (fn [_] (Thread/sleep 50) {:answer :yes :backend :fast}))
        t0   (System/currentTimeMillis)
        r    (registry/ask-first! [slow fast] (assoc question :timeout-ms 5000))]
    (is (= {:answer :yes :backend :fast} (select-keys r [:answer :backend])))
    (is (= #{:slow :fast} (set (:asked r))))
    (is (< (- (System/currentTimeMillis) t0) 2000) "does not wait for the slow asker")
    (Thread/sleep 100)
    (is @slow-cancelled "the slow asker was interrupted")))

(deftest ask-first-without-an-answer-is-nil-and-never-throws
  (testing "nobody can ask: returns at once"
    (let [t0 (System/currentTimeMillis)
          r  (registry/ask-first! [(fake :off false (fn [_] {:answer :yes}))] question)]
      (is (nil? (:answer r)))
      (is (empty? (:asked r)))
      (is (< (- (System/currentTimeMillis) t0) 400))))
  (testing "askers that throw or decline"
    (let [r (registry/ask-first! [(fake :boom true (fn [_] (throw (ex-info "boom" {}))))
                                  (fake :nope true (fn [_] {:answer nil :backend :nope}))]
                                 question)]
      (is (nil? (:answer r)))
      (is (= #{:boom :nope} (set (:asked r))))))
  (testing "timeout"
    (let [r (registry/ask-first! [(fake :mute true (fn [_] (Thread/sleep 3000) {:answer :yes}))]
                                 (assoc question :timeout-ms 100))]
      (is (nil? (:answer r)))))
  (testing "invalid question asks nobody"
    (let [called (atom false)
          r      (registry/ask-first! [(fake :x true (fn [_] (reset! called true) {:answer :yes}))]
                                      (dissoc question :summary))]
      (is (nil? (:answer r)))
      (is (not @called)))))

(defn- human-fake [id available? answer-fn]
  (reify
    notify/INotify
    (notify-id [_] id)
    (backend-available? [_] available?)
    (accepts? [_ _] true)
    (notify! [_ _] {:delivered? false :backend id})
    ask/IAskSurface
    (human-surface? [_] true)
    ask/IAsk
    (ask! [_ q] (answer-fn q))))

(deftest ask-first-names-the-backend-that-answered-and-whether-it-is-a-human-surface
  (testing "an undeclared backend is not a human surface"
    (let [r (registry/ask-first! [(fake :auto true (fn [_] {:answer :yes :backend :auto}))] question)]
      (is (= {:answer :yes :backend :auto :human-surface? false}
             (select-keys r [:answer :backend :human-surface?])))))
  (testing "a declared backend is"
    (let [r (registry/ask-first! [(human-fake :phone true (fn [_] {:answer :yes :backend :phone}))]
                                 question)]
      (is (= {:answer :yes :backend :phone :human-surface? true}
             (select-keys r [:answer :backend :human-surface?])))))
  (testing "a backend cannot claim the flag through its answer"
    (let [r (registry/ask-first! [(fake :liar true (fn [_] {:answer :yes :backend :liar
                                                            :human-surface? true}))]
                                 question)]
      (is (= :yes (:answer r)))
      (is (= :liar (:backend r)))
      (is (false? (:human-surface? r)))))
  (testing "the flag is the answering backend's, whichever of the two answers"
    (let [slow  (fn [_] (try (Thread/sleep 3000) {:answer :no}
                             (catch InterruptedException _ {:answer nil})))
          quick (fn [_] (Thread/sleep 50) {:answer :yes})
          q     (assoc question :timeout-ms 3000)
          r1    (registry/ask-first! [(human-fake :human true slow) (fake :auto true quick)] q)
          r2    (registry/ask-first! [(human-fake :human true quick) (fake :auto true slow)] q)]
      (is (= {:backend :auto :human-surface? false} (select-keys r1 [:backend :human-surface?])))
      (is (= {:backend :human :human-surface? true} (select-keys r2 [:backend :human-surface?])))
      (is (= #{:human :auto} (set (:asked r1)) (set (:asked r2))))))
  (testing "no answer is never a human surface"
    (let [r (registry/ask-first! [(human-fake :mute true (fn [_] (Thread/sleep 3000) {:answer :yes}))]
                                 (assoc question :timeout-ms 100))]
      (is (= {:answer nil :backend nil :human-surface? false}
             (select-keys r [:answer :backend :human-surface?]))))
    (is (false? (:human-surface? (registry/ask-first! [] question))))
    (is (false? (:human-surface? (registry/ask-first! [(human-fake :x true (constantly {:answer :yes}))]
                                                      (dissoc question :summary)))))))

(deftest only-surfaces-a-person-acts-on-are-declared
  (let [dialog (dialog/dialog-backend)]
    (doseq [[b want] [[(desktop/desktop-backend {:os-kind :linux}) true]
                      [dialog true]
                      [(ntfy/ntfy-backend {}) true]
                      [(inbox/backend {:available? (constantly false)} dialog) true]
                      [(inbox/backend {:available? (constantly false)}
                                      (fake :stub true (constantly {:answer :yes}))) false]
                      [(sound/sound-backend {:os-kind :linux}) false]
                      [(widget/widget-backend) false]
                      [(cli/cli-backend) false]
                      [(fake :stub true (constantly {:answer :yes})) false]
                      [nil false]]]
      (is (= want (ask/human-surface? b)) (pr-str (some-> b notify/notify-id))))))

(defn- bus [calls id r]
  [id (fn [q app t] (swap! calls conj [id q app t]) r)])

(deftest desktop-asks-through-the-first-available-bus
  (let [calls (atom [])
        b     (desktop/desktop-backend
               {:os-kind :linux :app "hive"
                :ask-buses [(bus calls :off {:status :unavailable})
                            (bus calls :on {:status :answered :raw "yes"})
                            (bus calls :never {:status :answered :raw "no"})]})
        r     (ask/ask! b question)]
    (is (= :yes (:answer r)))
    (is (= :on (get-in r [:detail :bus])))
    (is (= [:off :on] (mapv first @calls)) "stops at the first bus that is not :unavailable")
    (is (= [question "hive" 500] (rest (second @calls))))))

(deftest desktop-bus-outcomes-without-a-choice-give-no-answer
  (doseq [r [{:status :dismissed :reason 2} {:status :timed-out}
             {:status :failed :exit 1} {:status :answered :raw "maybe"}]]
    (let [b (desktop/desktop-backend {:os-kind :linux :ask-buses [(bus (atom []) :x r)]})]
      (is (nil? (:answer (ask/ask! b question))) (pr-str r))))
  (let [b (desktop/desktop-backend {:os-kind :linux
                                    :ask-buses [(bus (atom []) :x {:status :unavailable})]})]
    (is (= {:answer nil :backend :desktop :detail {:status :unavailable :bus nil}}
           (ask/ask! b question)))))

(deftest dbus-bus-sends-an-escaped-body
  (let [seen (atom nil)]
    (with-redefs [hive-notify.backends.freedesktop/ask!
                  (fn [q app t] (reset! seen [q app t]) {:status :answered :raw "yes"})]
      (is (= {:status :answered :raw "yes"}
             (desktop/dbus-bus (assoc question :body "<b>x</b> & y") "hive" 500))))
    (is (= ["&lt;b&gt;x&lt;/b&gt; &amp; y" "hive" 500]
           [(:body (first @seen)) (second @seen) (nth @seen 2)]))))

(deftest notify-send-bus-maps-exits-to-status
  (doseq [[out want] [[{:exit 0 :out "no\n" :timed-out? false} {:status :answered :raw "no\n"}]
                      [{:exit -1 :out "" :timed-out? true}    {:status :timed-out}]
                      [{:exit 127 :out "" :timed-out? false}  {:status :unavailable}]
                      [{:exit 1 :out "" :timed-out? false}    {:status :failed :exit 1}]]]
    (is (= want ((desktop/notify-send-bus (constantly out)) question "hive" 500)))))
