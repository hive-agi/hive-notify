(ns hive-notify.dialog-test
  "DialogBackend with injected probes and a recording runner: no display needed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.notify :as notify]
            [hive-notify.ask :as ask]
            [hive-notify.backends.dialog :as dialog]))

(def ^:private question
  {:summary "allow?" :body "details" :choices [[:yes "Allow"] [:no "Deny"]] :timeout-ms 5000})

(defn- backend
  "A DialogBackend whose PATH holds `bins`, answering every run with `reply`
   and recording [args timeout-ms input] in `calls`."
  [bins reply calls & {:keys [display?] :or {display? true}}]
  (dialog/dialog-backend {:probe    (set bins)
                          :display? (constantly display?)
                          :ask-cmd  (fn [args ms input]
                                      (swap! calls conj [args ms input])
                                      reply)}))

(deftest it-asks-only
  (let [b (backend ["zenity"] {} (atom []))]
    (is (satisfies? ask/IAsk b))
    (is (= :dialog (notify/notify-id b)))
    (is (not (notify/accepts? b :workflow/failed)))
    (is (false? (:delivered? (notify/notify! b {:summary "s"}))))))

(deftest zenity-is-preferred-and-answers-by-label
  (let [calls (atom [])
        b     (backend ["zenity" "rofi" "dmenu"] {:exit 1 :out "Deny\n" :timed-out? false} calls)
        r     (ask/ask! b question)]
    (is (= :no (:answer r)))
    (is (= "zenity" (get-in r [:detail :tool])))
    (let [[args ms input] (first @calls)]
      (is (= "zenity" (first args)))
      (is (= ["--extra-button" "Deny" "--extra-button" "Allow"] (take-last 4 args))
          "the refusal comes first, so it is the button zenity focuses")
      (is (= "5" (second (drop-while #(not= "--timeout" %) args))))
      (is (= 5000 ms))
      (is (nil? input)))))

(deftest closing-the-window-is-no-answer
  (let [b (backend ["zenity"] {:exit 1 :out "" :timed-out? false} (atom []))]
    (is (nil? (:answer (ask/ask! b question))))))

(deftest rofi-reads-the-choices-on-stdin-and-answers-by-index
  (let [calls (atom [])
        b     (backend ["rofi"] {:exit 0 :out "0\n" :timed-out? false} calls)]
    (is (= :no (:answer (ask/ask! b question))) "row 0 is the refusal")
    (is (= "Deny\nAllow\n" (nth (first @calls) 2)))
    (testing "an escaped menu is no answer"
      (is (nil? (:answer (ask/ask! (backend ["rofi"] {:exit 1 :out "" :timed-out? false} (atom []))
                                   question)))))))

(deftest xmessage-buttons-cannot-be-split-by-a-label
  (let [calls (atom [])
        q     (assoc question :choices [[:yes "Yes, run"] [:no "No: stop"]])
        b     (backend ["xmessage"] {:exit 101 :out "No  stop\n" :timed-out? false} calls)]
    (is (= :no (:answer (ask/ask! b q))))
    (is (some #{"No  stop,Yes  run"} (ffirst @calls)) "the refusal first")
    (is (= "No  stop" (second (drop-while #(not= "-default" %) (ffirst @calls))))
        "-default names the cleaned label")))

(deftest a-timeout-is-no-answer
  (let [b (backend ["zenity"] {:exit -1 :out "Allow" :timed-out? true} (atom []))]
    (is (nil? (:answer (ask/ask! b question))))))

(deftest unavailable-without-a-display-or-a-program
  (is (false? (notify/backend-available? (backend [] {} (atom [])))))
  (is (false? (notify/backend-available? (backend ["zenity"] {} (atom []) :display? false))))
  (is (= :no-display (get-in (ask/ask! (backend ["zenity"] {} (atom []) :display? false) question)
                             [:detail :reason])))
  (is (= :no-dialog-program (get-in (ask/ask! (backend [] {} (atom [])) question)
                                    [:detail :reason]))))

(deftest an-invalid-question-runs-nothing
  (let [calls (atom [])]
    (is (nil? (:answer (ask/ask! (backend ["zenity"] {} calls) {:summary "" :choices []}))))
    (is (empty? @calls))))

;; -----------------------------------------------------------------------------
;; Deny is the default: Enter or a stray key press refuses; Allow is explicit.
;; zenity --switch has no default response of its own: the dialog focuses its
;; first response button, which Enter activates. rofi and dmenu preselect row
;; 0. xmessage has no default unless -default names one.
;; -----------------------------------------------------------------------------

(def ^:private consent
  "The consent ask hive-cloak and hive-knowledge send: Allow first."
  {:summary "Waiver?" :choices [[:allow "Allow"] [:deny "Deny"]] :timeout-ms 5000})

(defn- args-of [bins q]
  (let [calls (atom [])]
    (ask/ask! (backend bins {:exit 1 :out "" :timed-out? false} calls) q)
    (first @calls)))

(deftest deny-is-the-dialog-default
  (testing "zenity: Deny is the first, focused, button"
    (let [[args] (args-of ["zenity"] consent)]
      (is (= ["--extra-button" "Deny" "--extra-button" "Allow"] (take-last 4 args)))
      (is (some #{"--switch"} args) "no OK button of zenity's own to default to")))
  (testing "rofi and dmenu: Deny is row 0, the preselected row"
    (is (= "Deny\nAllow\n" (nth (args-of ["rofi"] consent) 2)))
    (is (= "Deny\nAllow\n" (nth (args-of ["dmenu"] consent) 2))))
  (testing "xmessage: Deny is the -default button Return activates"
    (let [[args] (args-of ["xmessage"] consent)]
      (is (= "Deny" (second (drop-while #(not= "-default" %) args)))))))

(deftest enter-on-the-preselected-row-denies-and-allow-needs-a-choice
  (let [run (fn [out] (:answer (ask/ask! (backend ["rofi"] {:exit 0 :out out :timed-out? false}
                                                  (atom []))
                                         consent)))]
    (is (= :deny (run "0\n")) "Enter on the preselected row")
    (is (= :allow (run "1\n")) "Allow is the row a person moves to")))

(deftest zenity-reads-the-label-whatever-the-order
  (let [run (fn [out] (:answer (ask/ask! (backend ["zenity"] {:exit 1 :out out :timed-out? false}
                                                  (atom []))
                                         consent)))]
    (is (= :allow (run "Allow\n")))
    (is (= :deny (run "Deny\n")))))

(deftest the-safe-choice
  (is (= :deny (ask/safe-choice consent)))
  (is (= :no (ask/safe-choice question)))
  (is (= :allow (ask/safe-choice (assoc consent :safe-choice :allow)))
      "a question may name its own")
  (is (= :deny (ask/safe-choice (assoc consent :safe-choice :nope)))
      "a :safe-choice that names no choice is ignored")
  (is (nil? (ask/safe-choice {:summary "s" :choices [[:a "A"] [:b "B"]]})))
  (is (= [[:a "A"] [:b "B"]] (:choices (ask/safe-first {:summary "s" :choices [[:a "A"] [:b "B"]]})))
      "no safe choice: order kept")
  (is (= [[:deny "Deny"] [:allow "Allow"] [:later "Later"]]
         (:choices (ask/safe-first (update consent :choices conj [:later "Later"])))))
  (let [[args] (args-of ["xmessage"] {:summary "s" :choices [[:a "A"] [:b "B"]] :timeout-ms 5000})]
    (is (not (some #{"-default"} args)) "no safe choice, no default")))
