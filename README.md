# hive-notify

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-notify.svg)](https://clojars.org/io.github.hive-agi/hive-notify)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-notify)](https://cljdoc.org/d/io.github.hive-agi/hive-notify/CURRENT)
[![release](https://github.com/hive-agi/hive-notify/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/hive-notify/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

Notifications for Clojure programs: one message goes to every backend that can
deliver it, and a question can wait for the answer of a person.

```clojure
io.github.hive-agi/hive-notify {:mvn/version "0.1.100"}
```

## Notify

```clojure
(require '[hive-notify.registry :as notify])

(notify/notify-fanout! {:event-type :workflow/completed
                        :summary    "Tests are green"
                        :body       "348 tests, 0 failures"
                        :level      :info})
```

`default-backends` builds the backends for the operating system: the desktop
(D-Bus or notify-send on Linux, AppleScript on macOS), sound, an editor widget,
a dialog, a phone through ntfy when it is configured, and the command line. Each
backend takes only the event types it accepts: the desktop shows
`:workflow/completed` and `:workflow/failed` unless you build it with your own
`:accept?`. `set-backends!` pins another set; `(set-backends! nil)` goes back to
the default.

## Ask

```clojure
(notify/ask-first! {:summary    "Deploy the new version?"
                    :choices    [[:yes "Yes"] [:no "No"]]
                    :timeout-ms 60000})
;; {:answer :no, :backend ..., :asked [...], :human-surface? true}
```

`ask-first!` asks through every available backend that can ask, and takes the
first answer. No answer in time is `:answer nil`, never a yes. `{:input :text}`
in place of `:choices` asks for typed text. `hive-notify.ask` holds the ports
(`IAsk`, `IAskKinds`, `IAskSurface`) for a backend of your own.

## License

MIT. See [LICENSE](LICENSE).
