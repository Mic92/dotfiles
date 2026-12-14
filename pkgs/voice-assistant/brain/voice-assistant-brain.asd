;;; The voice assistant's brain: grammar, skills and dialogue.

(defsystem "voice-assistant-brain"
    :depends-on ("coalton" "alexandria" "trivia" "com.inuoe.jzon" "sb-bsd-sockets" "sb-introspect"
                           "cl-ppcre")
    :serial t
    :pathname "src/"
    :components #.`(,@(mapcar (lambda (f) (list :file f))
                              '("package" "defn" "strings" "json" "effects" "needs" "replies" "types" "adt"
                                "words" "duration" "clock" "date" "holiday" "grammar" "commands"
                                "context" "slots" "parse" "debug" "answers" "dialogue" "fuzzy"
                                "classify" "protocol" "http" "history" "conversation" "dev" "view" "main"))
                      (:module "skills" :pathname "../skills/" :serial t
                               ;; In Rust's MODULES order, which breaks ties between commands.
                               :components ,(mapcar (lambda (f) (list :file f))
                                                    '("timer" "system" "tv" "volume" "media"
                                                      "desktop" "apps" "info" "weather" "mail" "calc"
                                                      "zones" "spell" "fun" "chat" "self"
                                                      "banter" "people"
                                                      "ops" "notes" "reminders" "meetings"
                                                      "travel" "news" "kagi" "contacts" "core")))))

(defsystem "voice-assistant-brain/tests"
    :depends-on ("voice-assistant-brain" "parachute")
    :pathname "tests/"
    :serial t
    :components #.(mapcar (lambda (f) (list :file f))
                          '("tests" "parsing" "grammar" "dispatch" "fun" "timer" "dialogue"
                            "system" "media" "desktop" "info" "kagi" "news" "spell" "calc" "chat"
                            "ops" "notes" "reminders" "meetings" "classify" "protocol"
                            "conversation" "http" "countdown" "contacts" "mail" "weather" "games" "travel" "tv"
                            "types" "needs" "source"))
    :perform (test-op (o c) (symbol-call :parachute :test :va-tests)))
