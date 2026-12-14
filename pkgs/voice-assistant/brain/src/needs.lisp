;;; What a command needs of the machine it runs on, and what this one has.

(in-package #:va)

(defstruct (capability (:constructor capability (name what programs probe &key local)))
  "Something only some machines have: WHAT we call it when it is missing,
the PROGRAMS that reach it and the PROBE telling whether it is here. A LOCAL
one is only for whoever sits at this machine."
  (name nil :type symbol)
  (what "" :type string)
  (programs nil :type list)
  (probe nil :type function)
  (local nil :type boolean))

(defn on-path-p ((program string) (path string)) boolean
  "Whether PROGRAM is in one of the directories of PATH."
  (and (some (lambda (dir)
               (and (plusp (length dir))
                    (probe-file (merge-pathnames program (uiop:ensure-directory-pathname dir)))))
             (uiop:split-string path :separator ":"))
       t))

(defn runtime-file-p ((name string)) boolean
  "Whether NAME exists in the user's runtime directory."
  (let ((dir (uiop:getenv-absolute-directory "XDG_RUNTIME_DIR")))
    (and dir (probe-file (merge-pathnames name dir)) t)))

(defparameter *capability-table*
  (flet ((program (name) (lambda (path) (on-path-p name path))))
    (list
     (capability 'desktop "the desktop" '("niri" "noctalia" "wl-paste" "xdg-open")
                 (lambda (path) (declare (ignore path)) (and (uiop:getenvp "WAYLAND_DISPLAY") t))
                 :local t)
     (capability 'machine "this machine"
                 '("systemctl" "bluetoothctl" "kdeconnect-cli" "df" "ps" "nproc" "ip" "ping" "sh")
                 (lambda (path) (declare (ignore path)) t)
                 :local t)
     (capability 'session "your computer" '("systemd-run" "systemctl")
                 (lambda (path) (declare (ignore path)) (runtime-file-p "systemd/private")))
     (capability 'speaker "a speaker" '("wpctl" "playerctl" "mpv")
                 (lambda (path) (declare (ignore path)) (runtime-file-p "pipewire-0")))
     (capability 'lists "your lists" '("todo") (program "todo"))
     (capability 'contacts "your contacts" '("khard") (program "khard"))
     (capability 'calendar "your calendar" '("khal" "calendar-cli") (program "khal"))
     (capability 'mail "your mail" '("notmuch") (program "notmuch"))
     (capability 'search "the web search" '("kagi-search") (program "kagi-search"))
     (capability 'maps "the map" '("gmaps-cli") (program "gmaps-cli"))
     (capability 'tv "the TV" '("adb")
                 (lambda (path) (and (on-path-p "adb" path) (probe-file (config-path "tv")) t)))
     (capability 'inbox "your notes" '(:append)
                 (lambda (path)
                   (declare (ignore path))
                   (and (probe-file (merge-pathnames "notes/" (user-homedir-pathname))) t)))))
  "What a command can need. Anything else it runs must be in `*everywhere*'.")

(defparameter *everywhere* '("curl" "date" "numbat" "timedatectl" "timeout" "systemd-notify")
  "Programs that ask nothing of the machine: the brain brings them along.")

(defvar *capabilities* t
  "What this machine has: t for everything, as tests and dev brains assume,
:probe to ask the probes, as the live brain does, or a list of names.")

(defvar *origin* nil
  "Who we are talking to, such as \"web/tablet\". Nil is this machine's own
microphone.")

(define-condition unknown-need (simple-error) ()
  (:documentation "A command wants something `*capability-table*' does not have."))

(defn find-capability ((name symbol)) capability
  (or (find name *capability-table* :key #'capability-name)
      (error 'unknown-need :format-control "~s is not a capability; see *capability-table*"
                           :format-arguments (list name))))

(defn check-needs ((needs list)) list
  "NEEDS, all of which must be capabilities."
  (mapc #'find-capability needs)
  needs)

(defn has-p ((need symbol) &optional (path string (or (uiop:getenv "PATH") ""))) boolean
  "Whether NEED is here, for the one we are talking to."
  (let ((c (find-capability need)))
    (and (not (and (capability-local c) *origin*))
         (case *capabilities*
           ((t) t)
           (:probe (funcall (capability-probe c) path))
           (otherwise (and (member need *capabilities*) t))))))

(defn missing-need ((needs list)) (or null capability)
  "The first of NEEDS that is not here."
  (let ((name (find-if-not #'has-p needs)))
    (and name (find-capability name))))

(defn covered-p ((program (or string keyword)) (needs list)) boolean
  "Whether a command with NEEDS may run PROGRAM."
  (and (or (member program *everywhere* :test #'equal)
           (some (lambda (n) (member program (capability-programs (find-capability n))
                                     :test #'equal))
                 needs))
       t))
