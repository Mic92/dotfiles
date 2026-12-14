;;; What commands need of the machine they run on.

(in-package #:va-tests)

(defun example-programs (command)
  "The programs COMMAND's examples run, :append for a file written."
  (let (programs)
    (dolist (example (va:command-examples command) programs)
      (let ((a (va::parse-text example)))
        (when (and a (eq (va::action-command a) command))
          (dolist (effect (va:fake-effects (handler-case (va::perform a) (error () nil))))
            (pushnew (first effect) programs :test #'equal)))))))

(define-test commands-declare-what-they-run
  :parent va-tests
  ;; A machine without the desktop is offered only what it can do, which
  ;; holds as long as no command reaches past what it declares.
  (with-focus ()
    (dolist (c (va:commands))
      (dolist (program (example-programs c))
        (true (va::covered-p program (va::command-needs c))
              "~a runs ~a, which its needs ~a do not cover"
              (va:command-name c) program (va::command-needs c))))))

(defun performed (text)
  "The speech and the effects of running TEXT."
  (let (speech)
    (values (va:fake-effects (setf speech (va::reply-speech (va::perform (va::parse-text text)))))
            speech)))

(define-test missing-needs-are-said-not-tried
  :parent va-tests
  (with-focus ()
    (let ((va::*capabilities* '(va::speaker)))
      (true (performed "volume up"))
      (multiple-value-bind (effects speech) (performed "check my mail")
        (is equal nil effects)
        (is equal "I can't get to your mail from here." speech))
      ;; All of them, not any.
      (is equal nil (performed "play radio 1")))))

(define-test commands-without-needs-run-anywhere
  :parent va-tests
  (with-focus ()
    (let ((va::*capabilities* '()))
      (false (search "can't" (nth-value 1 (performed "roll a die")))))))

(define-test probes-tell-what-this-machine-has
  :parent va-tests
  (let ((va::*capabilities* :probe)
        (dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "va-path-~d" (random 1000000000))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (is equal nil (va::has-p 'va::lists (namestring dir)))
           (with-open-file (out (merge-pathnames "todo" dir) :direction :output) (terpri out))
           (true (va::has-p 'va::lists (namestring dir))))
      (uiop:delete-directory-tree dir :validate t))))

(define-test strangers-leave-the-machine-alone
  :parent va-tests
  (with-focus ()
    (let ((va::*origin* "web/tablet"))
      (multiple-value-bind (effects speech) (performed "lock the screen")
        (is equal nil effects)
        (is equal "I can't get to this machine from here." speech))
      ;; What is not about the machine still works for them.
      (true (performed "volume up")))))

(define-test needs-are-known
  :parent va-tests
  (fail (va::check-needs '(va::teleporter))))
