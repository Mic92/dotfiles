;;; The protocol's messages over HTTP, for whoever is not this machine's
;;; microphone: POST one message, get back JSON lines, the reply last.

(in-package #:va)

(defconstant +http-body-limit+ 65536
  "Bytes of a request we read. An utterance is a sentence.")

(define-condition bad-request (simple-error) ()
  (:documentation "A request we answer with a status line, which is its text."))

(defn refuse ((status string)) nil
  (error 'bad-request :format-control status))

(defn http-line ((stream stream)) string
  "The next line without its line ending. A missing one ends the headers."
  (string-right-trim '(#\Return) (or (read-line stream nil) "")))

(defn utf-8-length ((c character)) (integer 1 4)
  (let ((code (char-code c)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(defn http-body ((stream stream) (bytes (integer 0))) string
  "The next BYTES of STREAM, which decodes UTF-8 for us."
  (with-output-to-string (out)
    (loop with left = bytes
          while (plusp left)
          do (let ((c (read-char stream nil)))
               (unless c (refuse "400 Bad Request"))
               (write-char c out)
               (decf left (utf-8-length c))))))

(defn http-request ((stream stream)) string
  "The body of the POST on STREAM."
  (let ((method (first (split-words (http-line stream))))
        (length nil))
    (loop for line = (http-line stream)
          for colon = (position #\: line)
          until (string= line "")
          do (when (and colon (string-equal "content-length" (subseq line 0 colon)))
               (setf length (parse-integer line :start (1+ colon) :junk-allowed t))))
    (cond ((not (equal method "POST")) (refuse "405 Method Not Allowed"))
          ((null length) (refuse "411 Length Required"))
          ((not (<= 0 length +http-body-limit+))
           (refuse "413 Content Too Large"))
          (t (http-body stream length)))))

(defn from-outside ((msg json)) json
  "MSG marked as not from this machine's microphone, whatever it claims."
  (when (hash-table-p msg)
    (multiple-value-bind (origin given) (gethash "origin" msg)
      (when (or (not given) (stringp origin))
        (setf (gethash "origin" msg) (format nil "web/~a" (or origin "anonymous"))))))
  msg)

(defn http-converse ((stream stream)) null
  "Answer the one request on STREAM. The connection ends the response, so
lines go out as they are ready."
  (flet ((line (text) (format stream "~a~c~c" text #\Return #\Newline)))
    (handler-case
        (let ((msg (from-outside (parse-json (http-request stream)))))
          (line "HTTP/1.1 200 OK")
          (line "Content-Type: application/x-ndjson")
          (line "Connection: close")
          (line "")
          (let ((*send* (lambda (m) (write-line (jzon:stringify m) stream) (finish-output stream))))
            (write-line (answer-json msg) stream)))
      (bad-request (c)
        (line (format nil "HTTP/1.1 ~a" c))
        (line "Content-Length: 0")
        (line "Connection: close")
        (line "")))
    (finish-output stream))
  nil)
