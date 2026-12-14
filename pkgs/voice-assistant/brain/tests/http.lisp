;;; The protocol's messages over HTTP.

(in-package #:va-tests)

(defun over-http (request)
  "What the HTTP listener answers to the text REQUEST, lines split."
  (let ((out (make-string-output-stream)))
    (with-input-from-string (in request)
      (va:fake-effects-value (va::http-converse (make-two-way-stream in out))))
    (uiop:split-string (remove #\Return (get-output-stream-string out)) :separator '(#\Newline))))

(defun crlf (&rest lines)
  "LINES, each ended the way HTTP ends them."
  (format nil "~{~a~c~c~}" (loop for l in lines append (list l #\Return #\Newline))))

(defun post (body)
  (format nil "~a~a"
          (crlf "POST / HTTP/1.1" "Host: brain"
                (format nil "Content-Length: ~d"
                        (length (sb-ext:string-to-octets body :external-format :utf-8)))
                "")
          body))

(defun heard-json (text &optional (more ""))
  (format nil "{\"id\":1,\"type\":\"heard\",\"text\":\"~a\",\"now\":36000,\"today\":20383~a}"
          text more))

(defun answers (request)
  "The messages in the body of what is answered to REQUEST."
  (mapcar #'com.inuoe.jzon:parse
          (remove "" (rest (member "" (over-http request) :test #'string=)) :test #'string=)))

(define-test messages-over-http
  :parent va-tests
  (conversation
   (is equal "HTTP/1.1 200 OK" (first (over-http (post (heard-json "roll a die")))))
   ;; What is said while we work comes first, the reply last.
   (is equal '("filler" "heard")
       (mapcar (lambda (m) (gethash "type" m)) (answers (post (heard-json "tell me a joke")))))
   ;; Bytes are counted, not characters.
   (let ((parse (format nil "{\"type\":\"parse\",\"texts\":[\"caf~c\"],\"now\":0,\"today\":20383}"
                        (code-char 233))))
     (is equal "parsed" (gethash "type" (first (answers (post parse))))))))

(define-test http-callers-are-not-at-the-machine
  :parent va-tests
  (conversation
   (flet ((speech (origin)
            (gethash "speech" (first (answers (post (heard-json "lock the screen" origin)))))))
     (is equal "I can't get to this machine from here." (speech ""))
     (is equal "I can't get to this machine from here." (speech ",\"origin\":\"mic\"")))))

(define-test http-refuses-what-is-not-a-message
  :parent va-tests
  (is equal "HTTP/1.1 405 Method Not Allowed" (first (over-http (crlf "GET / HTTP/1.1" ""))))
  (is equal "HTTP/1.1 413 Content Too Large"
      (first (over-http (crlf "POST / HTTP/1.1" "Content-Length: 99999999" "")))))
