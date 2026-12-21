;;; http-server-tests.el --- Test suite for http-server.el -*- lexical-binding: t -*-

;; Author: Marten Lienen <ml@martenlienen.com>

;;; License

;; This file is part of http-server.

;; http-server is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.

;; http-server is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with http-server.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'http-server)
(require 'plz)
(require 'rfc2231)

;;; Utilities

(defmacro with-server (server form &rest body)
  "Bind SERVER to FORM, execute BODY, then stop the server."
  (declare (indent 2) (debug (symbolp sexp body)))
  `(let* ((,server ,form))
     (unwind-protect
         (progn ,@body)
       (http-server-stop ,server))))

(cl-defun plz-server (method server path &rest args &key (timeout 1) &allow-other-keys)
  "Send a METHOD request to SERVER / PATH with plz.

Fail after at most TIMEOUT seconds.  ARGS are passed as-is to `plz'."
  (let (response curl-error)
    (cl-flet* ((decode-response (r)
                 (let* ((headers (mapcar (lambda (header)
                                           (cons (intern (capitalize (symbol-name (car header))))
                                                 (cdr header)))
                                         (plz-response-headers r)))
                        (coding-system
                         (if-let* ((content-type (alist-get 'Content-Type headers))
                                   (params (cdr (rfc2231-parse-string content-type)))
                                   (charset (alist-get 'charset params))
                                   (coding-system (coding-system-from-name charset)))
                             coding-system
                           'utf-8))
                        (body (decode-coding-string (plz-response-body r) coding-system)))
                   (setq response `( :status ,(plz-response-status r)
                                     :headers ,headers
                                     :body ,body))))
               (plz-else (e)
                 (if-let* ((err (plz-error-curl-error e)))
                     (setq curl-error err)
                   (decode-response (plz-error-response e)))))
      (with-timeout (timeout (error (format "Request timed out: %s %s %s" method server path)))
        (let ((plz-curl-default-args (append `("--request-target" ,path) plz-curl-default-args)))
          (apply #'plz method (http-server-url server)
                 :as 'response
                 :then (lambda (r) (decode-response r))
                 :else #'plz-else
                 ;; plz's decoding does not read the coding system correctly from Content-Type
                 :decode nil
                 args))
        (while (not (or curl-error response))
          (accept-process-output nil 0.01))))
    (if curl-error
        (signal 'error (format "curl error: %s" curl-error))
      response)))

(cl-defun respond-with (response &key
                                 (status nil check-status)
                                 (headers nil check-headers)
                                 (body nil check-body))
  "Check the response RESPONSE for STATUS, HEADERS and BODY."
  (and (or (not check-status)
           (= status (plist-get response :status)))
       (or (not check-headers)
           (cl-loop for (name . value) in headers
                    for received = (alist-get name (plist-get response :headers))
                    always (and received (or (not value) (equal value received)))))
       (or (not check-body)
           (equal body (plist-get response :body)))))

(cl-defun respond-with-explain (response &key
                                         (status nil check-status)
                                         (headers nil check-headers)
                                         (body nil check-body))
  "Explainer for `respond-with'.

Returns a failure message string if RESPONSE does not match the expected
STATUS, HEADERS, or BODY, or nil if all checked fields match."
  (let (failures)
    (when (and check-status (/= status (plist-get response :status)))
      (push (format "Expected status %s, got %s"
                    status (plist-get response :status))
            failures))
    (when check-headers
      (cl-loop for (name . value) in headers
               for received = (alist-get name (plist-get response :headers))
               unless (and received (or (not value) (equal value received)))
               do (push (format "Header %s: expected %S, got %S"
                                name value received)
                        failures)))
    (when (and check-body (not (equal body (plist-get response :body))))
      (push (format "Expected %s bytes, got %s bytes.\nGot:     %S\nReceived: %S"
                    (length body)
                    (length (plist-get response :body))
                    body
                    (plist-get response :body))
            failures))
    (when failures
      (mapconcat #'identity (nreverse failures) "\n"))))

(put 'respond-with 'ert-explainer #'respond-with-explain)

(defmacro with-raw-connection (conn server &rest body)
  "Bind CONN to a raw TCP connection to SERVER, execute BODY, then close CONN.

Unlike curl, a raw connection exposes connection reuse and closing."
  (declare (indent 2) (debug (symbolp form body)))
  `(let ((,conn (make-network-process :name "raw-client"
                                      :buffer (generate-new-buffer " *raw-client*")
                                      :host "127.0.0.1"
                                      :service (process-contact ,server :service)
                                      :coding 'binary
                                      :sentinel #'ignore)))
     (unwind-protect
         (progn ,@body)
       (delete-process ,conn)
       (kill-buffer (process-buffer ,conn)))))

(defun raw--response-end ()
  "Return the end position of the first complete response in the buffer or nil."
  (goto-char (point-min))
  (when-let* ((header-end (search-forward "\r\n\r\n" nil t)))
    (goto-char (point-min))
    (cond
     ((re-search-forward "^Content-Length: \\([0-9]+\\)\r$" header-end t)
      (let ((end (+ header-end (string-to-number (match-string 1)))))
        (when (<= end (point-max)) end)))
     ((search-forward "Transfer-Encoding: chunked\r\n" header-end t)
      (goto-char (- header-end 2))
      (search-forward "\r\n0\r\n\r\n" nil t))
     ;; Responses without a body, such as 204 No Content
     (t header-end))))

(cl-defun raw-response (conn request &key (timeout 1))
  "Send REQUEST on CONN and return the complete response as a string."
  (process-send-string conn request)
  (raw-read-response conn :timeout timeout))

(cl-defun raw-read-response (conn &key (timeout 1))
  "Wait for the next complete response on CONN and return it as a string."
  (with-current-buffer (process-buffer conn)
    (let (end)
      (with-timeout (timeout (error "Incomplete response: %S" (buffer-string)))
        (while (not (setq end (raw--response-end)))
          (accept-process-output conn 0.01)))
      (prog1 (buffer-substring (point-min) end)
        (delete-region (point-min) end)))))

(defun raw-received (conn)
  "Wait briefly and return everything received on CONN so far."
  (accept-process-output conn 0.1)
  (with-current-buffer (process-buffer conn)
    (buffer-string)))

(defmacro wait-for (form)
  "Process events until FORM is non-nil."
  `(with-timeout (1 (error "Timed out waiting for %S" ',form))
     (while (not ,form)
       (accept-process-output nil 0.01))))

(cl-defun raw-closed-p (conn &key (timeout 0.2))
  "Return non-nil if the server closes CONN within TIMEOUT seconds."
  (with-timeout (timeout nil)
    (while (process-live-p conn)
      (accept-process-output conn 0.01))
    t))

(defun host-response (server host)
  "Return the response of SERVER to a GET request with Host header HOST."
  (with-raw-connection conn server
    (raw-response conn (format "GET / HTTP/1.1\r\nHost: %s\r\n\r\n" host))))

(defun raw-header (response name)
  "Return the values of header NAME in the raw RESPONSE string."
  (let ((header-end (string-search "\r\n\r\n" response))
        (start 0)
        values)
    (while (and (string-match (format "^%s: \\(.*\\)\r$" (regexp-quote name)) response start)
                (< (match-beginning 0) header-end))
      (push (match-string 1 response) values)
      (setq start (match-end 0)))
    (nreverse values)))

(defun ignore-request-errors (process-request &rest args)
  "Call PROCESS-REQUEST with ARGS and ignore errors that would abort batch Emacs."
  (condition-case nil
      (apply process-request args)
    ((error quit) nil)))

(defmacro with-request-errors-ignored (&rest body)
  "Execute BODY while ignoring errors that escape request processing."
  (declare (indent 0) (debug (body)))
  `(unwind-protect
       (progn
         (advice-add 'http-server--process-request :around #'ignore-request-errors)
         ,@body)
     (advice-remove 'http-server--process-request #'ignore-request-errors)))

;;; Request parsing

(ert-deftest http-server-parse-a-get-request ()
  "Parse a basic GET request."
  (with-temp-buffer
    (insert "GET /some/path HTTP/1.1\r
Accept: text/elisp\r
\r
")
    (should (equal (http-server--parse-http-request)
                   '( :method "GET"
                      :target "/some/path"
                      :headers (("Accept" . "text/elisp")))))))

(ert-deftest http-server-parse-a-post-request-with-body ()
  "Parse a POST request with body."
  (with-temp-buffer
    (insert "POST /the/form HTTP/1.1\r
Content-Type: application/x-www-form-urlencoded\r
Content-Length: 27\r
\r
field1=value1&field2=value2")
    (should (equal (http-server--parse-http-request)
                   '( :method "POST"
                      :target "/the/form"
                      :headers (("Content-Type" . "application/x-www-form-urlencoded")
                                ("Content-Length" . "27"))
                      :body "field1=value1&field2=value2")))))

(ert-deftest http-server-parse-a-post-request-with-empty-body ()
  "Parse a POST request with body."
  (with-temp-buffer
    (insert "POST /the/form HTTP/1.1\r
Content-Length: 0\r
\r
")
    (should (equal (http-server--parse-http-request)
                   '( :method "POST"
                      :target "/the/form"
                      :headers (("Content-Length" . "0"))
                      :body "")))))

(ert-deftest http-server-parse-a-request-with-newline-in-body ()
  "Parse a request with a newline character in the body."
  (with-temp-buffer
    (insert "PATCH / HTTP/1.1\r
Content-Length: 3\r
\r
a
b")
    (should (equal (http-server--parse-http-request)
                   '( :method "PATCH"
                      :target "/"
                      :headers (("Content-Length" . "3"))
                      :body "a\nb")))))

(ert-deftest http-server-parse-a-request-with-utf-8-body ()
  "Parse a request with multi-byte UTF-8 as raw bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; 'café' encoded as UTF-8 is 5 bytes; Content-Length is in bytes.
    (insert "POST /u HTTP/1.1\r
Content-Length: 5\r
\r
")
    (insert (unibyte-string ?c ?a ?f #xc3 #xa9))
    (let ((parsed (http-server--parse-http-request)))
      (should (equal (plist-get parsed :method) "POST"))
      (let ((body (plist-get parsed :body)))
        (should-not (multibyte-string-p body))
        (should (= (length body) 5))
        (should (equal (decode-coding-string body 'utf-8) "café"))))))

(ert-deftest http-server-parse-request-chunked-transmission ()
  "Parse a request arriving in chunks from the network."
  (with-temp-buffer
    (insert "POST /chunked HTTP/")
    (save-excursion
      (should (equal (http-server--parse-http-request) 'incomplete)))
    (insert "1.1\r
Content-Length: ")
    (save-excursion
      (should (equal (http-server--parse-http-request) 'incomplete)))
    (insert "4\r
")
    (save-excursion
      (should (equal (http-server--parse-http-request) 'incomplete)))
    (insert "\r
abc")
    (save-excursion
      (should (equal (http-server--parse-http-request) 'incomplete)))
    (insert "d")
    (should (equal (http-server--parse-http-request)
                   '( :method "POST"
                      :target "/chunked"
                      :headers (("Content-Length" . "4"))
                      :body "abcd")))))

(ert-deftest http-server-parse-transfer-encoding-chunked ()
  "Parse a request in chunked transfer encoding."
  (with-temp-buffer
    (insert "POST /upload HTTP/1.1\r
Content-Type: text/markdown; charset=utf-8\r
Transfer-Encoding: chunked\r
\r
10\r
* a heading\nwith\r
B\r
 body text.\r
0\r
\r
")
    (should (equal (http-server--parse-http-request)
                   '( :method "POST"
                      :target "/upload"
                      ;; No Transfer-Encoding here
                      :headers (("Content-Type" . "text/markdown; charset=utf-8"))
                      :body "* a heading
with body text.")))))

;;; Parsing incomplete request

(ert-deftest http-server-parse-every-prefix-of-a-chunked-request-as-incomplete ()
  "Parse a chunked request that might be cut off anywhere by the network."
  (let ((request "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5;ext\r\nhello\r\n0\r\n\r\n"))
    (dotimes (end (length request))
      (with-temp-buffer
        (insert (substring request 0 end))
        (should (equal (cons end (http-server--parse-http-request))
                       (cons end 'incomplete)))))
    (with-temp-buffer
      (insert request)
      (should (equal (http-server--parse-http-request)
                     '(:method "POST" :target "/" :headers () :body "hello"))))))

(ert-deftest http-server-parse-a-request-with-incomplete-body ()
  "Parse a request with incomplete body."
  (with-temp-buffer
    (insert "PUT / HTTP/1.1\r
Content-Length: 10\r
\r
four")
    (should (equal (http-server--parse-http-request) 'incomplete))))

(ert-deftest http-server-parse-request-arriving-byte-by-byte-in-linear-time ()
  "Parsing must not start over for each received piece of a request."
  (let* ((chunks (apply #'concat (make-list 700 "1\r\nx\r\n")))
         (headers (apply #'concat (mapcar (lambda (i) (format "X-%d: value\r\n" i))
                                          (number-sequence 1 150))))
         (request (concat "POST / HTTP/1.1\r\n" headers
                          "Transfer-Encoding: chunked\r\n\r\n" chunks "0\r\n\r\n"))
         (start (float-time))
         result)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dotimes (i (length request))
        (goto-char (point-max))
        (insert (aref request i))
        (setq result (http-server--parse-http-request))
        (unless (= (1+ i) (length request))
          (should (eq result 'incomplete)))))
    (should (equal (plist-get result :body) (make-string 700 ?x)))
    (should (< (- (float-time) start) 0.5))))

(ert-deftest http-server-parse-long-chunk-size-line-in-linear-time ()
  "A long chunk size line must not be matched repeatedly or with backtracking."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n")
    (let ((start (float-time)))
      (dotimes (_ 40)
        (goto-char (point-max))
        (insert (make-string 1000 ?f))
        (should (eq (http-server--parse-http-request) 'incomplete)))
      (should (< (- (float-time) start) 0.5)))))

(ert-deftest http-server-parse-chunk-with-long-extension-in-linear-time ()
  "A chunk whose extension and data arrive in pieces is parsed once."
  (let ((request (concat "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
                         "1000;" (make-string 40000 ?x) "\r\n"
                         (make-string #x1000 ?y) "\r\n0\r\n\r\n"))
        (start (float-time))
        result)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (cl-loop for i from 0 below (length request) by 10
               do (goto-char (point-max))
               (insert (substring request i (min (+ i 10) (length request))))
               (setq result (http-server--parse-http-request))))
    (should (equal (plist-get result :body) (make-string #x1000 ?y)))
    (should (< (- (float-time) start) 0.5))))

(ert-deftest http-server-parse-an-incomplete-request-line ()
  "Parse an incomplete request line."
  (with-temp-buffer
    (insert "GET /some/path H")
    (should (equal (http-server--parse-http-request) 'incomplete))))

(ert-deftest http-server-parse-an-incomplete-header-line ()
  "Parse an incomplete header line."
  (with-temp-buffer
    (insert "GET /some/path HTTP/1.1\r
Authoriz")
    (should (equal (http-server--parse-http-request) 'incomplete))))

;;; Parsing invalid requests

(ert-deftest http-server-parse-an-invalid-request-line ()
  "Parse an incomplete request line."
  (with-temp-buffer
    (insert "GET /some/path HTXX/1.1\r
Accept: text/html\r
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-an-invalid-header-line ()
  "Parse an invalid header line."
  (with-temp-buffer
    (insert "PATCH / HTTP/1.1\r
Authorizationno-sep-bearer\r
\r
The update")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-request-with-content-length-and-transfer-encoding ()
  "Parsing fails with Content-Length and Transfer-Encoding."
  (with-temp-buffer
    (insert "PATCH / HTTP/1.1\r
Content-Length: 0\r
Transfer-Encoding: chunked\r
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-request-with-multiple-content-lengths ()
  "Parsing fails with multiple Content-Length headers."
  (dolist (second-length '("5" "1"))
    (with-temp-buffer
      (insert (format "PATCH / HTTP/1.1\r
Content-Length: 1\r
content-length: %s\r
\r
hello" second-length))
      (should (equal (car (http-server--parse-http-request)) 'Bad-Request)))))

(ert-deftest http-server-parse-request-with-multiple-transfer-encodings ()
  "Parsing fails with multiple Transfer-Encoding headers."
  (with-temp-buffer
    (insert "PATCH / HTTP/1.1\r
Transfer-Encoding: chunked\r
Transfer-Encoding: chunked\r
\r
0\r
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-transfer-encoding-chunk-too-long ()
  "Request with a TE chunk longer than announced."
  (with-temp-buffer
    (insert "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
4\r
long text\r
0\r
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-request-with-unknown-transfer-encoding ()
  "Request with unknown transfer encoding fails."
  (with-temp-buffer
    (insert "PATCH / HTTP/1.1\r
Transfer-Encoding: gzip, chunked\r
\r
0\r
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Not-Implemented))))

(ert-deftest http-server-parse-transfer-encoding-chunked-trailers ()
  "Request with TE trailers fails."
  (with-temp-buffer
    (insert "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
4\r
text\r
0\r
Content-Type: text/html
\r
")
    (should (equal (car (http-server--parse-http-request)) 'Not-Implemented))))

(ert-deftest http-server-parse-transfer-encoding-invalid-chunk-size ()
  "Request with an invalid chunk size line."
  (with-temp-buffer
    (insert "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
xyz\r
")
    (should (equal (car (http-server--parse-http-request)) 'Bad-Request))))

(ert-deftest http-server-parse-transfer-encoding-chunk-extensions ()
  "Chunk extensions as defined in RFC 9112 are accepted and ignored."
  (dolist (ext '(";a" " ; a" ";a=b" " ;\ta\t=\tb" ";a=\"\"" ";a=\"x;y \\\" \\\\\""
                 ";a;b=c;d=\"e\""))
    (with-temp-buffer
      (insert "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
              "5" ext "\r\nhello\r\n0" ext "\r\n\r\n")
      (should (equal (cons ext (http-server--parse-http-request))
                     (cons ext '(:method "POST" :target "/" :headers () :body "hello")))))))

(ert-deftest http-server-parse-transfer-encoding-chunk-size-with-garbage ()
  "Anything but a chunk extension after the chunk size is rejected."
  (dolist (ext '("x" " 5" " " "\t" "\r" ";a\rb" ";a\nb" "\n"))
    (with-temp-buffer
      (insert "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
              "5" ext "\r\nhello\r\n0\r\n\r\n")
      (should (equal (cons ext (car (http-server--parse-http-request)))
                     (cons ext 'Bad-Request))))))

;;; UTF-8

(ert-deftest http-server-decode-utf-8 ()
  "Invalid UTF-8 is rejected and valid UTF-8 decoded without converting line breaks."
  (should (equal (http-server--decode-utf-8 (unibyte-string #xc3 #xa4)) "ä"))
  (should (equal (http-server--decode-utf-8 (unibyte-string #xf4 #x8f #xbf #xbf))
                 (string #x10ffff)))
  (should (equal (http-server--decode-utf-8 "a\r\nb\rc") "a\r\nb\rc"))
  (should (equal (http-server--decode-utf-8 (unibyte-string #xef #xbb #xbf ?a))
                 (string #xfeff ?a)))
  (dolist (invalid (list (unibyte-string #xff)                  ; invalid byte
                         (unibyte-string #xc3)                  ; truncated sequence
                         (unibyte-string #xc0 #x80)             ; overlong encoding
                         (unibyte-string #xed #xa0 #x80)        ; surrogate U+D800
                         (unibyte-string #xf4 #x90 #x80 #x80))) ; beyond U+10FFFF
    (should-not (http-server--decode-utf-8 invalid))))

;;; Parsing request targets

(ert-deftest http-server-split-target-keeps-encoding ()
  "Keep path and query percent-encoded."
  (should (equal (http-server--split-origin-form-target "/a%2Fb/%E2%82%AC?a=1%262&b=%2541")
                 '("/a%2Fb/%E2%82%AC" . "a=1%262&b=%2541"))))

(ert-deftest http-server-split-target-without-query ()
  "Distinguish a missing query from an empty one."
  (should (equal (http-server--split-origin-form-target "/a") '("/a" . nil)))
  (should (equal (http-server--split-origin-form-target "/a?") '("/a" . ""))))

(ert-deftest http-server-split-target-rejects-non-origin-form ()
  "Reject targets that are not in origin-form."
  (should-not (http-server--split-origin-form-target "http://example.com/"))
  (should-not (http-server--split-origin-form-target "*"))
  (should-not (http-server--split-origin-form-target "/a b")))

(ert-deftest http-server-decode-path-segments ()
  "Decode path segments without splitting at encoded slashes."
  (should (equal (http-server-decode-path "/") '("")))
  (should (equal (http-server-decode-path "/files/a%2Fb/") '("files" "a/b" "")))
  (should (equal (http-server-decode-path "/%E2%82%AC/a+b/%0A") '("€" "a+b" "\n"))))

(ert-deftest http-server-decode-path-rejects-invalid-utf-8 ()
  "Signal an error for invalid UTF-8 in a path segment."
  (should-error (http-server-decode-path "/%FF") :type 'http-server-bad-request))

(ert-deftest http-server-decode-query-fields ()
  "Decode a query as application/x-www-form-urlencoded."
  (should (equal (http-server-decode-query nil) nil))
  (should (equal (http-server-decode-query "") nil))
  (should (equal (http-server-decode-query "a=1%262&b=x+y%2B&b&c=%2541&&d=e=f&pet=%F0%9F%90%9C&n=%0D%0A")
                 '(("a" . "1&2") ("b" . "x y+") ("b" . "") ("c" . "%41")
                   ("d" . "e=f") ("pet" . "🐜") ("n" . "\r\n")))))

(ert-deftest http-server-decode-query-rejects-invalid-utf-8 ()
  "Signal an error for invalid UTF-8 in a query field."
  (should-error (http-server-decode-query "a=%C3") :type 'http-server-bad-request))

;;; On-the-network HTTP interactions

(ert-deftest http-server-rejects-unsupported-http-version ()
  (with-server server (http-server-start
                       :on-request (lambda (request) `(:status OK))
                       :log-level 'trace)
    (with-raw-connection conn server
      (let ((response (raw-response conn "GET / HTTP/1.0\r\nHost: localhost\r\n\r\n")))
        (should (string-prefix-p "HTTP/1.1 505" response))))))

(ert-deftest http-server-rejects-invalid-content-length ()
  (with-server server (http-server-start :log-level 'trace)
    (should (respond-with (plz-server 'post server "/"
                                      :headers '((Content-Length . "-1"))
                                      :body "test")
                          :status 400))))

(ert-deftest http-server-rejects-unsupported-methods ()
  "RFC 9110 §9.1: Unknown methods get 501, including TRACE and CONNECT by default."
  (dolist (method '(trace connect unknown))
    (with-server server (http-server-start :on-request (lambda (_r) '(:status OK))
                                           :log-level 'trace)
      (should (respond-with (plz-server method server "/")
                            :status 501)))))

(ert-deftest http-server-rejects-unsupported-request-targets ()
  (dolist (path '("*" "no/slash/first" "/€"))
    (with-server server (http-server-start :log-level 'trace)
      (should (respond-with (plz-server 'get server path) :status 400)))))

(ert-deftest http-server-accepts-extra-methods ()
  (with-server server (http-server-start :log-level 'trace)
    (should (respond-with (plz-server 'extra server "/")
                          :status 501)))
  (with-server server (http-server-start :on-request (lambda (_r) '(:status OK))
                                         :extra-methods '(EXTRA)
                                         :log-level 'trace)
    (should (respond-with (plz-server 'extra server "/")
                          :status 200))))

(ert-deftest http-server-not-found-without-request-handler ()
  (with-server server (http-server-start :log-level 'trace)
    (should (respond-with (plz-server 'get server "/") :status 404))))

(ert-deftest http-server-sends-default-status ()
  (with-server server (http-server-start :on-request (lambda (request) nil)
                                         :default-status 'Method-Not-Allowed
                                         :log-level 'trace)
    (should (respond-with (plz-server 'get server "/")
                          :status 405))))

(ert-deftest http-server-sends-numerical-status ()
  (with-server server (http-server-start :on-request
                                         (lambda (_r)
                                           '(:status 201))
                                         :log-level 'trace)
    (should (respond-with (plz-server 'get server "/") :status 201))))

(ert-deftest http-server-sends-string-status ()
  (with-server server (http-server-start :on-request
                                         (lambda (_r)
                                           '(:status "418 I'm a teapot"))
                                         :log-level 'trace)
    (should (respond-with (plz-server 'get server "/") :status 418))))

(ert-deftest http-server-sends-status-headers-and-body ()
  (with-server server (http-server-start :on-request (lambda (_request)
                                                       '( :status Created
                                                          :headers ((Location . "http://server/item"))
                                                          :body "some\ntext"))
                                         :log-level 'trace)
    (should (respond-with (plz-server 'get server "/")
                          :status 201
                          :headers '((Location . "http://server/item")
                                     (Content-Length . "9"))
                          :body "some\ntext"))))

(ert-deftest http-server-passes-request-to-handler ()
  "Check that the server passes request to the :on-request handler."
  (let (request)
    (with-server server (http-server-start :on-request (lambda (r) (setq request r) nil)
                                           :log-level 'trace)
      (plz-server 'post server "/pa%2Fth?name=Em%26cs"
                  :headers '(("Accept" . "text/elisp")
                             ;; Check for case-insensitive headers
                             ("coNTent-tyPE" . "text/plain"))
                  :body "The Body")
      (should (equal (plist-get request :method) 'POST))
      (should (equal (plist-get request :path) "/pa%2Fth"))
      (should (equal (plist-get request :query) "name=Em%26cs"))
      (should (equal (alist-get 'Accept (plist-get request :headers)) "text/elisp"))
      (should (equal (alist-get 'Content-Type (plist-get request :headers)) "text/plain"))
      (should (equal (plist-get request :body) "The Body"))
      (should (processp (plist-get request :connection))))))

(ert-deftest http-server-responds-400-on-bad-request ()
  "Answer `http-server-bad-request' from sync and async handlers with 400."
  (dolist (on-request (list (lambda (request)
                              (http-server-decode-path (plist-get request :path)))
                            (lambda (request _send-response)
                              (http-server-decode-path (plist-get request :path)))))
    (with-server server (http-server-start :on-request on-request :log-level 'trace)
      (with-request-errors-ignored
        (with-raw-connection conn server
          (should (string-prefix-p "HTTP/1.1 400"
                                   (raw-response conn "GET /%FF HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))))

(ert-deftest http-server-accepts-extra-headers ()
  "Check that the server passes extra headers to the :on-request handler."
  (let (request)
    (with-server server (http-server-start :on-request
                                           (lambda (r)
                                             (setq request r)
                                             '(:status OK))
                                           :extra-headers '(X-Emacs-Header)
                                           :log-level 'trace)
      (should (respond-with (plz-server 'get server "/" :headers '(("X-Emacs-Header" . "1.0")))
                            :status 200))
      (should (equal (alist-get 'X-Emacs-Header (plist-get request :headers)) "1.0")))))

(ert-deftest http-server-unknown-headers-ignored-by-default ()
  "Check that unknown headers are silently dropped by default."
  (let (request)
    (with-server server (http-server-start :on-request
                                           (lambda (r)
                                             (setq request r)
                                             '(:status OK))
                                           :log-level 'trace)
      (should (respond-with (plz-server 'get server "/" :headers '(("X-Custom" . "value")))
                            :status 200))
      (should-not (alist-get 'X-Custom (plist-get request :headers))))))

(ert-deftest http-server-unknown-header-function-identity ()
  "Check that :unknown-header-function #'identity keeps unknown headers as strings."
  (let (request)
    (with-server server (http-server-start :on-request
                                           (lambda (r)
                                             (setq request r)
                                             '(:status OK))
                                           :unknown-header-function #'identity
                                           :log-level 'trace)
      (should (respond-with (plz-server 'get server "/"
                                        :headers '(("X-Custom-Header" . "yes")))
                            :status 200))
      (should (equal (assoc "X-Custom-Header" (plist-get request :headers))
                     '("X-Custom-Header" . "yes"))))))

(ert-deftest http-server-sends-async-body ()
  (with-server server (http-server-start
                       :on-request
                       (lambda (_request)
                         (list :status 'OK
                               :headers '((Content-Type . "text/plain"))
                               :body
                               (lambda (send-chunk)
                                 (funcall send-chunk "hello world, with a long-ish\n")
                                 (funcall send-chunk "message to test hex chunk length" :last t))))
                       :log-level 'trace)
    (should (respond-with (plz-server 'get server "/")
                          :body "hello world, with a long-ish\nmessage to test hex chunk length"))))

(ert-deftest http-server-empty-chunk-sends-nothing ()
  "An empty chunk is skipped instead of ending the response early."
  (with-server server (http-server-start
                       :on-request (lambda (_request)
                                     `( :status OK
                                        :body ,(lambda (send-chunk)
                                                 (funcall send-chunk "a")
                                                 (funcall send-chunk "")
                                                 (funcall send-chunk "b")
                                                 (funcall send-chunk "" :last t))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (should (string-suffix-p "\r\n\r\n1\r\na\r\n1\r\nb\r\n0\r\n\r\n"
                               (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))

(ert-deftest http-server-encodes-multibyte-bodies-as-utf-8 ()
  "Multibyte bodies and chunks are sent as UTF-8, keeping raw bytes as they are."
  (let ((text (with-temp-buffer (insert "Héllo") (buffer-string)))
        ;; Mixing in UTF-8 bytes makes them eight-bit raw-byte characters
        (mixed (concat "é" (encode-coding-string "ü" 'utf-8) (unibyte-string #xff))))
    (with-server server (http-server-start
                         :on-request
                         (lambda (request)
                           (pcase (plist-get request :path)
                             ("/text" `(:status OK :body ,text))
                             ("/mixed" `(:status OK :body ,mixed))
                             ("/chunk" `(:status OK
                                                 :body ,(lambda (send-chunk)
                                                          (funcall send-chunk text :last t))))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (let ((response (raw-response conn "GET /text HTTP/1.1\r\nHost: localhost\r\n\r\n")))
          (should (equal (raw-header response "Content-Length") '("6")))
          (should (string-suffix-p "\r\n\r\nH\303\251llo" (string-to-unibyte response))))
        (should (string-suffix-p "\r\n\r\n\303\251\303\274\377"
                                 (string-to-unibyte
                                  (raw-response conn "GET /mixed HTTP/1.1\r\nHost: localhost\r\n\r\n"))))
        (should (string-suffix-p "\r\n\r\n6\r\nH\303\251llo\r\n0\r\n\r\n"
                                 (string-to-unibyte
                                  (raw-response conn "GET /chunk HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))))

(ert-deftest http-server-async-response-handler-with-async-body ()
  (with-server server (http-server-start
                       :kill-log-buffer nil
                       :on-request
                       (lambda (_request send-response)
                         (funcall send-response
                                  `( :status Not-Acceptable
                                     :body
                                     ,(lambda (send-chunk)
                                        (funcall send-chunk "body async or not?" :last t)))))
                       :log-level 'trace)
    (should (respond-with (plz-server 'put server "/")
                          :status 406
                          :body "body async or not?"))))

(ert-deftest http-server-no-body-has-content-length-0 ()
  (with-server server (http-server-start
                       :kill-log-buffer nil
                       :on-request
                       (lambda (_request send-response)
                         (funcall send-response `(:status OK)))
                       :log-level 'trace)
    (should (respond-with (plz-server 'get server "/")
                          :status 200
                          :headers '((Content-Length . "0"))))))

(ert-deftest http-server-omits-content-length-where-forbidden ()
  ;; RFC 9110 §8.6
  (with-server server (http-server-start
                       :on-request (lambda (request)
                                     `(:status ,(string-to-number
                                                 (substring (plist-get request :path) 1))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (dolist (status '("204" "304"))
        (let ((response (raw-response conn (format "GET /%s HTTP/1.1\r\nHost: localhost\r\n\r\n" status))))
          (should (string-prefix-p (concat "HTTP/1.1 " status " ") response))
          (should-not (raw-header response "Content-Length"))))
      ;; Other responses without a body still announce the empty body
      (should (equal (raw-header (raw-response conn "GET /200 HTTP/1.1\r\nHost: localhost\r\n\r\n")
                                 "Content-Length")
                     '("0"))))))

(ert-deftest http-server-rejects-bodies-where-forbidden ()
  ;; RFC 9112 §6.3: 1xx, 204 and 304 responses end after the header section
  (with-server server (http-server-start
                       :on-request
                       (lambda (request)
                         (pcase (plist-get request :path)
                           ("/none" '(:status No-Content))
                           ("/string" '(:status No-Content :body "x"))
                           ("/function" `(:status Not-Modified
                                                  :body ,(lambda (send-chunk)
                                                           (funcall send-chunk "x" :last t))))))
                       :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (should (string-prefix-p "HTTP/1.1 204 "
                                 (raw-response conn "GET /none HTTP/1.1\r\nHost: localhost\r\n\r\n")))
        ;; Any body is an error, even an empty one
        (dolist (path '("/string" "/function"))
          (should (string-prefix-p
                   "HTTP/1.1 500 "
                   (raw-response conn (format "GET %s HTTP/1.1\r\nHost: localhost\r\n\r\n" path)))))))))

(ert-deftest http-server-rejects-framing-headers ()
  "The server frames the body, so handler framing headers would conflict."
  (with-server server (http-server-start
                       :on-request
                       (lambda (request)
                         (pcase (plist-get request :path)
                           ("/content-length" '(:headers ((Content-Length . "1")) :body "x"))
                           ("/lowercase" '(:headers ((content-length . "1")) :body "x"))
                           ("/transfer-encoding" '(:headers ((Transfer-Encoding . "chunked"))))))
                       :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (dolist (path '("/content-length" "/lowercase" "/transfer-encoding"))
          (should (string-prefix-p
                   "HTTP/1.1 500 "
                   (raw-response conn (format "GET %s HTTP/1.1\r\nHost: localhost\r\n\r\n" path)))))))))

(ert-deftest http-server-keeps-handler-date-in-any-case ()
  (with-server server (http-server-start
                       :on-request (lambda (_request) '(:headers ((date . "Thu, 01 Jan 1970 00:00:00 GMT"))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (should (equal (raw-header (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
                                 "Date")
                     '("Thu, 01 Jan 1970 00:00:00 GMT"))))))

(ert-deftest http-server-rejects-interim-responses ()
  "A 1xx response would end the exchange before the final response."
  (with-server server (http-server-start
                       :on-request (lambda (request)
                                     `(:status ,(string-to-number
                                                 (substring (plist-get request :path) 1))))
                       :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (dolist (status '("100" "101" "103"))
          (should (string-prefix-p
                   "HTTP/1.1 500 "
                   (raw-response conn (format "GET /%s HTTP/1.1\r\nHost: localhost\r\n\r\n"
                                              status)))))))))

(ert-deftest http-server-receives-chunked-body-in-pieces ()
  (with-server server (http-server-start
                       :on-request (lambda (request)
                                     `(:status OK :body ,(plist-get request :body)))
                       :log-level 'trace)
    (with-raw-connection conn server
      (process-send-string conn "POST / HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n")
      (should (equal (raw-received conn) ""))
      (process-send-string conn "5\r\nhello\r\n")
      (should (equal (raw-received conn) ""))
      (process-send-string conn "0\r\n\r\n")
      (should (string-suffix-p "\r\n\r\nhello" (raw-read-response conn))))))

;;; Persistent connections

(ert-deftest http-server-keeps-connection-alive ()
  (with-server server (http-server-start
                       :on-request (lambda (request)
                                     `(:status OK :body ,(plist-get request :path)))
                       :log-level 'trace)
    (with-raw-connection conn server
      (let ((first (raw-response conn "GET /first HTTP/1.1\r\nHost: localhost\r\n\r\n")))
        (should (string-suffix-p "\r\n\r\n/first" first))
        (should-not (raw-header first "Connection")))
      (should-not (raw-closed-p conn))
      (should (string-suffix-p "\r\n\r\n/second"
                               (raw-response conn "GET /second HTTP/1.1\r\nHost: localhost\r\n\r\n")))
      (should-not (raw-closed-p conn)))))

(ert-deftest http-server-numbers-requests-per-connection ()
  "Request IDs count from 1 on each connection."
  (let (ids)
    (with-server server (http-server-start
                         :on-request (lambda (request)
                                       (push (plist-get request :id) ids)
                                       '(:status OK))
                         :log-level 'trace)
      (with-raw-connection conn server
        (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"))
      (with-raw-connection conn server
        (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
    (should (equal (nreverse ids) '(1 2 1)))))

(ert-deftest http-server-keeps-connection-alive-for-async-handlers ()
  (with-server server (http-server-start
                       :on-request (lambda (request send-response)
                                     (run-at-time 0 nil send-response
                                                  `(:status OK :body ,(plist-get request :path))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (should (string-suffix-p "/first" (raw-response conn "GET /first HTTP/1.1\r\nHost: localhost\r\n\r\n")))
      (should (string-suffix-p "/second" (raw-response conn "GET /second HTTP/1.1\r\nHost: localhost\r\n\r\n")))
      (should-not (raw-closed-p conn)))))

(ert-deftest http-server-keeps-connection-alive-after-chunked-body ()
  (with-server server (http-server-start
                       :on-request (lambda (_request)
                                     `( :status OK
                                        :body ,(lambda (send-chunk)
                                                 (funcall send-chunk "a")
                                                 (funcall send-chunk "b" :last t))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (should (string-suffix-p "1\r\na\r\n1\r\nb\r\n0\r\n\r\n"
                               (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
      (should-not (raw-closed-p conn))
      (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"))))

(ert-deftest http-server-closes-connection-on-request-connection-close ()
  (with-server server (http-server-start :on-request (lambda (_request) '(:status OK))
                                         :log-level 'trace)
    (dolist (connection '("close" "keep-alive, Close"))
      (with-raw-connection conn server
        (let ((response (raw-response
                         conn (format "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: %s\r\n\r\n"
                                      connection))))
          (should (equal (raw-header response "Connection") '("close"))))
        (should (raw-closed-p conn))))))

(ert-deftest http-server-closes-connection-on-response-connection-close ()
  (dolist (name '(Connection connection))
    (with-server server (http-server-start
                         :on-request (lambda (_request)
                                       `(:status OK :headers ((,name . "close"))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (let ((response (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
          (should (equal (raw-header response "Connection") '("close"))))
        (should (raw-closed-p conn))))))

(ert-deftest http-server-closes-connection-after-invalid-request ()
  (with-server server (http-server-start :on-request (lambda (_request) '(:status OK))
                                         :log-level 'trace)
    (dolist (request '(;; Parsing fails
                       "GET / HTTP/1.1\r\nHost: localhost\r\nContent-Length: x\r\n\r\n"
                       ;; Structuring fails
                       "GET http://x/ HTTP/1.1\r\nHost: localhost\r\n\r\n"))
      (with-raw-connection conn server
        (let ((response (raw-response conn request)))
          (should (string-prefix-p "HTTP/1.1 400" response))
          (should (equal (raw-header response "Connection") '("close"))))
        (should (raw-closed-p conn))))))

(ert-deftest http-server-keeps-connection-alive-after-handler-error ()
  (with-server server (http-server-start :on-request (lambda (_request) (error "Boom"))
                                         :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (let ((response (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
          (should (string-prefix-p "HTTP/1.1 500" response))
          (should-not (raw-header response "Connection")))
        (should-not (raw-closed-p conn))
        (should (string-prefix-p "HTTP/1.1 500"
                                 (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))))))

(ert-deftest http-server-responds-after-quit-in-handler ()
  "A quit, e.g. from C-g, must not leave the client waiting forever."
  (with-server server (http-server-start :on-request (lambda (_request) (signal 'quit nil))
                                         :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (should (string-prefix-p "HTTP/1.1 500"
                                 (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
        (should (string-prefix-p "HTTP/1.1 500"
                                 (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))))))

(ert-deftest http-server-keeps-connection-alive-after-invalid-async-response ()
  "An error in SEND-RESPONSE inside of the request filter is handled once."
  (with-server server (http-server-start
                       :on-request (lambda (_request send-response)
                                     (funcall send-response '(:status 999)))
                       :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (let ((response (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")))
          (should (string-prefix-p "HTTP/1.1 500" response))
          (should-not (raw-header response "Connection")))
        (should-not (raw-closed-p conn))))))

(ert-deftest http-server-closes-connection-on-error-after-headers ()
  (with-server server (http-server-start
                       :on-request (lambda (_request)
                                     `( :status OK
                                        :body ,(lambda (send-chunk)
                                                 (funcall send-chunk "a")
                                                 (error "Boom"))))
                       :log-level 'trace)
    (with-request-errors-ignored
      (with-raw-connection conn server
        (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (should (raw-closed-p conn))
        ;; No error response must be injected into the chunked body
        (should (string-suffix-p "\r\n\r\n1\r\na\r\n"
                                 (with-current-buffer (process-buffer conn)
                                   (buffer-string))))))))

(ert-deftest http-server-stop-closes-connections ()
  (let (send-response)
    (with-server server (http-server-start
                         :on-request (lambda (request send)
                                       (if (equal (plist-get request :path) "/pending")
                                           (setq send-response send)
                                         (funcall send '(:status OK))))
                         :log-level 'trace)
      (with-server other-server (http-server-start :on-request (lambda (_request) '(:status OK))
                                                   :log-level 'trace)
        (with-raw-connection idle server
          (with-raw-connection pending server
            (with-raw-connection other other-server
              (raw-response idle "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
              (process-send-string pending "GET /pending HTTP/1.1\r\nHost: localhost\r\n\r\n")
              (wait-for send-response)
              (raw-response other "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
              (http-server-stop server)
              (should (raw-closed-p idle))
              (should (raw-closed-p pending))
              (should-not (raw-closed-p other)))))))))

(ert-deftest http-server-killing-log-buffer-closes-connections ()
  (with-server server (http-server-start :on-request (lambda (_request) '(:status OK)))
    (with-raw-connection conn server
      (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (let ((kill-buffer-query-functions nil))
        (kill-buffer (http-server-log-buffer server)))
      (should-not (process-live-p server))
      (should (raw-closed-p conn)))))

(ert-deftest http-server-logs-why-server-stopped ()
  (with-server server (http-server-start)
    (delete-process server)
    (with-current-buffer (http-server-log-buffer server)
      (should (string-search "Server stopped: deleted" (buffer-string))))))

(ert-deftest http-server-stop-kills-only-own-log-buffer ()
  (let ((server (http-server-start)))
    (http-server-stop server)
    (should-not (buffer-live-p (http-server-log-buffer server))))
  (with-temp-buffer
    (let ((log-buffer (current-buffer)))
      (http-server-stop (http-server-start :log-buffer log-buffer))
      (should (buffer-live-p log-buffer)))))

;;; Request order

(ert-deftest http-server-answers-pipelined-requests-in-order ()
  (with-server server (http-server-start
                       :on-request (lambda (request)
                                     `(:status OK :body ,(plist-get request :path)))
                       :log-level 'trace)
    (with-raw-connection conn server
      (process-send-string conn (concat "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n"
                                        "GET /b HTTP/1.1\r\nHost: localhost\r\n\r\n"))
      (should (string-suffix-p "\r\n\r\n/a" (raw-read-response conn)))
      (should (string-suffix-p "\r\n\r\n/b" (raw-read-response conn))))))

(ert-deftest http-server-defers-requests-until-response-is-finalized ()
  (let (send-a)
    (with-server server (http-server-start
                         :on-request (lambda (request send-response)
                                       (if (equal (plist-get request :path) "/a")
                                           (setq send-a send-response)
                                         (funcall send-response '(:status OK :body "/b"))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (process-send-string conn "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-a)
        (process-send-string conn "GET /b HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (should (equal (raw-received conn) ""))
        (funcall send-a '(:status OK :body "/a"))
        (should (string-suffix-p "\r\n\r\n/a" (raw-read-response conn)))
        (should (string-suffix-p "\r\n\r\n/b" (raw-read-response conn)))))))

(ert-deftest http-server-defers-invalid-requests-until-response-is-finalized ()
  (let (send-a)
    (with-server server (http-server-start
                         :on-request (lambda (_request send-response)
                                       (setq send-a send-response))
                         :log-level 'trace)
      (with-raw-connection conn server
        (process-send-string conn "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-a)
        (process-send-string conn "GARBAGE\r\n\r\n")
        (should (equal (raw-received conn) ""))
        (funcall send-a '(:status OK :body "/a"))
        (should (string-suffix-p "\r\n\r\n/a" (raw-read-response conn)))
        (let ((response (raw-read-response conn)))
          (should (string-prefix-p "HTTP/1.1 400" response))
          (should (equal (raw-header response "Connection") '("close"))))
        (should (raw-closed-p conn))))))

(ert-deftest http-server-defers-requests-during-chunked-response ()
  (let (send-chunk-a)
    (with-server server (http-server-start
                         :on-request (lambda (request)
                                       (if (equal (plist-get request :path) "/a")
                                           `( :status OK
                                              :body ,(lambda (send-chunk)
                                                       (funcall send-chunk "a")
                                                       (setq send-chunk-a send-chunk)))
                                         '(:status OK :body "/b")))
                         :log-level 'trace)
      (with-raw-connection conn server
        (process-send-string conn "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-chunk-a)
        (process-send-string conn "GET /b HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (should (string-suffix-p "\r\n\r\n1\r\na\r\n" (raw-received conn)))
        (funcall send-chunk-a "z" :last t)
        (should (string-suffix-p "1\r\na\r\n1\r\nz\r\n0\r\n\r\n" (raw-read-response conn)))
        (should (string-suffix-p "\r\n\r\n/b" (raw-read-response conn)))))))

;;; Avoiding cross-talk between requests via stale callbacks

(ert-deftest http-server-rejects-stale-send-response ()
  (let (send-a send-b)
    (with-server server (http-server-start
                         :on-request (lambda (request send-response)
                                       (if (equal (plist-get request :path) "/a")
                                           (progn
                                             (setq send-a send-response)
                                             (funcall send-response '(:status OK :body "/a")))
                                         (setq send-b send-response)))
                         :log-level 'trace)
      (with-raw-connection conn server
        (should (string-suffix-p "\r\n\r\n/a"
                                 (raw-response conn "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n")))
        (process-send-string conn "GET /b HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-b)
        (should (equal (cadr (should-error (funcall send-a '(:status OK :body "stale"))
                                           :type 'http-server-error))
                       "Cannot send-response to request 1 while handling request 2."))
        (should (equal (raw-received conn) ""))
        (funcall send-b '(:status OK :body "/b"))
        (should (string-suffix-p "\r\n\r\n/b" (raw-read-response conn)))))))

(ert-deftest http-server-rejects-stale-send-chunk ()
  (let (send-chunk-a send-b)
    (with-server server (http-server-start
                         :on-request (lambda (request send-response)
                                       (if (equal (plist-get request :path) "/a")
                                           (funcall send-response
                                                    `( :status OK
                                                       :body ,(lambda (send-chunk)
                                                                (setq send-chunk-a send-chunk)
                                                                (funcall send-chunk "a" :last t))))
                                         (setq send-b send-response)))
                         :log-level 'trace)
      (with-raw-connection conn server
        (should (string-suffix-p "1\r\na\r\n0\r\n\r\n"
                                 (raw-response conn "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n")))
        (process-send-string conn "GET /b HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-b)
        (should (string-prefix-p "Cannot send-chunk to request 1 while handling request 2."
                                 (cadr (should-error (funcall send-chunk-a "stale")
                                                     :type 'http-server-error))))
        (should (equal (raw-received conn) ""))
        (funcall send-b '(:status OK :body "/b"))
        (should (string-suffix-p "\r\n\r\n/b" (raw-read-response conn)))))))

(ert-deftest http-server-rejects-send-chunk-after-closing-connection ()
  (let (send-chunk)
    (with-server server (http-server-start
                         :on-request (lambda (_request)
                                       `( :status OK
                                          :headers ((Connection . "close"))
                                          :body ,(lambda (send)
                                                   (setq send-chunk send)
                                                   (funcall send "a" :last t))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (let ((err (should-error (funcall send-chunk "stale") :type 'http-server-error)))
          (should (eq (car err) 'http-server-error))
          (should (string-match-p "Pass :last t" (cadr err))))))))

;;; Client disconnection

(ert-deftest http-server-send-chunk-signals-client-disconnected ()
  (let (connection send-chunk)
    (with-server server (http-server-start
                         :on-request (lambda (request)
                                       (setq connection (plist-get request :connection))
                                       `( :status OK
                                          :body ,(lambda (send)
                                                   (funcall send "a")
                                                   (setq send-chunk send))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for send-chunk))
      (wait-for (not (process-live-p connection)))
      (should (string-match-p "\\`Client .*:[0-9]+ disconnected\\'"
                              (cadr (should-error (funcall send-chunk "b")
                                                  :type 'http-server-client-disconnected)))))))

;;; Aborted requests

(defun pending-request-server (&optional respond)
  "Start a server whose handler registers an abort function for each request.

Return a plist (:state STATE :server SERVER).  The handler pushes each
request onto the :requests entry of the plist STATE and each abort
reason onto its :aborts entry.  Then it calls RESPOND, if given, as
(funcall RESPOND REQUEST SEND-RESPONSE).  Otherwise, it never responds."
  (let ((state (list :requests nil :aborts nil)))
    (list :state state
          :server (http-server-start
                   :on-request (lambda (request send-response)
                                 (plist-put state :requests
                                            (cons request (plist-get state :requests)))
                                 (http-server-on-abort
                                  request
                                  (lambda (reason)
                                    (plist-put state :aborts
                                               (cons reason (plist-get state :aborts)))))
                                 (when respond (funcall respond request send-response)))
                   :log-level 'trace))))

(defmacro with-pending-request-server (state server respond &rest body)
  "Bind STATE and SERVER from `pending-request-server' with RESPOND for BODY."
  (declare (indent 3))
  (let ((result (gensym "result")))
    `(let* ((,result (pending-request-server ,respond))
            (,state (plist-get ,result :state)))
       (with-server ,server (plist-get ,result :server)
         ,@body))))

(ert-deftest http-server-on-abort-while-streaming ()
  "A client disconnect during a streaming response calls the abort function."
  (with-pending-request-server state server
                               (lambda (_request send-response)
                                 (funcall send-response
                                          `(:status OK :body ,(lambda (send) (funcall send "a")))))
    (with-raw-connection conn server
      (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (wait-for (plist-get state :requests))
      (delete-process conn)
      (wait-for (plist-get state :aborts))
      (should (equal (plist-get state :aborts) '(client))))))

(ert-deftest http-server-on-abort-after-server-stop ()
  "Stopping the server aborts pending requests with reason server."
  (with-pending-request-server state server nil
    (with-raw-connection conn server
      (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (wait-for (plist-get state :requests))
      (http-server-stop server)
      (should (equal (plist-get state :aborts) '(server))))))

(ert-deftest http-server-on-abort-calls-all-functions-in-order ()
  "A client disconnect before the handler responds calls all abort functions.

They run in order of registration, even if one of them fails."
  (let (registered calls)
    (with-server server (http-server-start
                         :on-request (lambda (request _send-response)
                                       (setq registered t)
                                       (http-server-on-abort
                                        request
                                        (lambda (reason) (push (list 'first reason) calls)))
                                       (http-server-on-abort
                                        request (lambda (_reason) (error "Boom")))
                                       (http-server-on-abort
                                        request
                                        (lambda (reason) (push (list 'third reason) calls))))
                         :log-level 'trace)
      (with-raw-connection conn server
        (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        (wait-for registered)
        (delete-process conn)
        (wait-for (length= calls 2))
        ;; A failing function does not keep the others from running
        (should (equal (nreverse calls) '((first client) (third client))))))))

(ert-deftest http-server-no-on-abort-after-finalized-response ()
  "Closing the connection after a complete response aborts nothing."
  (with-pending-request-server state server
                               (lambda (_request send-response) (funcall send-response '(:status OK)))
    (with-raw-connection conn server
      (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (let ((connection (plist-get (car (plist-get state :requests)) :connection)))
        (delete-process conn)
        (wait-for (not (process-live-p connection))))
      (should-not (plist-get state :aborts)))))

(ert-deftest http-server-on-abort-rejects-stale-request ()
  "Registering for an earlier request on a persistent connection fails."
  (with-pending-request-server state server
                               ;; Answer the first request and leave the second one pending
                               (lambda (request send-response)
                                 (when (equal (plist-get request :path) "/first")
                                   (funcall send-response '(:status OK))))
    (with-raw-connection conn server
      (raw-response conn "GET /first HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (process-send-string conn "GET /second HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (wait-for (length= (plist-get state :requests) 2))
      (let ((first (cadr (plist-get state :requests))))
        (should (string-match-p
                 "while handling request 2"
                 (cadr (should-error (http-server-on-abort first #'ignore)
                                     :type 'http-server-error))))))))

(ert-deftest http-server-on-abort-after-connection-closed ()
  "Registering on an already closed connection calls the function from a timer."
  (with-pending-request-server state server nil
    (with-raw-connection conn server
      (process-send-string conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (wait-for (plist-get state :requests)))
    (let ((request (car (plist-get state :requests)))
          (reasons nil))
      (wait-for (not (process-live-p (plist-get request :connection))))
      (http-server-on-abort request (lambda (reason) (push reason reasons)))
      (should-not reasons)
      (wait-for reasons)
      (should (equal reasons '(client))))))

;;; Security

(ert-deftest http-server-parse-header-with-invalid-byte-in-linear-time ()
  "A long header value ending in an invalid byte must not backtrack exponentially."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "GET / HTTP/1.1\r\nX: " (make-string 32 ?a) "\xff\r\n\r\n")
    (let* ((start (float-time))
           (result (http-server--parse-http-request)))
      (should (equal (car result) 'Bad-Request))
      (should (< (- (float-time) start) 0.5)))))

(ert-deftest http-server-parse-header-with-long-whitespace-in-linear-time ()
  "Long runs of whitespace in header values must not take quadratic time."
  (let ((spaces (make-string 100000 ?\s)))
    (pcase-dolist (`(,value . ,expected)
                   `((,(concat spaces "\x01") . nil)
                     (,(concat spaces "a" spaces "\x01") . nil)
                     (,spaces . "")
                     (,(concat "a" spaces "b" spaces) . ,(concat "a" spaces "b"))))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert "GET / HTTP/1.1\r\nX:" value "\r\n\r\n")
        (let* ((start (float-time))
               (result (http-server--parse-http-request)))
          (if expected
              (should (equal (plist-get result :headers) `(("X" . ,expected))))
            (should (equal (car result) 'Bad-Request)))
          (should (< (- (float-time) start) 0.5)))))))

(ert-deftest http-server-parse-header-values-surrounded-by-tabs ()
  "Optional whitespace around values includes tabs, see RFC 9110 §5.6.3."
  (with-temp-buffer
    (insert "GET / HTTP/1.1\r\nX:\t a \t\r\n\r\n")
    (should (equal (plist-get (http-server--parse-http-request) :headers)
                   '(("X" . "a"))))))

(ert-deftest http-server-parse-header-values-with-inner-whitespace ()
  (with-temp-buffer
    (insert "GET / HTTP/1.1\r\nX:   a \t b  \r\nY:\r\n\r\n")
    (should (equal (plist-get (http-server--parse-http-request) :headers)
                   '(("X" . "a \t b") ("Y" . ""))))))

(ert-deftest http-server-rejects-response-splitting ()
  (let ((responses
         '(("/value" . (:headers ((Location . "/x\r\nSet-Cookie: evil=1"))))
           ("/value-lf" . (:headers ((Location . "/x\nSet-Cookie: evil=1"))))
           ("/value-nul" . (:headers ((Location . "/x\0"))))
           ("/name" . (:headers (("X-A: b\r\nSet-Cookie: evil=1\r\nX-B" . "c"))))
           ("/name-symbol" . (:headers ((|X-A:b| . "c"))))
           ("/value-ctl" . (:headers ((Location . "/x\x01"))))
           ("/status" . (:status "200 OK\r\nSet-Cookie: evil=1"))
           ("/status-format" . (:status "OK")))))
    (with-server server (http-server-start
                         :on-request (lambda (request)
                                       (cdr (assoc (plist-get request :path) responses)))
                         :log-level 'trace)
      (with-request-errors-ignored
        (with-raw-connection conn server
          (dolist (path (mapcar #'car responses))
            (let ((response (raw-response
                             conn (format "GET %s HTTP/1.1\r\nHost: localhost\r\n\r\n" path))))
              (should (string-prefix-p "HTTP/1.1 500 " response))
              (should-not (string-match-p "evil" response)))))))))

(ert-deftest http-server-accepts-status-without-reason-phrase ()
  (with-server server (http-server-start
                       :on-request (lambda (_request) '(:status "299"))
                       :log-level 'trace)
    (with-raw-connection conn server
      (should (string-prefix-p "HTTP/1.1 299\r\n"
                               (raw-response conn "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))

(ert-deftest http-server-accepts-valid-headers-and-status ()
  (with-server server (http-server-start
                       :on-request (lambda (_request)
                                     '( :status "418 I'm a teapot"
                                        :headers ((X-Custom . "a b\tc") (Empty . ""))))
                       :log-level 'trace)
    (should (respond-with (plz-server 'get server "/")
                          :status 418
                          :headers '((X-Custom . "a b\tc"))))))

;; Binding to loopback only stops other machines but not DNS rebinding,
;; where a web page makes the browser send requests to the server under
;; an attacker's host name.

(ert-deftest http-server-binds-to-loopback-by-default ()
  (with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (should (equal (process-contact server :host) "127.0.0.1"))))

(ert-deftest http-server-requires-host-header ()
  (with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (with-raw-connection conn server
      (should (string-prefix-p "HTTP/1.1 400 "
                               (raw-response conn "GET / HTTP/1.1\r\n\r\n"))))))

(ert-deftest http-server-rejects-unknown-hosts ()
  (with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (dolist (host '("evil.example" "evil.example:80" "127.0.0.1.evil.example"
                    "localhost.evil.example" "localhost.." "evil-localhost" "1.2.3"
                    "[::1].evil.example" "[evil.example]" ""))
      (with-raw-connection conn server
        (should (string-prefix-p
                 "HTTP/1.1 421 "
                 (raw-response conn (format "GET / HTTP/1.1\r\nHost: %s\r\n\r\n" host))))
        (should (raw-closed-p conn))))))

;; DNS rebinding needs a DNS name, so the server can always accept IP
;; addresses and names that browsers resolve without DNS.
(ert-deftest http-server-accepts-rebinding-safe-hosts ()
  (with-server server (http-server-start :allowed-hosts '("app.example")
                                         :on-request (lambda (_) '(:status OK)))
    (dolist (host '("localhost" "localhost:" "LOCALHOST:8080" "app.localhost"
                    "a.b-c.Localhost:80" "my_app.localhost" "localhost."
                    "app.localhost.:80" "127.0.0.1" "127.0.0.1:1" "192.168.1.5"
                    "[::1]" "[::1]:80" "[FE80::1]" "[::ffff:192.168.1.5]"))
      (should (string-prefix-p "HTTP/1.1 200 " (host-response server host))))))

(ert-deftest http-server-allowed-hosts ()
  (with-server server (http-server-start :server-name "MyHost.lan"
                                         :allowed-hosts '("app.example")
                                         :on-request (lambda (_) '(:status OK)))
    (dolist (host '("myhost.lan" "APP.example:81"))
      (should (string-prefix-p "HTTP/1.1 200 " (host-response server host))))
    (should (string-prefix-p "HTTP/1.1 421 " (host-response server "other.example"))))
  (with-server server (http-server-start :allowed-hosts t
                                         :on-request (lambda (_) '(:status OK)))
    (should (string-prefix-p "HTTP/1.1 200 " (host-response server "anything")))))

(ert-deftest http-server-rejects-invalid-allowed-hosts ()
  (dolist (allowed-hosts '("app.example" (app.example) ("a" . "b")))
    (should-error (http-server-start :allowed-hosts allowed-hosts :log-buffer nil)
                  :type 'wrong-type-argument)))

;;; Server URL

(defun ipv6-available-p ()
  "Return non-nil if a server can listen on the IPv6 loopback address."
  (ignore-errors
    (delete-process (make-network-process :name "ipv6-probe" :server t
                                          :host "::1" :service t))
    t))

(ert-deftest http-server-url-names-a-reachable-host ()
  (pcase-dolist (`(,host . ,url-host) '(("127.0.0.1" . "127.0.0.1")
                                        (local . "127.0.0.1")
                                        ("0.0.0.0" . "127.0.0.1")
                                        ("localhost" . "localhost")))
    (with-server server (http-server-start :host host :log-buffer nil)
      (should (equal (http-server-url server)
                     (format "http://%s:%d/" url-host (process-contact server :service)))))))

(ert-deftest http-server-url-names-a-reachable-ipv6-host ()
  (skip-unless (ipv6-available-p))
  (dolist (host '("::" "::1"))
    (with-server server (http-server-start :host host :log-buffer nil)
      (should (equal (http-server-url server)
                     (format "http://[::1]:%d/" (process-contact server :service)))))))

(ert-deftest http-server-url-encodes-path ()
  (with-server server (http-server-start :log-buffer nil)
    (should (equal (http-server-url server "/a b/%41?x=é&y=1" :protocol "ws")
                   (format "ws://127.0.0.1:%d/a%%20b/%%41?x=%%C3%%A9&y=1"
                           (process-contact server :service))))
    (should (equal (http-server-url server "api")
                   (format "http://127.0.0.1:%d/api" (process-contact server :service))))))

(ert-deftest http-server-url-names-server-name ()
  (with-server server (http-server-start :host "0.0.0.0" :server-name "myhost.lan"
                                         :log-buffer nil)
    (should (equal (http-server-url server)
                   (format "http://myhost.lan:%d/" (process-contact server :service)))))
  (with-server server (http-server-start :server-name "::1" :log-buffer nil)
    (should (equal (http-server-url server)
                   (format "http://[::1]:%d/" (process-contact server :service))))))

;;; HEAD requests

(ert-deftest http-server-head-response-has-no-body ()
  (with-server server (http-server-start
                       :on-request
                       (lambda (request)
                         (pcase (plist-get request :path)
                           ("/string" '(:body "hello"))
                           ("/function" `(:body ,(lambda (send-chunk)
                                                   (funcall send-chunk "hello" :last t))))
                           (_ '(:status OK :body "next"))))
                       :log-level 'trace)
    (with-raw-connection conn server
      (dolist (path '("/string" "/function"))
        (process-send-string conn (format "HEAD %s HTTP/1.1\r\nHost: localhost\r\n\r\n" path))
        (let ((received (raw-received conn)))
          (should (string-prefix-p "HTTP/1.1 200 " received))
          (should (string-suffix-p "\r\n\r\n" received)))
        (with-current-buffer (process-buffer conn) (erase-buffer)))
      ;; The connection is still in sync
      (should (string-suffix-p "next"
                               (raw-response conn "GET /next HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))

(ert-deftest http-server-head-response-keeps-content-length ()
  (with-server server (http-server-start
                       :on-request (lambda (_request) '(:status OK :body "hello"))
                       :log-level 'trace)
    (with-raw-connection conn server
      (process-send-string conn "HEAD / HTTP/1.1\r\nHost: localhost\r\n\r\n")
      (let ((received (raw-received conn)))
        (should (equal (raw-header received "Content-Length") '("5")))
        (should (string-suffix-p "\r\n\r\n" received))))))

(provide 'http-server-tests)
;;; http-server-tests.el ends here
