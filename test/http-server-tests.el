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
(require 'http-server-test-helpers
         (expand-file-name "http-server-test-helpers"
                           (file-name-directory (macroexp-file-name))))

;;; Utilities

(cl-defun hst-plz-server (method server path &rest args &key (timeout 1) &allow-other-keys)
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

(cl-defun hst-respond-with (response &key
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

(cl-defun hst-respond-with-explain (response &key
                                             (status nil check-status)
                                             (headers nil check-headers)
                                             (body nil check-body))
  "Explainer for `hst-respond-with'.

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

(put 'hst-respond-with 'ert-explainer #'hst-respond-with-explain)

(defun hst-host-response (server host)
  "Return the response of SERVER to a GET request with Host header HOST."
  (hst-with-raw-connection conn server
    (hst-raw-response conn (format "GET / HTTP/1.1\r\nHost: %s\r\n\r\n" host))))

(defun hst-parse-request (&rest strings)
  "Parse the concatenation of STRINGS as a request like the server does."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (apply #'insert strings)
    (http-server--parse-http-request)))

(defmacro hst-should-finish-within (seconds &rest body)
  "Execute BODY, fail if it takes SECONDS or longer and return its value."
  (declare (indent 1) (debug (form body)))
  (let ((start (gensym "start")))
    `(let ((,start (float-time)))
       (prog1 (progn ,@body)
         (should (< (- (float-time) ,start) ,seconds))))))

;;; Request parsing

(ert-deftest http-server-parse-a-get-request ()
  "Parse a basic GET request."
  (should (equal (hst-parse-request "GET /some/path HTTP/1.1\r
Accept: text/elisp\r
\r
")
                 '( :method "GET"
                    :target "/some/path"
                    :headers (("Accept" . "text/elisp"))))))

(ert-deftest http-server-parse-a-post-request-with-body ()
  "Parse a POST request with body."
  (should (equal (hst-parse-request "POST /the/form HTTP/1.1\r
Content-Type: application/x-www-form-urlencoded\r
Content-Length: 27\r
\r
field1=value1&field2=value2")
                 '( :method "POST"
                    :target "/the/form"
                    :headers (("Content-Type" . "application/x-www-form-urlencoded")
                              ("Content-Length" . "27"))
                    :body "field1=value1&field2=value2"))))

(ert-deftest http-server-parse-a-post-request-with-empty-body ()
  "Parse a POST request with body."
  (should (equal (hst-parse-request "POST /the/form HTTP/1.1\r
Content-Length: 0\r
\r
")
                 '( :method "POST"
                    :target "/the/form"
                    :headers (("Content-Length" . "0"))
                    :body ""))))

(ert-deftest http-server-parse-a-request-with-newline-in-body ()
  "Parse a request with a newline character in the body."
  (should (equal (hst-parse-request "PATCH / HTTP/1.1\r
Content-Length: 3\r
\r
a
b")
                 '( :method "PATCH"
                    :target "/"
                    :headers (("Content-Length" . "3"))
                    :body "a\nb"))))

(ert-deftest http-server-parse-a-request-with-utf-8-body ()
  "Parse a request with multi-byte UTF-8 as raw bytes."
  (let ((parsed (hst-parse-request "POST /u HTTP/1.1\r
Content-Length: 5\r
\r
" (unibyte-string ?c ?a ?f #xc3 #xa9))))
    (should (equal (plist-get parsed :method) "POST"))
    (let ((body (plist-get parsed :body)))
      (should-not (multibyte-string-p body))
      (should (= (length body) 5))
      (should (equal (decode-coding-string body 'utf-8) "café")))))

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
  (should (equal (hst-parse-request "POST /upload HTTP/1.1\r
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
                 '( :method "POST"
                    :target "/upload"
                    ;; No Transfer-Encoding here
                    :headers (("Content-Type" . "text/markdown; charset=utf-8"))
                    :body "* a heading
with body text."))))

;;; Parsing incomplete request

(ert-deftest http-server-parse-every-prefix-of-a-chunked-request-as-incomplete ()
  "Parse a chunked request that might be cut off anywhere by the network."
  (let ((request "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5;ext\r\nhello\r\n0\r\n\r\n"))
    (dotimes (end (length request))
      (ert-info ((format "Prefix of length %d" end))
        (should (eq 'incomplete (hst-parse-request (substring request 0 end))))))
    (should (equal (hst-parse-request request)
                   '(:method "POST" :target "/" :headers () :body "hello")))))

(ert-deftest http-server-parse-a-request-with-incomplete-body ()
  "Parse a request with incomplete body."
  (should (eq 'incomplete (hst-parse-request "PUT / HTTP/1.1\r
Content-Length: 10\r
\r
four"))))

(ert-deftest http-server-parse-request-arriving-byte-by-byte-in-linear-time ()
  "Parsing must not start over for each received piece of a request."
  (let* ((chunks (apply #'concat (make-list 700 "1\r\nx\r\n")))
         (headers (apply #'concat (mapcar (lambda (i) (format "X-%d: value\r\n" i))
                                          (number-sequence 1 150))))
         (request (concat "POST / HTTP/1.1\r\n" headers
                          "Transfer-Encoding: chunked\r\n\r\n" chunks "0\r\n\r\n"))
         result)
    (hst-should-finish-within 0.5
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (dotimes (i (length request))
          (goto-char (point-max))
          (insert (aref request i))
          (setq result (http-server--parse-http-request))
          (unless (= (1+ i) (length request))
            (should (eq result 'incomplete))))))
    (should (equal (plist-get result :body) (make-string 700 ?x)))))

(ert-deftest http-server-parse-long-chunk-size-line-in-linear-time ()
  "A chunk size line arriving in pieces must not be rescanned on every call."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n")
    (hst-should-finish-within 0.5
      (dotimes (_ 40)
        (goto-char (point-max))
        (insert (make-string 1000 ?f))
        (should (eq (http-server--parse-http-request) 'incomplete))))))

(ert-deftest http-server-parse-chunk-with-long-extension-in-linear-time ()
  "A chunk whose extension and data arrive in pieces is parsed once."
  (let ((request (concat "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
                         "1000;" (make-string 40000 ?x) "\r\n"
                         (make-string #x1000 ?y) "\r\n0\r\n\r\n"))
        result)
    (hst-should-finish-within 0.5
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (cl-loop for i from 0 below (length request) by 10
                 do (goto-char (point-max))
                 (insert (substring request i (min (+ i 10) (length request))))
                 (setq result (http-server--parse-http-request)))))
    (should (equal (plist-get result :body) (make-string #x1000 ?y)))))

(ert-deftest http-server-parse-an-incomplete-request-line ()
  "Parse an incomplete request line."
  (should (eq 'incomplete (hst-parse-request "GET /some/path H"))))

(ert-deftest http-server-parse-an-incomplete-header-line ()
  "Parse an incomplete header line."
  (should (eq 'incomplete (hst-parse-request "GET /some/path HTTP/1.1\r
Authoriz"))))

;;; Parsing invalid requests

(ert-deftest http-server-parse-an-invalid-request-line ()
  "Parse an incomplete request line."
  (should (eq 'Bad-Request (car (hst-parse-request "GET /some/path HTXX/1.1\r
Accept: text/html\r
\r
")))))

(ert-deftest http-server-parse-lowercase-http-name-as-invalid ()
  ;; RFC 9112 §2.3
  (should (eq 'Bad-Request (car (hst-parse-request "GET / http/1.1\r\n\r\n")))))

(ert-deftest http-server-parse-an-invalid-header-line ()
  "Parse an invalid header line."
  (should (eq 'Bad-Request (car (hst-parse-request "PATCH / HTTP/1.1\r
Authorizationno-sep-bearer\r
\r
The update")))))

(ert-deftest http-server-parse-request-with-content-length-and-transfer-encoding ()
  "Parsing fails with Content-Length and Transfer-Encoding."
  (should (eq 'Bad-Request (car (hst-parse-request "PATCH / HTTP/1.1\r
Content-Length: 0\r
Transfer-Encoding: chunked\r
\r
")))))

(ert-deftest http-server-parse-request-with-multiple-content-lengths ()
  "Parsing fails with multiple Content-Length headers."
  (dolist (second-length '("5" "1"))
    (should (eq 'Bad-Request (car (hst-parse-request (format "PATCH / HTTP/1.1\r
Content-Length: 1\r
content-length: %s\r
\r
hello" second-length)))))))

(ert-deftest http-server-parse-request-with-multiple-transfer-encodings ()
  "Parsing fails with multiple Transfer-Encoding headers."
  (should (eq 'Bad-Request (car (hst-parse-request "PATCH / HTTP/1.1\r
Transfer-Encoding: chunked\r
Transfer-Encoding: chunked\r
\r
0\r
\r
")))))

(ert-deftest http-server-parse-transfer-encoding-chunk-too-long ()
  "Request with a TE chunk longer than announced."
  (should (eq 'Bad-Request (car (hst-parse-request "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
4\r
long text\r
0\r
\r
")))))

(ert-deftest http-server-parse-request-with-unknown-transfer-encoding ()
  "Request with unknown transfer encoding fails."
  (should (eq 'Not-Implemented (car (hst-parse-request "PATCH / HTTP/1.1\r
Transfer-Encoding: gzip, chunked\r
\r
0\r
\r
")))))

(ert-deftest http-server-parse-transfer-encoding-chunked-trailers ()
  "Request with TE trailers fails."
  (should (eq 'Not-Implemented (car (hst-parse-request "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
4\r
text\r
0\r
Content-Type: text/html
\r
")))))

(ert-deftest http-server-parse-transfer-encoding-invalid-chunk-size ()
  "Request with an invalid chunk size line."
  (should (eq 'Bad-Request (car (hst-parse-request "POST / HTTP/1.1\r
Transfer-Encoding: chunked\r
\r
xyz\r
")))))

(ert-deftest http-server-parse-transfer-encoding-chunk-extensions ()
  "Chunk extensions as defined in RFC 9112 are accepted and ignored."
  (dolist (ext '(";a" " ; a" ";a=b" " ;\ta\t=\tb" ";a=\"\"" ";a=\"x;y \\\" \\\\\""
                 ";a;b=c;d=\"e\""))
    (ert-info ((format "Extension %S" ext))
      (should (equal (hst-parse-request "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
                                        "5" ext "\r\nhello\r\n0" ext "\r\n\r\n")
                     '(:method "POST" :target "/" :headers () :body "hello"))))))

(ert-deftest http-server-parse-transfer-encoding-chunk-size-with-garbage ()
  "Anything but a chunk extension after the chunk size is rejected."
  (dolist (ext '("x" " 5" " " "\t" "\r" ";a\rb" ";a\nb" "\n"))
    (ert-info ((format "Extension %S" ext))
      (should (eq 'Bad-Request
                  (car (hst-parse-request "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
                                          "5" ext "\r\nhello\r\n0\r\n\r\n")))))))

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

(ert-deftest http-server-decode-query-with-many-escapes-in-linear-time ()
  "Many percent-escapes in a single field must not take quadratic time."
  (let ((query (concat "a=" (apply #'concat (make-list 40000 "%4a")))))
    (should (equal (hst-should-finish-within 0.5
                     (http-server-decode-query query))
                   `(("a" . ,(make-string 40000 ?J)))))))

;;; On-the-network HTTP interactions

(ert-deftest http-server-rejects-unsupported-http-version ()
  (hst-with-server server (hst-start
                           :on-request (lambda (request) `(:status OK)))
    (hst-with-raw-connection conn server
      (let ((response (hst-raw-response conn "GET / HTTP/1.0\r\nHost: localhost\r\n\r\n")))
        (should (= (hst-raw-status response) 505))))))

(ert-deftest http-server-rejects-invalid-content-length ()
  (hst-with-server server (hst-start)
    (should (hst-respond-with (hst-plz-server 'post server "/"
                                              :headers '((Content-Length . "-1"))
                                              :body "test")
                              :status 400))))

(ert-deftest http-server-rejects-unsupported-methods ()
  "RFC 9110 §9.1: Unknown methods get 501, including TRACE and CONNECT by default."
  (dolist (method '(trace connect unknown))
    (hst-with-server server (hst-start :on-request (lambda (_r) '(:status OK)))
      (should (hst-respond-with (hst-plz-server method server "/")
                                :status 501)))))

(ert-deftest http-server-rejects-unsupported-request-targets ()
  (dolist (path '("*" "no/slash/first" "/€"))
    (hst-with-server server (hst-start)
      (should (hst-respond-with (hst-plz-server 'get server path) :status 400)))))

(ert-deftest http-server-accepts-extra-methods ()
  (hst-with-server server (hst-start)
    (should (hst-respond-with (hst-plz-server 'extra server "/")
                              :status 501)))
  (hst-with-server server (hst-start :on-request (lambda (_r) '(:status OK))
                                     :extra-methods '(EXTRA))
    (should (hst-respond-with (hst-plz-server 'extra server "/")
                              :status 200))))

(ert-deftest http-server-not-found-without-request-handler ()
  (hst-with-server server (hst-start)
    (should (hst-respond-with (hst-plz-server 'get server "/") :status 404))))

(ert-deftest http-server-status-defaults-to-ok ()
  (hst-with-server server (hst-start :on-request (lambda (_r) '(:body "yes")))
    (should (hst-respond-with (hst-plz-server 'get server "/") :status 200))))

(ert-deftest http-server-nil-response-is-not-found ()
  (hst-with-server server (hst-start :on-request #'ignore)
    (should (hst-respond-with (hst-plz-server 'get server "/") :status 404))))

(ert-deftest http-server-sends-numerical-status ()
  (hst-with-server server (hst-start :on-request
                                     (lambda (_r)
                                       '(:status 201)))
    (should (hst-respond-with (hst-plz-server 'get server "/") :status 201))))

(ert-deftest http-server-sends-string-status ()
  (hst-with-server server (hst-start :on-request
                                     (lambda (_r)
                                       '(:status "418 I'm a teapot")))
    (should (hst-respond-with (hst-plz-server 'get server "/") :status 418))))

(ert-deftest http-server-sends-status-headers-and-body ()
  (hst-with-server server (hst-start :on-request (lambda (_request)
                                                   '( :status Created
                                                      :headers ((Location . "http://server/item"))
                                                      :body "some\ntext")))
    (should (hst-respond-with (hst-plz-server 'get server "/")
                              :status 201
                              :headers '((Location . "http://server/item")
                                         (Content-Length . "9"))
                              :body "some\ntext"))))

(ert-deftest http-server-passes-request-to-handler ()
  "Check that the server passes request to the :on-request handler."
  (let (request)
    (hst-with-server server (hst-start :on-request (lambda (r) (setq request r) nil))
      (hst-plz-server 'post server "/pa%2Fth?name=Em%26cs"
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
                            (http-server-request-handler
                             (lambda (request _send-response)
                               (http-server-decode-path (plist-get request :path)))
                             :async t)))
    (hst-with-server server (hst-start :on-request on-request)
      (hst-with-raw-connection conn server
        (should (= (hst-raw-status (hst-raw-get conn "/%FF")) 400))))))

(ert-deftest http-server-accepts-extra-headers ()
  "Check that the server passes extra headers to the :on-request handler."
  (let (request)
    (hst-with-server server (hst-start :on-request
                                       (lambda (r)
                                         (setq request r)
                                         '(:status OK))
                                       :extra-headers '(X-Emacs-Header))
      (should (hst-respond-with (hst-plz-server 'get server "/" :headers '(("X-Emacs-Header" . "1.0")))
                                :status 200))
      (should (equal (alist-get 'X-Emacs-Header (plist-get request :headers)) "1.0")))))

(ert-deftest http-server-extra-headers-override-known-headers ()
  "The spelling in :extra-headers replaces the one in `http-server-headers'."
  (let (request)
    (hst-with-server server (hst-start :on-request
                                       (lambda (r)
                                         (setq request r)
                                         '(:headers ((Etag . "1"))))
                                       :extra-headers '(Etag))
      (hst-with-raw-connection conn server
        (let ((response (hst-raw-response conn (hst-raw-request "GET" "/" "ETag: 2"))))
          (should (string-search "\r\nEtag: 1\r\n" response))
          (should (equal (alist-get 'Etag (plist-get request :headers)) "2")))))))

(ert-deftest http-server-rejects-clashing-extra-headers ()
  "Signal an error for respelled reserved headers and ambiguous extra headers."
  (dolist (extra-headers '((HOST) (Sec-Websocket-Key) (X-Custom x-custom)))
    (should-error (hst-start :extra-headers extra-headers) :type 'wrong-type-argument)))

(ert-deftest http-server-unknown-headers-ignored-by-default ()
  "Check that unknown headers are silently dropped by default."
  (let (request)
    (hst-with-server server (hst-start :on-request
                                       (lambda (r)
                                         (setq request r)
                                         '(:status OK)))
      (should (hst-respond-with (hst-plz-server 'get server "/" :headers '(("X-Custom" . "value")))
                                :status 200))
      (should-not (alist-get 'X-Custom (plist-get request :headers))))))

(ert-deftest http-server-unknown-header-function-identity ()
  "Check that :unknown-header-function #'identity keeps unknown headers as strings."
  (let (request)
    (hst-with-server server (hst-start :on-request
                                       (lambda (r)
                                         (setq request r)
                                         '(:status OK))
                                       :unknown-header-function #'identity)
      (should (hst-respond-with (hst-plz-server 'get server "/"
                                                :headers '(("X-Custom-Header" . "yes")))
                                :status 200))
      (should (equal (assoc "X-Custom-Header" (plist-get request :headers))
                     '("X-Custom-Header" . "yes"))))))

(ert-deftest http-server-responds-to-errors-in-unknown-header-function ()
  "An error in :unknown-header-function gets an error response and closes."
  (pcase-dolist (`(,error-symbol . ,status) '((error . 500) (http-server-bad-request . 400)))
    (hst-with-server server (hst-start
                             :on-request (lambda (_) '(:status OK))
                             :unknown-header-function
                             (lambda (_name) (signal error-symbol '("Oops"))))
      (hst-with-raw-connection conn server
        (should (= (hst-raw-status (hst-raw-response
                                    conn (hst-raw-request "GET" "/" "X-Custom: 1")))
                   status))
        (should (hst-raw-closed-p conn))))))

(ert-deftest http-server-sends-async-body ()
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (_request)
                             (list :status 'OK
                                   :headers '((Content-Type . "text/plain"))
                                   :body
                                   (lambda (send-chunk)
                                     (funcall send-chunk "hello world, with a long-ish\n")
                                     (funcall send-chunk "message to test hex chunk length" :last t)))))
    (should (hst-respond-with (hst-plz-server 'get server "/")
                              :body "hello world, with a long-ish\nmessage to test hex chunk length"))))

(ert-deftest http-server-empty-chunk-sends-nothing ()
  "An empty chunk is skipped instead of ending the response early."
  (hst-with-server server (hst-start
                           :on-request (lambda (_request)
                                         `( :status OK
                                            :body ,(lambda (send-chunk)
                                                     (funcall send-chunk "a")
                                                     (funcall send-chunk "")
                                                     (funcall send-chunk "b")
                                                     (funcall send-chunk "" :last t)))))
    (hst-with-raw-connection conn server
      (should (equal (hst-raw-body (hst-raw-get conn "/")) "1\r\na\r\n1\r\nb\r\n0\r\n\r\n")))))

(ert-deftest http-server-encodes-multibyte-bodies-as-utf-8 ()
  "Multibyte bodies and chunks are sent as UTF-8, keeping raw bytes as they are."
  (let ((text (with-temp-buffer (insert "Héllo") (buffer-string)))
        ;; Mixing in UTF-8 bytes makes them eight-bit raw-byte characters
        (mixed (concat "é" (encode-coding-string "ü" 'utf-8) (unibyte-string #xff))))
    (hst-with-server server (hst-start
                             :on-request
                             (lambda (request)
                               (pcase (plist-get request :path)
                                 ("/text" `(:status OK :body ,text))
                                 ("/mixed" `(:status OK :body ,mixed))
                                 ("/chunk" `(:status OK
                                                     :body ,(lambda (send-chunk)
                                                              (funcall send-chunk text :last t)))))))
      (hst-with-raw-connection conn server
        (let ((response (hst-raw-get conn "/text")))
          (should (equal (hst-raw-header response "Content-Length") '("6")))
          (should (equal (hst-raw-body response) "H\303\251llo")))
        (should (equal (hst-raw-body (hst-raw-get conn "/mixed")) "\303\251\303\274\377"))
        (should (equal (hst-raw-body (hst-raw-get conn "/chunk")) "6\r\nH\303\251llo\r\n0\r\n\r\n"))))))

(ert-deftest http-server-async-response-handler-with-async-body ()
  (hst-with-server server (hst-start
                           :kill-log-buffer nil
                           :on-request
                           (http-server-request-handler
                            (lambda (_request send-response)
                              (funcall send-response
                                       `( :status Not-Acceptable
                                          :body
                                          ,(lambda (send-chunk)
                                             (funcall send-chunk "body async or not?" :last t)))))
                            :async t))
    (should (hst-respond-with (hst-plz-server 'put server "/")
                              :status 406
                              :body "body async or not?"))))

(ert-deftest http-server-no-body-has-content-length-0 ()
  (hst-with-server server (hst-start
                           :kill-log-buffer nil
                           :on-request
                           (http-server-request-handler
                            (lambda (_request send-response)
                              (funcall send-response `(:status OK)))
                            :async t))
    (should (hst-respond-with (hst-plz-server 'get server "/")
                              :status 200
                              :headers '((Content-Length . "0"))))))

(ert-deftest http-server-omits-content-length-where-forbidden ()
  ;; RFC 9110 §8.6
  (hst-with-server server (hst-start
                           :on-request (lambda (request)
                                         `(:status ,(string-to-number
                                                     (substring (plist-get request :path) 1)))))
    (hst-with-raw-connection conn server
      (dolist (status '(204 304))
        (let ((response (hst-raw-get conn (format "/%d" status))))
          (should (= (hst-raw-status response) status))
          (should-not (hst-raw-header response "Content-Length"))))
      ;; Other responses without a body still announce the empty body
      (should (equal (hst-raw-header (hst-raw-get conn "/200")
                                     "Content-Length")
                     '("0"))))))

(ert-deftest http-server-rejects-bodies-where-forbidden ()
  ;; RFC 9112 §6.3: 1xx, 204 and 304 responses end after the header section
  ;; RFC 9110 §15.3.6: 205 responses have no content
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (request)
                             (pcase (plist-get request :path)
                               ("/none" '(:status No-Content))
                               ("/string" '(:status No-Content :body "x"))
                               ("/reset" '(:status Reset-Content))
                               ("/reset-string" '(:status Reset-Content :body "x"))
                               ("/function" `(:status Not-Modified
                                                      :body ,(lambda (send-chunk)
                                                               (funcall send-chunk "x" :last t)))))))
    (hst-with-raw-connection conn server
      (should (= (hst-raw-status (hst-raw-get conn "/none")) 204))
      (let ((response (hst-raw-get conn "/reset")))
        (should (= (hst-raw-status response) 205))
        (should (equal (hst-raw-header response "Content-Length") '("0"))))
      ;; Any body is an error, even an empty one
      (dolist (path '("/string" "/function" "/reset-string"))
        (should (= (hst-raw-status (hst-raw-get conn path)) 500))))))

(ert-deftest http-server-rejects-unsupported-body-types ()
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (request)
                             (pcase (plist-get request :path)
                               ("/list" '(:body ("x")))
                               ("/undefined-function" '(:body hst-undefined-function)))))
    (hst-with-raw-connection conn server
      (dolist (path '("/list" "/undefined-function"))
        (should (= (hst-raw-status (hst-raw-get conn path)) 500))))))

(ert-deftest http-server-rejects-framing-headers ()
  "The server frames the body, so handler framing headers would conflict."
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (request)
                             (pcase (plist-get request :path)
                               ("/content-length" '(:headers ((Content-Length . "1")) :body "x"))
                               ("/transfer-encoding" '(:headers ((Transfer-Encoding . "chunked")))))))
    (hst-with-raw-connection conn server
      (dolist (path '("/content-length" "/transfer-encoding"))
        (should (= (hst-raw-status (hst-raw-get conn path)) 500))))))

(ert-deftest http-server-response-header-names ()
  "Like in requests, strings naming known headers become canonical symbols."
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (request)
                             (pcase (plist-get request :path)
                               ("/lowercase" '(:headers ((date . "Thu, 01 Jan 1970 00:00:00 GMT"))))
                               ("/known-string" '(:headers (("date" . "Thu, 01 Jan 1970 00:00:00 GMT"))))
                               ("/framing-string" '(:headers (("content-length" . "1")) :body "x"))
                               ("/unknown-symbol" '(:headers ((X-Custom . "1"))))
                               ("/unknown-string" '(:headers (("X-Custom" . "1")))))))
    (hst-with-raw-connection conn server
      (dolist (path '("/lowercase" "/framing-string" "/unknown-symbol"))
        (should (= (hst-raw-status (hst-raw-get conn path)) 500)))
      ;; Replaces the automatic Date header and uses the canonical spelling
      (let ((response (hst-raw-get conn "/known-string")))
        (should (equal (hst-raw-header response "Date") '("Thu, 01 Jan 1970 00:00:00 GMT")))
        (should (string-search "\r\nDate: " response)))
      (should (equal (hst-raw-header (hst-raw-get conn "/unknown-string") "X-Custom") '("1")))))
  (hst-with-server server (hst-start :on-request (lambda (_request) '(:headers ((X-Custom . "1"))))
                                     :extra-headers '(X-Custom))
    (hst-with-raw-connection conn server
      (should (equal (hst-raw-header (hst-raw-get conn "/") "X-Custom") '("1"))))))

(ert-deftest http-server-keeps-handler-date ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request) '(:headers ((Date . "Thu, 01 Jan 1970 00:00:00 GMT")))))
    (hst-with-raw-connection conn server
      (should (equal (hst-raw-header (hst-raw-get conn "/")
                                     "Date")
                     '("Thu, 01 Jan 1970 00:00:00 GMT"))))))

(ert-deftest http-server-upgrade-handler-declines ()
  "A declined upgrade is handled like a normal request."
  (pcase-dolist (`(,on-request . ,status)
                 `((,(lambda (_request) '(:status OK)) . 200)
                   (nil . 404)))
    (hst-with-server server
        (hst-start :on-upgrade (lambda (&rest _) 'decline)
                   :on-request on-request)
      (hst-with-raw-connection conn server
        (should (= (hst-raw-status
                    (hst-raw-response conn (hst-raw-request "GET" "/" "Upgrade: h2c")))
                   status))))))

(ert-deftest http-server-rejects-interim-responses ()
  "A 1xx response would end the exchange before the final response."
  (hst-with-server server (hst-start
                           :on-request (lambda (request)
                                         `(:status ,(string-to-number
                                                     (substring (plist-get request :path) 1)))))
    (hst-with-raw-connection conn server
      (dolist (status '(100 101 103))
        (should (= (hst-raw-status (hst-raw-get conn (format "/%d" status))) 500))))))

(ert-deftest http-server-receives-chunked-body-in-pieces ()
  (hst-with-server server (hst-start
                           :on-request (lambda (request)
                                         `(:status OK :body ,(plist-get request :body))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "POST" "/" "Transfer-Encoding: chunked"))
      (should (equal (hst-raw-received conn) ""))
      (process-send-string conn "5\r\nhello\r\n")
      (should (equal (hst-raw-received conn) ""))
      (process-send-string conn "0\r\n\r\n")
      (should (equal (hst-raw-body (hst-raw-read-response conn)) "hello")))))

;;; Persistent connections

(ert-deftest http-server-keeps-connection-alive ()
  (hst-with-server server (hst-start
                           :on-request (lambda (request)
                                         `(:status OK :body ,(plist-get request :path))))
    (hst-with-raw-connection conn server
      (let ((first (hst-raw-get conn "/first")))
        (should (equal (hst-raw-body first) "/first"))
        (should-not (hst-raw-header first "Connection")))
      (should (equal (hst-raw-body (hst-raw-get conn "/second")) "/second")))))

(ert-deftest http-server-numbers-requests-per-connection ()
  "Request IDs count from 1 on each connection."
  (let (ids)
    (hst-with-server server (hst-start
                             :on-request (lambda (request)
                                           (push (plist-get request :id) ids)
                                           '(:status OK)))
      (hst-with-raw-connection conn server
        (hst-raw-get conn "/")
        (hst-raw-get conn "/"))
      (hst-with-raw-connection conn server
        (hst-raw-get conn "/")))
    (should (equal (nreverse ids) '(1 2 1)))))

(ert-deftest http-server-keeps-connection-alive-for-async-handlers ()
  (hst-with-server server (hst-start
                           :on-request (http-server-request-handler
                                        (lambda (request send-response)
                                          (run-at-time 0 nil send-response
                                                       `(:status OK :body ,(plist-get request :path))))
                                        :async t))
    (hst-with-raw-connection conn server
      (should (equal (hst-raw-body (hst-raw-get conn "/first")) "/first"))
      (should (equal (hst-raw-body (hst-raw-get conn "/second")) "/second")))))

(ert-deftest http-server-keeps-connection-alive-after-chunked-body ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request)
                                         `( :status OK
                                            :body ,(lambda (send-chunk)
                                                     (funcall send-chunk "a")
                                                     (funcall send-chunk "b" :last t)))))
    (hst-with-raw-connection conn server
      (should (equal (hst-raw-body (hst-raw-get conn "/")) "1\r\na\r\n1\r\nb\r\n0\r\n\r\n"))
      (hst-raw-get conn "/"))))

(ert-deftest http-server-closes-connection-on-request-connection-close ()
  (hst-with-server server (hst-start :on-request (lambda (_request) '(:status OK)))
    (dolist (connection '("close" "keep-alive, Close"))
      (hst-with-raw-connection conn server
        (let ((response (hst-raw-response
                         conn (hst-raw-request "GET" "/" (concat "Connection: " connection)))))
          (should (equal (hst-raw-header response "Connection") '("close"))))
        (should (hst-raw-closed-p conn))))))

(ert-deftest http-server-closes-connection-on-response-connection-close ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request)
                                         '(:status OK :headers ((Connection . "close")))))
    (hst-with-raw-connection conn server
      (let ((response (hst-raw-get conn "/")))
        (should (equal (hst-raw-header response "Connection") '("close"))))
      (should (hst-raw-closed-p conn)))))

(ert-deftest http-server-drops-keep-alive-when-closing-connection ()
  (let (headers)
    (hst-with-server server (hst-start :on-request (lambda (_request) `(:headers ,headers)))
      (pcase-dolist (`(,values ,expected)
                     '((("keep-alive") "close")
                       (("Keep-Alive, X-Option") "close, X-Option")
                       (("keep-alive" "X-Option, close") "close, X-Option")))
        (ert-info ((format "Connection %S" values))
          (setq headers (mapcar (lambda (value) (cons 'Connection value)) values))
          (hst-with-raw-connection conn server
            (let ((response (hst-raw-response
                             conn (hst-raw-request "GET" "/" "Connection: close"))))
              (should (equal (hst-raw-header response "Connection") (list expected))))
            (should (hst-raw-closed-p conn))))))))

(ert-deftest http-server-closes-connection-after-invalid-request ()
  (hst-with-server server (hst-start :on-request (lambda (_request) '(:status OK)))
    (dolist (request (list
                      ;; Parsing fails
                      (hst-raw-request "GET" "/" "Content-Length: x")
                      ;; Structuring fails
                      (hst-raw-request "GET" "http://x/")))
      (hst-with-raw-connection conn server
        (let ((response (hst-raw-response conn request)))
          (should (= (hst-raw-status response) 400))
          (should (equal (hst-raw-header response "Connection") '("close"))))
        (should (hst-raw-closed-p conn))))))

(ert-deftest http-server-keeps-connection-alive-after-handler-error ()
  (hst-with-server server (hst-start :on-request (lambda (_request) (error "Boom")))
    (hst-with-raw-connection conn server
      (let ((response (hst-raw-get conn "/")))
        (should (= (hst-raw-status response) 500))
        (should-not (hst-raw-header response "Connection")))
      (should (= (hst-raw-status (hst-raw-get conn "/")) 500)))))

(ert-deftest http-server-handler-errors-enter-debugger ()
  "Handler errors stay debuggable even though they do not leave the filter."
  (let (debugger-args)
    (hst-with-server server (hst-start :on-request (lambda (_request) (error "Boom")))
      (hst-with-raw-connection conn server
        (let ((debug-on-error t)
              (debugger (lambda (&rest args) (setq debugger-args args))))
          (should (= (hst-raw-status (hst-raw-get conn "/")) 500)))
        (should (equal debugger-args '(error (error "Boom"))))))))

(ert-deftest http-server-logs-backtrace-of-handler-error ()
  (dolist (case '((debug . t) (info . nil)))
    (hst-with-server server (hst-start :on-request (lambda (_request) (error "Boom"))
                                       :log-level (car case))
      (hst-with-raw-connection conn server
        (hst-raw-get conn "/")
        (with-current-buffer (http-server-log-buffer server)
          (should (string-search "| Boom" (buffer-string)))
          (should (eq (and (string-search "error(\"Boom\")" (buffer-string)) t)
                      (cdr case))))))))

(ert-deftest http-server-responds-after-quit-in-handler ()
  "A quit, e.g. from C-g, must not leave the client waiting forever."
  (let ((process-request (symbol-function 'http-server--process-request)))
    ;; Quits propagate out of the process filter, which would exit batch Emacs
    (cl-letf (((symbol-function 'http-server--process-request)
               (lambda (proc)
                 (condition-case nil
                     (funcall process-request proc)
                   (quit nil)))))
      (hst-with-server server (hst-start :on-request (lambda (_request) (signal 'quit nil)))
        (hst-with-raw-connection conn server
          (should (= (hst-raw-status (hst-raw-get conn "/")) 500))
          ;; The connection is still usable
          (should (= (hst-raw-status (hst-raw-get conn "/")) 500)))))))

(ert-deftest http-server-keeps-connection-alive-after-invalid-async-response ()
  "An invalid response gets a 500 and leaves the connection usable."
  (hst-with-server server (hst-start
                           :on-request (http-server-request-handler
                                        (lambda (_request send-response)
                                          (funcall send-response '(:status 999)))
                                        :async t))
    (hst-with-raw-connection conn server
      (let ((response (hst-raw-get conn "/")))
        (should (= (hst-raw-status response) 500))
        (should-not (hst-raw-header response "Connection")))
      (should (= (hst-raw-status (hst-raw-get conn "/")) 500)))))

(ert-deftest http-server-closes-connection-on-error-after-headers ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request)
                                         `( :status OK
                                            :body ,(lambda (send-chunk)
                                                     (funcall send-chunk "a")
                                                     (error "Boom")))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "GET" "/"))
      (should (hst-raw-closed-p conn))
      ;; No error response must be injected into the chunked body
      (should (equal (hst-raw-body (hst-raw-received conn 0)) "1\r\na\r\n")))))

(ert-deftest http-server-stop-closes-connections ()
  (let (send-response)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send)
                                            (if (equal (plist-get request :path) "/pending")
                                                (setq send-response send)
                                              (funcall send '(:status OK))))
                                          :async t))
      (hst-with-server other-server (hst-start :on-request (lambda (_request) '(:status OK)))
        (hst-with-raw-connection idle server
          (hst-with-raw-connection pending server
            (hst-with-raw-connection other other-server
              (hst-raw-get idle "/")
              (process-send-string pending (hst-raw-request "GET" "/pending"))
              (hst-wait-for send-response)
              (hst-raw-get other "/")
              (http-server-stop server)
              (should (hst-raw-closed-p idle))
              (should (hst-raw-closed-p pending))
              ;; Connections to other servers stay open
              (should (= (hst-raw-status (hst-raw-get other "/")) 200)))))))))

(ert-deftest http-server-killing-log-buffer-closes-connections ()
  (hst-with-server server (http-server-start :on-request (lambda (_request) '(:status OK)))
    (hst-with-raw-connection conn server
      (hst-raw-get conn "/")
      (let ((kill-buffer-query-functions nil))
        (kill-buffer (http-server-log-buffer server)))
      (should-not (process-live-p server))
      (should (hst-raw-closed-p conn)))))

(ert-deftest http-server-logs-why-server-stopped ()
  (hst-with-server server (http-server-start)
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

(ert-deftest http-server-keeps-connection-alive-after-second-send-response ()
  "A handler error after the response does not drop pipelined requests."
  (let (handler-error)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send-response)
                                            (let ((path (plist-get request :path)))
                                              (funcall send-response `(:status OK :body ,path))
                                              (when (equal path "/a")
                                                ;; Record the error but let it leave the handler
                                                (handler-bind
                                                    ((error (lambda (err) (setq handler-error err))))
                                                  (funcall send-response
                                                           '(:status OK :body "twice"))))))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (concat (hst-raw-request "GET" "/a")
                                          (hst-raw-request "GET" "/b")))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/a"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))
        (should (equal handler-error
                       '(http-server-error "Cannot send-response to request 1 twice.")))))))

(ert-deftest http-server-handler-error-does-not-abort-next-request ()
  "An error in a handler that already responded leaves the next request alone."
  (let (send-b)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send-response)
                                            (if (equal (plist-get request :path) "/b")
                                                (setq send-b send-response)
                                              (funcall send-response '(:status OK :body "/a"))
                                              ;; Handle /b while the handler of /a is still running
                                              (hst-wait-for send-b)
                                              (error "Boom")))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (concat (hst-raw-request "GET" "/a")
                                          (hst-raw-request "GET" "/b")))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/a"))
        (hst-wait-for send-b)
        (should (equal (hst-raw-received conn) ""))
        (funcall send-b '(:status OK :body "/b"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))))))

;;; Request order

(ert-deftest http-server-answers-pipelined-requests-in-order ()
  (hst-with-server server (hst-start
                           :on-request (lambda (request)
                                         `(:status OK :body ,(plist-get request :path))))
    (hst-with-raw-connection conn server
      (process-send-string conn (concat (hst-raw-request "GET" "/a")
                                        (hst-raw-request "GET" "/b")))
      (should (equal (hst-raw-body (hst-raw-read-response conn)) "/a"))
      (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b")))))

(ert-deftest http-server-defers-requests-until-response-is-finalized ()
  (let (send-a)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send-response)
                                            (if (equal (plist-get request :path) "/a")
                                                (setq send-a send-response)
                                              (funcall send-response '(:status OK :body "/b"))))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/a"))
        (hst-wait-for send-a)
        (process-send-string conn (hst-raw-request "GET" "/b"))
        (should (equal (hst-raw-received conn) ""))
        (funcall send-a '(:status OK :body "/a"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/a"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))))))

(ert-deftest http-server-defers-invalid-requests-until-response-is-finalized ()
  (let (send-a)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (_request send-response)
                                            (setq send-a send-response))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/a"))
        (hst-wait-for send-a)
        (process-send-string conn "GARBAGE\r\n\r\n")
        (should (equal (hst-raw-received conn) ""))
        (funcall send-a '(:status OK :body "/a"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/a"))
        (let ((response (hst-raw-read-response conn)))
          (should (= (hst-raw-status response) 400))
          (should (equal (hst-raw-header response "Connection") '("close"))))
        (should (hst-raw-closed-p conn))))))

(ert-deftest http-server-defers-requests-during-chunked-response ()
  (let (send-chunk-a)
    (hst-with-server server (hst-start
                             :on-request (lambda (request)
                                           (if (equal (plist-get request :path) "/a")
                                               `( :status OK
                                                  :body ,(lambda (send-chunk)
                                                           (funcall send-chunk "a")
                                                           (setq send-chunk-a send-chunk)))
                                             '(:status OK :body "/b"))))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/a"))
        (hst-wait-for send-chunk-a)
        (process-send-string conn (hst-raw-request "GET" "/b"))
        (should (equal (hst-raw-body (hst-raw-received conn)) "1\r\na\r\n"))
        (funcall send-chunk-a "z" :last t)
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "1\r\na\r\n1\r\nz\r\n0\r\n\r\n"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))))))

;;; Avoiding cross-talk between requests via stale callbacks

(ert-deftest http-server-rejects-stale-send-response ()
  (let (send-a send-b)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send-response)
                                            (if (equal (plist-get request :path) "/a")
                                                (progn
                                                  (setq send-a send-response)
                                                  (funcall send-response '(:status OK :body "/a")))
                                              (setq send-b send-response)))
                                          :async t))
      (hst-with-raw-connection conn server
        (should (equal (hst-raw-body (hst-raw-get conn "/a")) "/a"))
        (process-send-string conn (hst-raw-request "GET" "/b"))
        (hst-wait-for send-b)
        (should (equal (cadr (should-error (funcall send-a '(:status OK :body "stale"))
                                           :type 'http-server-error))
                       "Cannot send-response to request 1 while handling request 2."))
        (should (equal (hst-raw-received conn) ""))
        (funcall send-b '(:status OK :body "/b"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))))))

(ert-deftest http-server-rejects-stale-send-chunk ()
  (let (send-chunk-a send-b)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send-response)
                                            (if (equal (plist-get request :path) "/a")
                                                (funcall send-response
                                                         `( :status OK
                                                            :body ,(lambda (send-chunk)
                                                                     (setq send-chunk-a send-chunk)
                                                                     (funcall send-chunk "a" :last t))))
                                              (setq send-b send-response)))
                                          :async t))
      (hst-with-raw-connection conn server
        (should (equal (hst-raw-body (hst-raw-get conn "/a")) "1\r\na\r\n0\r\n\r\n"))
        (process-send-string conn (hst-raw-request "GET" "/b"))
        (hst-wait-for send-b)
        (should (string-prefix-p "Cannot send-chunk to request 1 while handling request 2."
                                 (cadr (should-error (funcall send-chunk-a "stale")
                                                     :type 'http-server-error))))
        (should (equal (hst-raw-received conn) ""))
        (funcall send-b '(:status OK :body "/b"))
        (should (equal (hst-raw-body (hst-raw-read-response conn)) "/b"))))))

(ert-deftest http-server-rejects-send-chunk-after-closing-connection ()
  (let (send-chunk)
    (hst-with-server server (hst-start
                             :on-request (lambda (_request)
                                           `( :status OK
                                              :headers ((Connection . "close"))
                                              :body ,(lambda (send)
                                                       (setq send-chunk send)
                                                       (funcall send "a" :last t)))))
      (hst-with-raw-connection conn server
        (hst-raw-get conn "/")
        (let ((err (should-error (funcall send-chunk "stale") :type 'http-server-error)))
          (should (eq (car err) 'http-server-error))
          (should (string-match-p "Pass :last t" (cadr err))))))))

;;; Client disconnection

(ert-deftest http-server-send-chunk-signals-client-disconnected ()
  (let (connection send-chunk)
    (hst-with-server server (hst-start
                             :on-request (lambda (request)
                                           (setq connection (plist-get request :connection))
                                           `( :status OK
                                              :body ,(lambda (send)
                                                       (funcall send "a")
                                                       (setq send-chunk send)))))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/"))
        (hst-wait-for send-chunk))
      (hst-wait-for (not (process-live-p connection)))
      (should (string-match-p "\\`Client .*:[0-9]+ disconnected\\'"
                              (cadr (should-error (funcall send-chunk "b")
                                                  :type 'http-server-client-disconnected)))))))

(ert-deftest http-server-late-send-response-after-client-disconnected ()
  "Responding after a disconnect signals an error but is no handler failure."
  (let (connection send-response)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send)
                                            (setq connection (plist-get request :connection))
                                            (setq send-response send))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/"))
        (hst-wait-for send-response))
      (hst-wait-for (not (process-live-p connection)))
      (should-error (funcall send-response '(:status OK))
                    :type 'http-server-client-disconnected)
      (with-current-buffer (http-server-log-buffer server)
        (should-not (string-search "Error during request handling" (buffer-string)))))))

(ert-deftest http-server-late-send-after-server-stop ()
  "Sending after `http-server-stop' blames the server instead of the client."
  (let (send-response send-chunk)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request send)
                                            (if (equal (plist-get request :path) "/chunk")
                                                (funcall send `(:body ,(lambda (send)
                                                                         (setq send-chunk send))))
                                              (setq send-response send)))
                                          :async t))
      (hst-with-raw-connection pending server
        (hst-with-raw-connection streaming server
          (process-send-string pending (hst-raw-request "GET" "/"))
          (process-send-string streaming (hst-raw-request "GET" "/chunk"))
          (hst-wait-for (and send-response send-chunk))
          (http-server-stop server)
          (dolist (send (list (lambda () (funcall send-response '(:status OK)))
                              (lambda () (funcall send-chunk "a"))))
            (let ((err (should-error (funcall send))))
              (should (eq (car err) 'http-server-error))
              (should (string-search "server closed the connection" (cadr err)))
              (should-not (string-search ":last t" (cadr err))))))))))

;;; Aborted requests

(defun hst-pending-request-server (&optional respond)
  "Start a server whose handler registers an abort function for each request.

Return a plist (:state STATE :server SERVER).  The handler pushes each
request onto the :requests entry of the plist STATE and each abort
reason onto its :aborts entry.  Then it calls RESPOND, if given, as
(funcall RESPOND REQUEST SEND-RESPONSE).  Otherwise, it never responds."
  (let ((state (list :requests nil :aborts nil)))
    (list :state state
          :server (hst-start
                   :on-request (http-server-request-handler
                                (lambda (request send-response)
                                  (plist-put state :requests
                                             (cons request (plist-get state :requests)))
                                  (http-server-on-abort
                                   request
                                   (lambda (reason)
                                     (plist-put state :aborts
                                                (cons reason (plist-get state :aborts)))))
                                  (when respond (funcall respond request send-response)))
                                :async t)))))

(defmacro hst-with-pending-request-server (state server respond &rest body)
  "Bind STATE and SERVER from `hst-pending-request-server' with RESPOND for BODY."
  (declare (indent 3))
  (let ((result (gensym "result")))
    `(let* ((,result (hst-pending-request-server ,respond))
            (,state (plist-get ,result :state)))
       (hst-with-server ,server (plist-get ,result :server)
         ,@body))))

(ert-deftest http-server-on-abort-while-streaming ()
  "A client disconnect during a streaming response calls the abort function."
  (hst-with-pending-request-server state server
                                   (lambda (_request send-response)
                                     (funcall send-response
                                              `(:status OK :body ,(lambda (send) (funcall send "a")))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "GET" "/"))
      (hst-wait-for (plist-get state :requests))
      (delete-process conn)
      (hst-wait-for (plist-get state :aborts))
      (should (equal (plist-get state :aborts) '(client))))))

(ert-deftest http-server-on-abort-after-server-stop ()
  "Stopping the server aborts pending requests with reason server."
  (hst-with-pending-request-server state server nil
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "GET" "/"))
      (hst-wait-for (plist-get state :requests))
      (http-server-stop server)
      (should (equal (plist-get state :aborts) '(server))))))

(ert-deftest http-server-stop-completes-after-quit-in-on-abort ()
  "Quitting abort functions neither prevent other calls nor any cleanup."
  (let ((calls 0) connections quit)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request _send-response)
                                            (dotimes (_ 2)
                                              (http-server-on-abort
                                               request
                                               (lambda (_reason)
                                                 (cl-incf calls)
                                                 (signal 'quit nil))))
                                            (push (plist-get request :connection) connections))
                                          :async t))
      (hst-with-raw-connection first server
        (hst-with-raw-connection second server
          (process-send-string first (hst-raw-request "GET" "/"))
          (process-send-string second (hst-raw-request "GET" "/"))
          (hst-wait-for (length= connections 2))
          (let ((buffers (mapcar #'process-buffer connections)))
            (condition-case nil
                (http-server-stop server)
              (quit (setq quit t)))
            (should quit)
            (should (= calls 4))
            (should-not (process-live-p server))
            (should-not (buffer-live-p (http-server-log-buffer server)))
            (should-not (seq-some #'buffer-live-p buffers)))
          (should (hst-raw-closed-p first))
          (should (hst-raw-closed-p second)))))))

(ert-deftest http-server-on-abort-calls-all-functions-in-order ()
  "A client disconnect before the handler responds calls all abort functions.

They run in order of registration, even if one of them fails."
  (let (registered calls)
    (hst-with-server server (hst-start
                             :on-request (http-server-request-handler
                                          (lambda (request _send-response)
                                            (setq registered t)
                                            (http-server-on-abort
                                             request
                                             (lambda (reason) (push (list 'first reason) calls)))
                                            (http-server-on-abort
                                             request (lambda (_reason) (error "Boom")))
                                            (http-server-on-abort
                                             request
                                             (lambda (reason) (push (list 'third reason) calls))))
                                          :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-raw-request "GET" "/"))
        (hst-wait-for registered)
        (delete-process conn)
        (hst-wait-for (length= calls 2))
        ;; A failing function does not keep the others from running
        (should (equal (nreverse calls) '((first client) (third client))))))))

(ert-deftest http-server-no-on-abort-after-finalized-response ()
  "Closing the connection after a complete response aborts nothing."
  (hst-with-pending-request-server state server
                                   (lambda (_request send-response) (funcall send-response '(:status OK)))
    (hst-with-raw-connection conn server
      (hst-raw-get conn "/")
      (let ((connection (plist-get (car (plist-get state :requests)) :connection)))
        (delete-process conn)
        (hst-wait-for (not (process-live-p connection))))
      (should-not (plist-get state :aborts)))))

(ert-deftest http-server-on-abort-rejects-stale-request ()
  "Registering for an earlier request on a persistent connection fails."
  (hst-with-pending-request-server state server
                                   ;; Answer the first request and leave the second one pending
                                   (lambda (request send-response)
                                     (when (equal (plist-get request :path) "/first")
                                       (funcall send-response '(:status OK))))
    (hst-with-raw-connection conn server
      (hst-raw-get conn "/first")
      (process-send-string conn (hst-raw-request "GET" "/second"))
      (hst-wait-for (length= (plist-get state :requests) 2))
      (let ((first (cadr (plist-get state :requests))))
        (should (string-match-p
                 "while handling request 2"
                 (cadr (should-error (http-server-on-abort first #'ignore)
                                     :type 'http-server-error))))))))

(ert-deftest http-server-on-abort-after-connection-closed ()
  "Registering on an already closed connection calls the function from a timer."
  (hst-with-pending-request-server state server nil
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "GET" "/"))
      (hst-wait-for (plist-get state :requests)))
    (let ((request (car (plist-get state :requests)))
          (reasons nil))
      (hst-wait-for (not (process-live-p (plist-get request :connection))))
      (http-server-on-abort request (lambda (reason) (push reason reasons)))
      (should-not reasons)
      (hst-wait-for reasons)
      (should (equal reasons '(client))))))

;;; Security

(ert-deftest http-server-parse-header-with-invalid-byte-in-linear-time ()
  "A long header value ending in an invalid byte must not backtrack exponentially."
  (should (eq 'Bad-Request
              (car (hst-should-finish-within 0.5
                     (hst-parse-request "GET / HTTP/1.1\r\nX: " (make-string 32 ?a) "\xff\r\n\r\n"))))))

(ert-deftest http-server-parse-header-with-long-whitespace-in-linear-time ()
  "Long runs of whitespace in header values must not take quadratic time."
  (let ((spaces (make-string 100000 ?\s)))
    (pcase-dolist (`(,value . ,expected)
                   `((,(concat spaces "\x01") . nil)
                     (,(concat spaces "a" spaces "\x01") . nil)
                     (,spaces . "")
                     (,(concat "a" spaces "b" spaces) . ,(concat "a" spaces "b"))))
      (let ((result (hst-should-finish-within 0.5
                      (hst-parse-request "GET / HTTP/1.1\r\nX:" value "\r\n\r\n"))))
        (if expected
            (should (equal (plist-get result :headers) `(("X" . ,expected))))
          (should (eq 'Bad-Request (car result))))))))

(ert-deftest http-server-parse-header-values-surrounded-by-tabs ()
  "Optional whitespace around values includes tabs, see RFC 9110 §5.6.3."
  (should (equal (plist-get (hst-parse-request "GET / HTTP/1.1\r\nX:\t a \t\r\n\r\n") :headers)
                 '(("X" . "a")))))

(ert-deftest http-server-parse-header-values-with-inner-whitespace ()
  (should (equal (plist-get (hst-parse-request "GET / HTTP/1.1\r\nX:   a \t b  \r\nY:\r\n\r\n") :headers)
                 '(("X" . "a \t b") ("Y" . "")))))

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
    (hst-with-server server (hst-start
                             :on-request (lambda (request)
                                           (cdr (assoc (plist-get request :path) responses))))
      (hst-with-raw-connection conn server
        (dolist (path (mapcar #'car responses))
          (let ((response (hst-raw-get conn path)))
            (should (= (hst-raw-status response) 500))
            (should-not (string-match-p "evil" response))))))))

(ert-deftest http-server-accepts-status-without-reason-phrase ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request) '(:status "299")))
    (hst-with-raw-connection conn server
      (should (string-prefix-p "HTTP/1.1 299\r\n"
                               (hst-raw-get conn "/"))))))

(ert-deftest http-server-accepts-valid-headers-and-status ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request)
                                         '( :status "418 I'm a teapot"
                                            :headers ((X-Custom . "a b\tc") (Empty . ""))))
                           :extra-headers '(X-Custom Empty))
    (should (hst-respond-with (hst-plz-server 'get server "/")
                              :status 418
                              :headers '((X-Custom . "a b\tc"))))))

;; Binding to loopback only stops other machines but not DNS rebinding,
;; where a web page makes the browser send requests to the server under
;; an attacker's host name.

(ert-deftest http-server-binds-to-loopback-by-default ()
  (hst-with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (should (equal (process-contact server :host) "127.0.0.1"))))

(ert-deftest http-server-requires-host-header ()
  (hst-with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (hst-with-raw-connection conn server
      (should (= (hst-raw-status (hst-raw-response conn "GET / HTTP/1.1\r\n\r\n")) 400)))))

(ert-deftest http-server-rejects-unknown-hosts ()
  (hst-with-server server (http-server-start :on-request (lambda (_) '(:status OK)))
    (dolist (host '("evil.example" "evil.example:80" "127.0.0.1.evil.example"
                    "localhost.evil.example" "localhost.." "evil-localhost" "1.2.3"
                    "[::1].evil.example" "[evil.example]" ""))
      (hst-with-raw-connection conn server
        (should (= (hst-raw-status (hst-raw-response conn (format "GET / HTTP/1.1\r\nHost: %s\r\n\r\n" host))) 421))
        (should (hst-raw-closed-p conn))))))

;; DNS rebinding needs a DNS name, so the server can always accept IP
;; addresses and names that browsers resolve without DNS.
(ert-deftest http-server-accepts-rebinding-safe-hosts ()
  (hst-with-server server (http-server-start :allowed-hosts '("app.example")
                                             :on-request (lambda (_) '(:status OK)))
    (dolist (host '("localhost" "localhost:" "LOCALHOST:8080" "app.localhost"
                    "a.b-c.Localhost:80" "my_app.localhost" "localhost."
                    "app.localhost.:80" "127.0.0.1" "127.0.0.1:1" "192.168.1.5"
                    "[::1]" "[::1]:80" "[FE80::1]" "[::ffff:192.168.1.5]"))
      (should (= (hst-raw-status (hst-host-response server host)) 200)))))

(ert-deftest http-server-allowed-hosts ()
  (hst-with-server server (http-server-start :server-name "MyHost.lan"
                                             :allowed-hosts '("app.example")
                                             :on-request (lambda (_) '(:status OK)))
    (dolist (host '("myhost.lan" "APP.example:81"))
      (should (= (hst-raw-status (hst-host-response server host)) 200)))
    (should (= (hst-raw-status (hst-host-response server "other.example")) 421)))
  (hst-with-server server (http-server-start :allowed-hosts t
                                             :on-request (lambda (_) '(:status OK)))
    (should (= (hst-raw-status (hst-host-response server "anything")) 200))))

;;; Server URL

(defun hst-ipv6-available-p ()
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
    (hst-with-server server (http-server-start :host host :log-buffer nil)
      (should (equal (http-server-url server)
                     (format "http://%s:%d/" url-host (process-contact server :service)))))))

(ert-deftest http-server-url-names-a-reachable-ipv6-host ()
  (skip-unless (hst-ipv6-available-p))
  (dolist (host '("::" "::1"))
    (hst-with-server server (http-server-start :host host :log-buffer nil)
      (should (equal (http-server-url server)
                     (format "http://[::1]:%d/" (process-contact server :service)))))))

(ert-deftest http-server-url-encodes-path ()
  (hst-with-server server (http-server-start :log-buffer nil)
    (should (equal (http-server-url server "/a b/%41?x=é&y=1" :protocol "ws")
                   (format "ws://127.0.0.1:%d/a%%20b/%%41?x=%%C3%%A9&y=1"
                           (process-contact server :service))))
    (should (equal (http-server-url server "api")
                   (format "http://127.0.0.1:%d/api" (process-contact server :service))))))

(ert-deftest http-server-url-names-server-name ()
  (hst-with-server server (http-server-start :host "0.0.0.0" :server-name "myhost.lan"
                                             :log-buffer nil)
    (should (equal (http-server-url server)
                   (format "http://myhost.lan:%d/" (process-contact server :service)))))
  (hst-with-server server (http-server-start :server-name "::1" :log-buffer nil)
    (should (equal (http-server-url server)
                   (format "http://[::1]:%d/" (process-contact server :service))))))

;;; HEAD requests

(ert-deftest http-server-head-response-has-no-body ()
  (hst-with-server server (hst-start
                           :on-request
                           (lambda (request)
                             (pcase (plist-get request :path)
                               ("/string" '(:body "hello"))
                               ("/function" `(:body ,(lambda (send-chunk)
                                                       (funcall send-chunk "hello" :last t))))
                               (_ '(:status OK :body "next")))))
    (hst-with-raw-connection conn server
      (dolist (path '("/string" "/function"))
        (process-send-string conn (hst-raw-request "HEAD" path))
        (let ((received (hst-raw-received-head conn)))
          (should (= (hst-raw-status received) 200))
          (should (equal (hst-raw-body received) "")))
        (with-current-buffer (process-buffer conn) (erase-buffer)))
      ;; The connection is still in sync
      (should (equal (hst-raw-body (hst-raw-get conn "/next")) "next")))))

(ert-deftest http-server-head-response-keeps-content-length ()
  (hst-with-server server (hst-start
                           :on-request (lambda (_request) '(:status OK :body "hello")))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-raw-request "HEAD" "/"))
      (let ((received (hst-raw-received-head conn)))
        (should (equal (hst-raw-header received "Content-Length") '("5")))
        (should (equal (hst-raw-body received) ""))))))

(provide 'http-server-tests)
;;; http-server-tests.el ends here
