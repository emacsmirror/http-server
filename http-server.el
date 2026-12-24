;;; http-server.el --- Speaks HTTP for you -*- lexical-binding: t -*-

;; Author: Marten Lienen <ml@martenlienen.com>
;; Maintainer: Marten Lienen <ml@martenlienen.com>
;; URL: https://codeberg.org/martenlienen/http-server.el
;; Keywords: comm
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (cond-star "1.1"))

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

;; http-server speaks HTTP for you.  It is a building block for other
;; packages that want to offer an HTTP server inside of Emacs to
;; communicate with the user or external programs.  http-server's
;; minimal design makes no assumptions on what that package will do
;; with the server.  It gets out of your way and grants you full
;; control and responsibility over any aspect of the server that is
;; not directly tied to the HTTP protocol itself.

;;; Code:

(require 'backtrace)
(require 'cl-lib)
(require 'cond-star)
(require 'rx)
(require 'seq)
(require 'url-util)

(define-error 'http-server-error "http-server")
(define-error 'http-server-client-disconnected "Client disconnected" 'http-server-error)
(define-error 'http-server-bad-request "Bad request" 'http-server-error)

;;; HTTP constants

;; CONNECT needs a target in authority-form, which is not supported,
;; and TRACE only matters for proxies which are out of scope of
;; http-server for now
(defconst http-server-methods '(GET HEAD POST PUT DELETE OPTIONS PATCH)
  "Known HTTP methods.")

(defconst http-server-status-codes-and-phrases
  '((100 . "Continue")
    (101 . "Switching Protocols")
    (200 . "OK")
    (201 . "Created")
    (202 . "Accepted")
    (203 . "Non-Authoritative Information")
    (204 . "No Content")
    (205 . "Reset Content")
    (206 . "Partial Content")
    (207 . "Multi-Status")
    (208 . "Already Reported")
    (226 . "IM Used")
    (300 . "Multiple Choices")
    (301 . "Moved Permanently")
    (302 . "Found")
    (303 . "See Other")
    (304 . "Not Modified")
    (305 . "Use Proxy")
    (307 . "Temporary Redirect")
    (308 . "Permanent Redirect")
    (400 . "Bad Request")
    (401 . "Unauthorized")
    (402 . "Payment Required")
    (403 . "Forbidden")
    (404 . "Not Found")
    (405 . "Method Not Allowed")
    (406 . "Not Acceptable")
    (407 . "Proxy Authentication Required")
    (408 . "Request Timeout")
    (409 . "Conflict")
    (410 . "Gone")
    (411 . "Length Required")
    (412 . "Precondition Failed")
    (413 . "Content Too Large")
    (414 . "URI Too Long")
    (415 . "Unsupported Media Type")
    (416 . "Range Not Satisfiable")
    (417 . "Expectation Failed")
    (421 . "Misdirected Request")
    (422 . "Unprocessable Content")
    (423 . "Locked")
    (424 . "Failed Dependency")
    (425 . "Too Early")
    (426 . "Upgrade Required")
    (428 . "Precondition Required")
    (429 . "Too Many Requests")
    (431 . "Request Header Fields Too Large")
    (451 . "Unavailable For Legal Reasons")
    (500 . "Internal Server Error")
    (501 . "Not Implemented")
    (502 . "Bad Gateway")
    (503 . "Service Unavailable")
    (504 . "Gateway Timeout")
    (505 . "HTTP Version Not Supported")
    (506 . "Variant Also Negotiates")
    (507 . "Insufficient Storage")
    (508 . "Loop Detected")
    (511 . "Network Authentication Required"))
  "Known HTTP status codes and reason phrases.

The phrases follow RFC 9110 and, for codes defined elsewhere, the
official registry at URL
`https://www.iana.org/assignments/http-status-codes/http-status-codes.xhtml'.")

(defconst http-server-headers
  '( A-IM Accept Accept-Additions Accept-CH Accept-Charset Accept-Datetime Accept-Encoding
     Accept-Features Accept-Language Accept-Patch Accept-Post Accept-Query Accept-Ranges
     Accept-Signature Access-Control Access-Control-Allow-Credentials
     Access-Control-Allow-Headers Access-Control-Allow-Methods Access-Control-Allow-Origin
     Access-Control-Expose-Headers Access-Control-Max-Age Access-Control-Request-Headers
     Access-Control-Request-Method Activate-Storage-Access Age Allow ALPN Alt-Svc Alt-Used
     Alternates AMP-Cache-Transform Apply-To-Redirect-Ref Authentication-Control
     Authentication-Info Authorization Available-Dictionary C-Ext C-Man C-Opt C-PEP
     C-PEP-Info Cache-Control Cache-Group-Invalidation Cache-Groups Cache-Status
     Cal-Managed-ID CalDAV-Timezones Capsule-Protocol CDN-Cache-Control CDN-Loop
     Cert-Not-After Cert-Not-Before Clear-Site-Data Client-Cert Client-Cert-Chain Close
     CMCD-Object CMCD-Request CMCD-Session CMCD-Status CMSD-Dynamic CMSD-Static
     Concealed-Auth-Export Configuration-Context Connection Content-Base Content-Digest
     Content-Disposition Content-Encoding Content-ID Content-Language Content-Length
     Content-Location Content-MD5 Content-Range Content-Script-Type
     Content-Security-Policy Content-Security-Policy-Report-Only Content-Style-Type
     Content-Type Content-Version Cookie Cookie2 Cross-Origin-Embedder-Policy
     Cross-Origin-Embedder-Policy-Report-Only Cross-Origin-Opener-Policy
     Cross-Origin-Opener-Policy-Report-Only Cross-Origin-Resource-Policy
     CTA-Common-Access-Token DASL Date DAV Default-Style Delta-Base Deprecation Depth
     Derived-From Destination Detached-JWS Differential-ID Dictionary-ID Digest DPoP
     DPoP-Nonce Early-Data EDIINT-Features ETag Expect Expect-CT Expires Ext Forwarded
     From GetProfile Hobareg Host HTTP2-Settings If If-Match If-Modified-Since
     If-None-Match If-Range If-Schedule-Tag-Match If-Unmodified-Since IM
     Include-Referred-Token-Binding-ID Incremental Isolation Keep-Alive Label
     Last-Event-ID Last-Modified Link Link-Template Location Lock-Token Man Max-Forwards
     Memento-Datetime Meter Method-Check Method-Check-Expires MIME-Version Negotiate NEL
     OData-EntityId OData-Isolation OData-MaxVersion OData-Version Opt
     Optional-WWW-Authenticate Ordering-Type Origin Origin-Agent-Cluster OSCORE
     OSLC-Core-Version Overwrite P3P PEP PEP-Info Permissions-Policy PICS-Label Ping-From
     Ping-To Position Pragma Prefer Preference-Applied Priority ProfileObject Protocol
     Protocol-Info Protocol-Query Protocol-Request Proxy-Authenticate
     Proxy-Authentication-Info Proxy-Authorization Proxy-Features Proxy-Instruction
     Proxy-Status Public Public-Key-Pins Public-Key-Pins-Report-Only Range Redirect-Ref
     Referer Referer-Root Referrer-Policy Refresh Repeatability-Client-ID
     Repeatability-First-Sent Repeatability-Request-ID Repeatability-Result Replay-Nonce
     Reporting-Endpoints Repr-Digest Retry-After Safe Schedule-Reply Schedule-Tag
     Sec-Fetch-Dest Sec-Fetch-Mode Sec-Fetch-Site Sec-Fetch-Storage-Access Sec-Fetch-User
     Sec-GPC Sec-Purpose Sec-Token-Binding Sec-WebSocket-Accept Sec-WebSocket-Extensions
     Sec-WebSocket-Key Sec-WebSocket-Protocol Sec-WebSocket-Version Security-Scheme Server
     Server-Timing Set-Cookie Set-Cookie2 Set-Txn SetProfile Signature Signature-Input
     SLUG SoapAction Status-URI Strict-Transport-Security Sunset Surrogate-Capability
     Surrogate-Control TCN TE Timeout Timing-Allow-Origin Topic Traceparent Tracestate
     Trailer Transfer-Encoding TTL Upgrade Urgency URI Use-As-Dictionary User-Agent
     Variant-Vary Vary Via Want-Content-Digest Want-Digest Want-Repr-Digest Warning
     WWW-Authenticate X-Content-Type-Options X-Frame-Options)
  "Known HTTP header field names in canonical capitalization.

Any release may add names, see EXTRA-HEADERS in `http-server-start'.
See URL `https://www.iana.org/assignments/http-fields/http-fields.xhtml'
for the official registry.")

(defconst http-server--reserved-headers
  '( Connection Content-Length Date Host Origin Sec-WebSocket-Accept
     Sec-WebSocket-Extensions Sec-WebSocket-Key Sec-WebSocket-Protocol
     Sec-WebSocket-Version Transfer-Encoding Upgrade)
  "Headers that http-server itself looks up or sends by their symbol.

Their spelling cannot be changed with :extra-headers.")

(defconst http-server--field-name-regexp
  (rx string-start
      (one-or-more (or ?! ?# ?$ ?% ?& ?' ?* ?+ ?- ?. ?^ ?_ ?` ?| ?~
                       digit (any "a-z" "A-Z")))
      string-end)
  "Regexp matching valid header field names.")

;;; Logging

(eval-and-compile
  ;; Has to be available at compile time for http-server--log
  (defconst http-server--log-levels '(trace debug info warning error)
    "Possible log levels from most to least chatty."))

(cl-deftype http-server--log-level ()
  "One of `http-server--log-levels'."
  `(member ,@http-server--log-levels))

(defvar http-server-log-level 'info
  "Fallback log level if not set explicitly on a server.")

(defsubst http-server--get (proc key)
  "Return the value of KEY in the internal state of PROC.

PROC is a server or connection process.  Its internal state is a plist
under the single key `http-server' in the process plist.  This function
is a generalized variable."
  (declare (gv-setter
            (lambda (value)
              (macroexp-let2 nil value value
                `(progn
                   (process-put ,proc 'http-server
                                (plist-put (process-get ,proc 'http-server) ,key ,value))
                   ,value)))))
  (plist-get (process-get proc 'http-server) key))

(defmacro http-server--log (proc &rest clauses)
  "Log to the log-buffer of PROC.

CLAUSES are evaluated in turn, so one call can log at multiple log
levels.

Each clause is (LEVEL BODY...).  If the log-level of PROC is at or above
LEVEL, evaluate BODY for a message.  If the message is nil, nothing is
logged."
  (declare (indent 1) (debug (form &rest (symbolp body))))
  (let ((log-buffer (gensym "log-buffer"))
        (point-at-max (gensym "point-at-max"))
        (proc-level (gensym "proc-level"))
        (proc-level-pos (gensym "proc-level-pos"))
        (host (gensym "host"))
        (port (gensym "port"))
        (message (gensym "message")))
    `(when-let* ((,log-buffer (http-server--get ,proc :log-buffer))
                 ((buffer-live-p ,log-buffer)))
       (with-current-buffer ,log-buffer
         (let* ((inhibit-read-only t)
                (,point-at-max (equal (point) (point-max)))
                (,proc-level (or (http-server--get ,proc :log-level) http-server-log-level))
                (,proc-level-pos (seq-position http-server--log-levels ,proc-level))
                (,host (process-contact ,proc :host))
                (,port (process-contact ,proc :service)))
           (save-excursion
             (goto-char (point-max))
             ,@(mapcar
                (lambda (clause)
                  (let* ((level (car clause))
                         (level-name (format "%-5s" (upcase (symbol-name level))))
                         (body (cdr clause)))
                    `(when-let* (((<= ,proc-level-pos ,(seq-position http-server--log-levels level)))
                                 (,message (progn ,@body)))
                       (let ((prefix (format "%s %s %s:%d: "
                                             (format-time-string "%Y/%m/%d %T.%3N")
                                             ,level-name ,host ,port)))
                         (insert (http-server--prefix-lines prefix ,message) "\n")))))
                clauses))
           (when ,point-at-max
             (goto-char (point-max))))))))

(defvar http-server--log-escape-placeholder "×"
  "Replacement for non-ASCII characters in logs.")

(defconst http-server--log-escape-regexp
  (rx (not (any ?\n ?\r ?\t (?\x20 . ?\x7E))))
  "Matches any character that should not be printed in the log.")

(defun http-server--log-escape (message)
  "Escape MESSAGE for logging."
  (replace-regexp-in-string http-server--log-escape-regexp
                            http-server--log-escape-placeholder
                            message t t))

(cl-defun http-server--log-fill (message &key (width 60))
  "Fill MESSAGE as a text block of width WIDTH.

Useful for logging of long messages and binary blobs."
  (replace-regexp-in-string (rx-to-string `(repeat ,width not-newline))
                            "\\&\n" message t))

(defun http-server--prefix-lines (prefix str)
  "Prepend PREFIX to the lines of STR."
  (concat prefix (replace-regexp-in-string "\n" (concat "\n" prefix) str)))

(defun http-server--log-backtrace (handler)
  "Format the backtrace of an error for logging.

HANDLER is the symbol of the currently running function that a
`handler-bind' lambda has called to handle the error."
  (http-server--prefix-lines
   "| "
   (http-server--log-escape
    (string-trim-right
     ;; Drop HANDLER and the lambda
     (backtrace-to-string (nthcdr 2 (backtrace-get-frames handler)))))))

;;; Argument validation

(defun http-server--string-list-p (value)
  "Return non-nil if VALUE is a proper list of strings."
  (and (proper-list-p value) (seq-every-p #'stringp value)))

(defun http-server--accepts-args-p (function n)
  "Return non-nil if FUNCTION can be called with N arguments."
  (pcase-let ((`(,min . ,max) (func-arity function)))
    (and (<= min n) (or (eq max 'many) (<= n max)))))

(cl-deftype http-server--function-accepting (n)
  "A function that can be called with N arguments."
  `(and function (satisfies (lambda (f) (http-server--accepts-args-p f ,n)))))

;;; Server life cycle

(cl-defstruct (http-server--exchange (:constructor http-server--make-exchange))
  "The state of one request on a connection until its response is complete."
  (request nil :documentation "The request plist for handlers, nil if parsing failed.")
  (close nil :documentation "Non-nil if the connection closes after the response.")
  (on-abort nil :documentation "Functions to call in reverse order if the response is aborted."))

(cl-defstruct (http-server--request-handler
               (:constructor http-server--make-request-handler (function)))
  "A request handler with properties, see `http-server-request-handler'."
  (function nil :documentation "The handler as an asynchronous function (REQUEST SEND-RESPONSE)."))

(cl-defun http-server-request-handler (handler &key async)
  "Mark an :on-request HANDLER in `http-server-start' with properties.

If ASYNC is nil, HANDLER is synchronous.  It is called as (funcall
HANDLER REQUEST) and must return a RESPONSE, just like a function passed
as :on-request directly.

If ASYNC is t, HANDLER is asynchronous.  It is called as (funcall
HANDLER REQUEST SEND-RESPONSE) and must (funcall SEND-RESPONSE RESPONSE)
exactly once, now or at any later time.

See `http-server-start' for REQUEST and RESPONSE."
  (cl-check-type async boolean)
  (if async
      (cl-check-type handler (http-server--function-accepting 2))
    (cl-check-type handler (http-server--function-accepting 1)))
  (http-server--make-request-handler
   (if async
       handler
     (lambda (request send-response)
       (funcall send-response (funcall handler request))))))

(cl-defun http-server-start
    (&key (name "http-server")
          (host "127.0.0.1")
          (port t)
          server-name
          allowed-hosts
          on-request
          on-upgrade
          (log-buffer nil log-buffer-given)
          log-level
          (kill-log-buffer (not log-buffer-given))
          (kill-connection-buffers t)
          extra-methods
          extra-headers
          (unknown-header-function #'ignore))
  "Start and return an HTTP server on HOST and PORT.

NAME determines the process name for the server and client connections.
HOST and PORT specify the network address to bind to.  HOST defaults to
the loopback address, so only local programs can connect.  Pass
\"0.0.0.0\" to bind to all interfaces.  The default of t for PORT
chooses any free port.  `http-server-url' returns the URL of the server
with the chosen port and `http-server-port' just the port.

SERVER-NAME is the canonical DNS name or IP address of the server, for
example a DNS name of the machine when HOST is \"0.0.0.0\".  It defaults
to HOST, except for symbolic HOST values and addresses of all
interfaces, for which it defaults to the loopback address.

ALLOWED-HOSTS is a list of additional case-insensitive DNS names to
accept requests to, i.e. values of the Host header.  SERVER-NAME, IP
addresses, localhost and its subdomains such as app.localhost are always
allowed.  Requests to other DNS names get 421 Misdirected Request to
prevent DNS rebinding attacks.  Set to t to accept any Host value.

ON-REQUEST is a synchronous or asynchronous request handler.  If it is a
function, it is called as (funcall ON-REQUEST REQUEST) and must return a
RESPONSE synchronously.  To respond asynchronously, wrap the handler
with (http-server-request-handler HANDLER :async t).  Then HANDLER is
called as (funcall HANDLER REQUEST SEND-RESPONSE) and must (funcall
SEND-RESPONSE RESPONSE) exactly once.

In both cases, REQUEST is a plist (:method METHOD :path PATH :query
QUERY :headers HEADERS :body BODY :connection CONNECTION :id ID).
METHOD is the request method as a symbol such as \\='GET or \\='POST.
PATH and QUERY are the path and query components of the request target
as raw, percent-encoded strings.  QUERY is nil if the target has no
query.  HEADERS is an alist of (NAME . VALUE) header fields where NAME
is a symbol such as \\='Content-Type or the return value of
UNKNOWN-HEADER-FUNCTION for unknown headers and VALUE is a string.  A
repeated header field produces multiple entries in arrival order.  BODY
is a unibyte string without any decoding applied.  CONNECTION is the
network connection to the client, see info node `(elisp)Network'.  ID
distinguishes multiple requests on the same persistent CONNECTION.  Use
`http-server-decode-path' and `http-server-decode-query' to decode PATH
and QUERY into path segments and query parameters, respectively.

Similarly in both cases, RESPONSE is a plist (:status STATUS :headers
HEADERS :body BODY) where all entries are optional.  STATUS is the
response status either as an integer code like 404, a symbol such as
\\='OK or \\='Not-Found or a full status line string like \"200 OK\" for
non-standard status codes.  1xx statuses are not allowed, except 101 in
responses from ON-UPGRADE.  If STATUS is not given, respond with 200 OK.
If RESPONSE is nil, respond with 404 Not Found.  HEADERS is again an
alist of (NAME . VALUE) header fields.  Like in requests, NAME is a
symbol in `http-server-headers' or EXTRA-HEADERS such as
\\='Content-Type, or a string for other headers.  VALUE is always a
string.  Repeat an entry to send a field multiple times, e.g.
Set-Cookie.  The server sends Content-Length or Transfer-Encoding fields
according to BODY, so HEADERS must not contain them.  BODY is either a
string or a function that will be called as (funcall BODY SEND-CHUNK).
A unibyte string is sent as-is and a multibyte string encoded as UTF-8.
SEND-CHUNK lets BODY send the message body asynchronously in multiple
chunks.  Call as (funcall SEND-CHUNK CHUNK :last LAST) where CHUNK is a
string that is sent like a string BODY, so encoded as UTF-8 if it is
multibyte.  By default, the response stays open for more chunks.  If
LAST is t, it is the last chunk and the response is finalized.  The
response to a HEAD request has the headers of the equivalent GET
response but never a message body, so BODY is not sent and a BODY
function is not called.

If ON-REQUEST or ON-UPGRADE signals an error synchronously, the server
responds with 400 Bad Request for `http-server-bad-request' and 500
Internal Server Error for everything else.  The error is only logged to
the log buffer, with a backtrace at log level `debug', unless
`debug-on-error' is non-nil.  Signals from asynchronous callbacks must
be handled by the asynchronous request handler.

After a response, the connection stays open for further requests
unless the request or response has a Connection: close header, the
request was invalid or an error interrupted the response after its
headers were sent.

Both SEND-RESPONSE and SEND-CHUNK signal
`http-server-client-disconnected' if the client has closed or reset the
connection.  Request handlers holding long-lived references to
SEND-RESPONSE or SEND-CHUNK should always be prepared to handle this
case.  To notice a disconnect without sending, use
`http-server-on-abort'.  Both signal `http-server-error' if the server
has closed the connection, for example because of `http-server-stop', or
if the response has already been finalized, for example by a previous
chunk with non-nil LAST.

Whenever a request contains an Upgrade header, ON-UPGRADE is called
as (funcall ON-UPGRADE CONNECTION REQUEST SEND-RESPONSE) if present.
REQUEST is the request plist and SEND-RESPONSE is a function that sends
a response to CONNECTION.  If the response has status
101 (Switching-Protocols), the connection stays open after sending the
response and ON-UPGRADE is expected to assume control of the connection
once SEND-RESPONSE returns.  This is why ON-UPGRADE, unlike ON-REQUEST,
always receives CONNECTION explicitly.  It must call SEND-RESPONSE
exactly once, either immediately or at any later time.  Instead of
calling SEND-RESPONSE, ON-UPGRADE can return the symbol `decline', for
example if it does not support the requested protocol.  Then the request
is handled by ON-REQUEST as if it had no Upgrade header.  Any other
return value is ignored.  CONNECTION is the network connection to the
client, see info node `(elisp)Network'.  Use
`http-server-ws-upgrade-handler' from http-server-ws.el to create a
WebSocket upgrade handler.

If no LOG-BUFFER is given, a buffer named *NAME* is created
automatically for logging.  Set LOG-BUFFER to nil explicitly to disable
logging.  LOG-LEVEL sets the server log level and must be one of
\\='trace, \\='debug, \\='info, \\='warning, \\='error or nil.  If it is
nil, logging happens according to `http-server-log-level'.

If KILL-LOG-BUFFER is non-nil, `http-server-stop' kills the log
buffer.  It defaults to t for the automatically created log buffer and
to nil for a given LOG-BUFFER.  Killing the log buffer stops the server.
If KILL-CONNECTION-BUFFERS is t, kill connection buffers when
connections are closed.

By default, the server accepts only the standard methods and headers
listed in `http-server-methods' and `http-server-headers'.  To accept
others, pass lists of method and header symbols as EXTRA-METHODS and
EXTRA-HEADERS, respectively.  Symbols in EXTRA-HEADERS take precedence
over the ones in `http-server-headers', i.e. if they differ in case,
except for headers that the server itself uses such as Host.

UNKNOWN-HEADER-FUNCTION is called as (funcall UNKNOWN-HEADER-FUNCTION
NAME) for each header not in `http-server-headers' or EXTRA-HEADERS,
where NAME is the raw header name string.  It must return nil to drop
the header or a symbol or string to use as the header name.  The default
is #\\='ignore, which drops all unknown headers.  Use #\\='identity to
keep them as strings or #\\='downcase to keep them as lowercase strings
for lookups with `assoc'.  If it signals an error, the server responds
as for errors in ON-REQUEST and closes the connection."
  (cl-check-type name string)
  (cl-check-type host (or string (member nil local)))
  (cl-check-type port (or string (member t) (integer 0 65535)))
  (cl-check-type server-name (or null string))
  (cl-check-type allowed-hosts (or (member t) (satisfies http-server--string-list-p)))
  (cl-check-type on-upgrade (or null (http-server--function-accepting 3)))
  (cl-check-type log-buffer (or null (satisfies buffer-live-p)))
  (cl-check-type log-level (or null http-server--log-level))
  (cl-check-type unknown-header-function (http-server--function-accepting 1))
  (let* ((known-methods
          (let ((h (make-hash-table :test 'equal
                                    :size (+ (length http-server-methods)
                                             (length extra-methods)))))
            (dolist (name http-server-methods)
              (puthash (symbol-name name) name h))
            (dolist (name extra-methods h)
              (puthash (symbol-name name) name h))))
         (known-headers
          (let ((h (make-hash-table :test 'equal
                                    :size (+ (length http-server-headers)
                                             (length extra-headers)))))
            (dolist (name http-server--reserved-headers)
              (puthash (downcase (symbol-name name)) name h))
            (dolist (name extra-headers)
              (unless (string-match-p http-server--field-name-regexp (symbol-name name))
                (signal 'wrong-type-argument (list "valid header name" name)))
              (let* ((key (downcase (symbol-name name)))
                     (known (gethash key h name)))
                ;; Only one of the symbols could ever be in a request
                (unless (eq known name)
                  (signal 'wrong-type-argument
                          (list (format "header name that does not clash with %s" known) name)))
                (puthash key name h)))
            ;; Extra headers take precedence, so that additions to
            ;; `http-server-headers' do not break existing users
            (dolist (name http-server-headers h)
              (let ((key (downcase (symbol-name name))))
                (unless (gethash key h)
                  (puthash key name h))))))
         (known-header-symbols
          (let ((h (make-hash-table :test 'eq :size (hash-table-count known-headers))))
            (maphash (lambda (_key name) (puthash name t h)) known-headers)
            h))
         (known-statuses
          (let ((h (make-hash-table :test 'eq :size (* 2 (length http-server-status-codes-and-phrases)))))
            (dolist (info http-server-status-codes-and-phrases h)
              (let* ((code (car info))
                     (phrase (cdr info))
                     (sym (intern (string-replace " " "-" phrase)))
                     (status-line (format "%s %s" code phrase)))
                (puthash sym status-line h)
                (puthash code status-line h)))))
         (on-request (and on-request
                          (http-server--request-handler-function
                           (if (http-server--request-handler-p on-request)
                               on-request
                             (http-server-request-handler on-request)))))
         (server (make-network-process
                  :name name
                  :buffer nil
                  :server t
                  :host host
                  :service port
                  :coding 'binary
                  :filter #'http-server--request-filter
                  :log #'http-server--accept-connection
                  :sentinel #'http-server--server-sentinel
                  :plist `(http-server
                           ( :known-methods ,known-methods
                             :known-headers ,known-headers
                             :known-header-symbols ,known-header-symbols
                             :unknown-header-function ,unknown-header-function
                             :known-statuses ,known-statuses
                             :on-request ,on-request
                             :on-upgrade ,on-upgrade
                             :log-level ,log-level
                             :kill-log-buffer ,kill-log-buffer
                             :kill-connection-buffers ,kill-connection-buffers))))
         (server-name (or server-name
                          (http-server--default-server-name
                           host (process-contact server :local)))))
    (setf (http-server--get server :server-name) server-name
          (http-server--get server :allowed-hosts)
          (if (eq allowed-hosts t)
              t
            (mapcar #'downcase (cons server-name allowed-hosts))))
    (when (and (not log-buffer) (not log-buffer-given))
      ;; Generate a log-buffer if it was not explicitly set to nil
      (setq log-buffer (generate-new-buffer (format "*%s*" name)))
      ;; Prevent accidental edits when the user views the log
      (with-current-buffer log-buffer
        (setq buffer-read-only t)))
    (when log-buffer
      ;; Set as process buffer, so that killing the buffer stops the server
      (set-process-buffer server log-buffer)
      ;; Store in :log-buffer property for logging
      (setf (http-server--get server :log-buffer) log-buffer)
      (http-server--log server (info "Server started")))
    server))

(defun http-server--default-server-name (host local)
  "Return the default server name for a server on HOST bound to LOCAL.

LOCAL is the bound address as returned by `process-contact'."
  (cond
   ;; Addresses of all interfaces such as 0.0.0.0
   ((seq-every-p #'zerop (seq-subseq local 0 -1))
    (if (length= local 5) "127.0.0.1" "::1"))
   ((stringp host) host)
   ;; A symbolic host such as 'local
   (t (format-network-address local t))))

(defun http-server--uri-host (name)
  "Return host NAME as the host of a URI, i.e. IPv6 addresses in brackets.

See Section 3.2.2 of RFC 3986."
  (if (and (string-search ":" name) (not (string-prefix-p "[" name)))
      (format "[%s]" name)
    name))

(defun http-server-stop (server)
  "Stop SERVER: Close the network socket, all connections and delete buffers."
  ;; Close connections first for a graceful shutdown, but finish even if
  ;; an on-abort function quits
  (unwind-protect
      (http-server--close-connections server)
    ;; The server sentinel closes any remaining connections
    (delete-process server)
    (when-let* (((http-server--get server :kill-log-buffer))
                (log-buffer (http-server--get server :log-buffer))
                ((buffer-live-p log-buffer)))
      (kill-buffer log-buffer))))

(defun http-server--server-sentinel (server event)
  "Log EVENT and close all connections to SERVER."
  (unless (process-live-p server)
    (http-server--log server
      (info (format "Server stopped: %s" (string-trim event))))
    ;; Emacs keeps accepted connections open after deleting the
    ;; server, but shutting down the server should also close existing
    ;; connections
    (http-server--close-connections server)))

(defun http-server--close-connections (server)
  "Close all connections to SERVER.

If an on-abort function quits, quit after closing all connections."
  (let (quit)
    (dolist (proc (process-list))
      (when (eq (http-server--get proc :server) server)
        (condition-case err
            (http-server--close-connection proc)
          (quit (setq quit err)))))
    (when quit
      (signal (car quit) (cdr quit)))))

(defun http-server-on-abort (request function)
  "Call FUNCTION if REQUEST ends without a complete response.

REQUEST is a request plist as passed to ON-REQUEST, see
`http-server-start'.  If the connection closes before the response to
REQUEST is finalized, call FUNCTION as (funcall FUNCTION REASON).
REASON is \\='client if the client closed or reset the connection and
\\='server if the server closed it, for example because of
`http-server-stop'.

Each registered FUNCTION is called exactly once, in the order of
registration, if and only if the request is aborted, even if it has
already been aborted when `http-server-on-abort' is called.

Signal `http-server-error' if the response to REQUEST has already been
finalized and sent successfully."
  (let* ((proc (plist-get request :connection))
         (request-id (plist-get request :id))
         (current-id (http-server--get proc :request-id)))
    (cond
     ((not (eql request-id current-id))
      (signal 'http-server-error
              (list (format "Cannot set on-abort for request %d while handling request %d."
                            request-id current-id))))
     ((not (memq (http-server--get proc :state) '(awaiting-response headers-sent)))
      (signal 'http-server-error
              (list (format "Cannot set on-abort for request %d after its response."
                            request-id))))
     ((not (process-live-p proc))
      ;; The abort has already happened, so schedule function
      ;; immediately
      (run-at-time 0 nil function
                   (if (http-server--get proc :closed-by-server) 'server 'client)))
     (t
      ;; Register for future aborts
      (push function (http-server--exchange-on-abort (http-server--get proc :exchange)))))))

;;; Connection management

(defun http-server--accept-connection (server proc message)
  "Set up a new connection PROC to SERVER.

MESSAGE contains additional information."
  (http-server--log server
    (info (format "New connection: %s - %s"
                  (process-contact proc)
                  (string-trim-right message))))
  ;; Emacs has initialized the plist of PROC with a shallow copy of
  ;; SERVER's, so copy the state to not share it between connections
  (process-put proc 'http-server (copy-sequence (process-get server 'http-server)))
  (setf (http-server--get proc :server) server
        (http-server--get proc :state) 'idle
        (http-server--get proc :request-id) 0)
  (set-process-sentinel proc #'http-server--request-sentinel)
  (let ((buffer (generate-new-buffer
                 (format " *%s-connection* <%s:%s>"
                         (process-name server)
                         (process-contact proc :host)
                         (process-contact proc :service)))))
    ;; Write network data as raw bytes into the buffer
    (with-current-buffer buffer (set-buffer-multibyte nil))
    (set-process-buffer proc buffer)))

(defun http-server--close-connection (proc)
  "Close connection PROC: delete the process and its buffers.

Call the :on-abort functions of a request that is still in progress.  If
one of them quits, quit after calling the others and cleaning up."
  (let* ((exchange (http-server--get proc :exchange))
         (on-abort (and exchange (reverse (http-server--exchange-on-abort exchange))))
         (quit nil))
    ;; `delete-process' runs the sentinel, which calls this function
    ;; again
    (when exchange
      (setf (http-server--exchange-on-abort exchange) nil))
    (when (process-live-p proc)
      ;; Tells `http-server--process-send-string' and the on-abort
      ;; functions that the server closed the connection, not the
      ;; client
      (setf (http-server--get proc :closed-by-server) t)
      (delete-process proc)
      (http-server--log proc (trace "Connection closed")))
    (let ((reason (if (http-server--get proc :closed-by-server) 'server 'client)))
      (dolist (function on-abort)
        (condition-case err
            (funcall function reason)
          (error
           (http-server--log proc
             (error (format "Error in on-abort function: %s"
                            (error-message-string err)))))
          (quit (setq quit err)))))
    (when-let* (((http-server--get proc :kill-connection-buffers))
                (buffer (process-buffer proc))
                ((buffer-live-p buffer)))
      (kill-buffer buffer))
    (when quit
      (signal (car quit) (cdr quit)))))

(defun http-server--header-tokens (headers name)
  "Return the elements of all NAME headers in HEADERS as a list of strings.

Repeated headers form a single list and empty elements are ignored (RFC
9110 §5.3, §5.6.1).  Only for headers whose elements are tokens, because
quoted strings could contain commas."
  (cl-loop for (header . value) in headers
           when (eq header name)
           append (split-string value "," t "[ \t]*")))

(defun http-server--connection-close-p (headers)
  "Return non-nil if HEADERS contain any Connection header with close."
  (member-ignore-case "close" (http-server--header-tokens headers 'Connection)))

(defun http-server--begin-response (proc request close)
  "Prepare connection PROC for responding to REQUEST.

REQUEST is the structured request plist or nil if there is none, because
the request could not be parsed.  Destructively add the new request ID
as :id and remember REQUEST in a new `http-server--exchange' on PROC
until the response is complete.  If CLOSE is non-nil, close PROC after
the response.

The :state of PROC tracks the response through the states
  idle              -- waiting for a request
  awaiting-response -- the request handler has not responded yet
  headers-sent      -- the status line and headers have been sent
and returns to idle when the response is complete.
  upgraded          -- The connection has been upgraded and is no
longer controlled by http-server.

Return the ID of the new request."
  (setf (http-server--get proc :state) 'awaiting-response)
  (let ((request-id (1+ (http-server--get proc :request-id))))
    (setf (http-server--get proc :request-id) request-id
          (http-server--get proc :exchange)
          (http-server--make-exchange
           :request (and request (plist-put request :id request-id))
           :close close))
    request-id))

(defun http-server--request-pending-p (proc)
  "Return non-nil if PROC has received data for another request."
  (> (buffer-size (process-buffer proc)) 0))

(defun http-server--finalize-response (proc)
  "Close PROC after a complete response or handle the next request."
  (let ((close (http-server--exchange-close (http-server--get proc :exchange))))
    (setf (http-server--get proc :state) 'idle
          (http-server--get proc :exchange) nil)
    (if close
        (http-server--close-connection proc)
      (http-server--log proc (trace "Keeping connection alive"))
      ;; Requests might have arrived during the response.  Handle them
      ;; from a timer to clear the stack.
      (when (http-server--request-pending-p proc)
        (run-at-time 0 nil #'http-server--process-request proc)))))

(defun http-server--abort-response (proc status)
  "Abort the incomplete response on PROC.

If the client is awaiting a response, send an error response with
STATUS.  Otherwise, close the connection to avoid leaving it in an
invalid state."
  (if (eq (http-server--get proc :state) 'awaiting-response)
      (condition-case nil
          (http-server--write-response proc `(:status ,status))
        (error (http-server--close-connection proc)))
    (http-server--close-connection proc)))

(defun http-server--response-complete-p (proc request-id)
  "Return non-nil if the response to request REQUEST-ID on PROC is complete."
  (let ((current-id (http-server--get proc :request-id)))
    (or (< request-id current-id)
        (and (= request-id current-id)
             (eq (http-server--get proc :state) 'idle)))))

(defun http-server--handle-error (proc request-id err)
  "Handle error ERR while processing request REQUEST-ID on PROC.

REQUEST-ID is nil if the error occurred before the request got an ID,
for example in the :unknown-header-function.  Then respond as for an
invalid request, i.e. close PROC after the error response.

Log ERR and abort the response unless it is already complete.  In that
case, the connection is in a valid state and might be handling the next
request.  If the client has disconnected, only close PROC."
  ;; Prevent handling errors twice in case of nested error handlers
  (unless (eq err (http-server--get proc :handled-error))
    (setf (http-server--get proc :handled-error) err)
    (if (and (eq (car err) 'http-server-client-disconnected)
             ;; If PROC is alive, its handler failed to send to another
             ;; connection, so PROC still needs a response
             (not (process-live-p proc)))
        (progn
          (http-server--log proc
            (debug (error-message-string err)))
          (http-server--close-connection proc))
      (let ((bad-request (memq 'http-server-bad-request (get (car err) 'error-conditions))))
        (if bad-request
            (http-server--log proc
              (debug (format "Bad request: %s" (error-message-string err))))
          (http-server--log proc
            (error (format "Error during request handling:\n%s"
                           (http-server--prefix-lines
                            "| "
                            (http-server--log-fill (error-message-string err)))))
            (debug (concat "Backtrace:\n"
                           (http-server--log-backtrace 'http-server--handle-error)))))
        (unless request-id
          (setq request-id (http-server--begin-response proc nil t)))
        (unless (http-server--response-complete-p proc request-id)
          (http-server--abort-response
           proc (if bad-request 'Bad-Request 'Internal-Server-Error)))))))

(defun http-server--request-filter (proc chunk)
  "Handle client connection PROC receiving CHUNK."
  (http-server--log proc
    (debug (format "Chunk received: %d bytes" (length chunk))))
  (when-let* ((buffer (process-buffer proc))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (goto-char (process-mark proc))
      (insert chunk)
      (set-marker (process-mark proc) (point)))
    (http-server--process-request proc)))

(defun http-server--process-request (proc)
  "Parse and handle the next request in the buffer of PROC.

Requests are handled one at a time in order of arrival, so do nothing
unless PROC is idle.  Otherwise, the next request stays in the buffer
until the current one has been processed."
  (when (and (process-live-p proc)
             (eq (http-server--get proc :state) 'idle))
    (setf (http-server--get proc :handled-error) nil)
    (let (request-id)
      (condition-case nil
          (handler-bind
              ;; Last resort response in case request handling gets
              ;; interrupted by an error or keyboard-quit.
              (((error quit) (lambda (err) (http-server--handle-error proc request-id err))))
            (pcase (with-current-buffer (process-buffer proc)
                     (http-server--parse-http-request))
              ('incomplete
               (http-server--log proc (trace "Request incomplete")))

              ;; Parsing failed
              (`(,(and status (pred (not keywordp))) . ,context)
               (http-server--log proc
                 (debug (format "Request parsing failed: %s" context))
                 (trace (with-current-buffer (process-buffer proc)
                          (http-server--log-fill (http-server--log-escape (buffer-string))))))
               ;; We cannot know where the next request would start
               (http-server--send-response
                proc (setq request-id (http-server--begin-response proc nil t))
                `(:status ,status)))

              ;; Parsing succeeded
              (raw-request
               (http-server--log proc
                 (info
                  (format "> %s %s"
                          (plist-get raw-request :method)
                          (http-server--log-escape (plist-get raw-request :target))))
                 (debug
                  (http-server--prefix-lines
                   "> "
                   (mapconcat (lambda (header) (format "%s: %s" (car header) (cdr header)))
                              (plist-get raw-request :headers) "\n")))
                 (trace
                  (if-let* ((body (plist-get raw-request :body)))
                      (http-server--prefix-lines
                       "> "
                       (concat "\n"
                               (http-server--log-fill (http-server--log-escape body))))
                    "No message body")))
               ;; Delete request bytes from buffer to prepare parsing
               ;; pipelined requests or upgraded connection data
               (with-current-buffer (process-buffer proc)
                 (delete-region (point-min) (point))
                 (set-marker (process-mark proc) (point-max)))
               (pcase (http-server--structure-request proc raw-request)
                 ;; Structuring failed
                 (`(,(and status (pred (not keywordp))) . ,context)
                  (http-server--log proc
                    (debug (format "Could not decode request: %s" context)))
                  ;; Reject invalid or disallowed requests
                  (http-server--send-response
                   proc (setq request-id (http-server--begin-response proc nil t))
                   `(:status ,status)))

                 ;; Structuring succeeded
                 (request
                  (setq request-id (http-server--begin-response
                                    proc request (http-server--connection-close-p
                                                  (plist-get request :headers))))
                  (cond*
                   ;; Any request could be an Upgrade request, so check that first
                   ((bind-and* (_ (alist-get 'Upgrade (plist-get request :headers)))
                               (on-upgrade (http-server--get proc :on-upgrade))
                               (send-response
                                (lambda (response)
                                  (http-server--send-response
                                   proc request-id response
                                   :upgrade (pcase (plist-get response :status)
                                              (101 t)
                                              ('Switching-Protocols t)
                                              ((and (pred stringp)
                                                    (pred (string-prefix-p "101 "))) t)))))
                               (_ (let ((upgrade-decision (funcall on-upgrade proc request send-response)))
                                    (not (eq upgrade-decision 'decline)))))
                    t)
                   ((bind-and* (on-request (http-server--get proc :on-request)))
                    (funcall on-request request
                             (lambda (response)
                               (http-server--send-response proc request-id response))))
                   (t
                    (http-server--send-response proc request-id '(:status Not-Found)))))))))
        ;; Stop errors from escaping a server running in the
        ;; background unless `debug-on-error'
        ((debug error) nil)))))

(defun http-server--request-sentinel (proc event)
  "Handle PROC receiving an EVENT."
  (unless (string-prefix-p "open" event)
    ;; Either connection closed or timeout
    (http-server--log proc (trace (format "Process event: %s" (string-trim event))))
    (http-server--close-connection proc)))

;;; HTTP parsing

(defconst http-server--request-line-regexp
  (rx-let ((token (one-or-more (or ?! ?# ?$ ?% ?& ?' ?*
                                   ?+ ?- ?. ?^ ?_ ?` ?| ?~
                                   digit (any "a-z" "A-Z")))))
    (rx (group-n 1 token)
        ?\s
        (group-n 2 (one-or-more (not ?\s)))
        ?\s
        "HTTP/1."
        (group-n 3 (any ?0 ?1))
        ?\r?\n))
  "Regexp matching valid request lines.")

(defconst http-server--header-line-regexp
  (rx-let ((ows (* (any ?\s ?\t)))
           ;; RFC 9110 §5.5 also allows obs-text, but only for
           ;; backwards compatibility
           (field-vchar (any (?\x21 . ?\x7E)))
           ;; This is a different formulation of the syntax in RFC
           ;; 9110 §5.5 to prevent exponential matching time on
           ;; invalid values such as aaaa...aaa\xff.
           (field-content (seq field-vchar (* ows field-vchar)))
           (token (one-or-more (or ?! ?# ?$ ?% ?& ?' ?*
                                   ?+ ?- ?. ?^ ?_ ?` ?| ?~
                                   digit (any "a-z" "A-Z")))))
    (rx (group-n 1 token)
        ":" ows
        ;; The trailing OWS is inside the optional group, because
        ;; adjacent leading and trailing OWS around an empty value
        ;; would make matching time quadratic on invalid values
        (opt (group-n 2 field-content) ows)
        ?\r?\n))
  "Regexp matching valid header lines.")

(defconst http-server--chunk-regexp
  (rx-let ((chunk-size (one-or-more hex-digit))
           (bws (* (any ?\s ?\t))))
    (rx (group-n 1 chunk-size)
        ;; Ignore chunk extensions
        (opt bws ?\; (* (not (any "\r\n"))))
        ?\r?\n))
  "Regexp matching a Transfer-Encoding chunk.")

(cl-defstruct (http-server--parse-state
               (:constructor http-server--make-parse-state))
  "Intermediate request parser state.

The parser resumes from this state after each request chunk arrives to
guarantee linear parsing time."
  (scanned (point-min) :documentation
           "Buffer position up to which the head or chunk size line end was searched.")
  (head nil :documentation
        "The plist (:method :target :headers) once the headers are parsed.")
  (body-start nil :documentation
              "Buffer position of the first byte after the header section.")
  (body-length nil :documentation
               "Length of the body if announced by Content-Length.")
  (next-chunk nil :documentation
              "Buffer position of the next chunk size line of a chunked body.")
  (chunk-data nil :documentation
              "Buffer positions (START . END) of the data of the next chunk.

This is computed from the information in a parsed chunk size line.")
  (chunks nil :documentation
          "Data of the chunks received so far, last chunk first."))

(defvar-local http-server--parse-state nil
  "The `http-server--parse-state' of the request being received.")

(defun http-server--parse-http-request ()
  "Parse the current buffer as an HTTP request.

Returns:
  \\='incomplete        -- more data needed
  (STATUS . CONTEXT) -- parse error; STATUS is a symbol denoting an HTTP
                        status code, CONTEXT a string
  plist              -- (:method METHOD :target TARGET :headers HEADERS
                        :body BODY); point is after the last consumed byte

METHOD is the request method as a string.  TARGET is the request target
as a unibyte string.  HEADERS is an alist of (NAME . VALUE) headers,
where both NAME and VALUE consist of visible ASCII characters.  BODY is
an optional unibyte string, only present if the request has a message
body.

Parsing starts at (point-min) and resumes where it left off after an
\\='incomplete parse, when more content has been appended to the buffer.
After a successful parse, the next one will start at (point-min) again."
  (let* (;; RFC 9112 §2.3: The HTTP name is case-sensitive
         (case-fold-search nil)
         (state (or http-server--parse-state
                    (setq http-server--parse-state
                          (http-server--make-parse-state))))
         (result
          (catch 'result
            (unless (http-server--parse-state-head state)
              ;; An incomplete and an invalid head are only
              ;; distinguishable once the end of the header section
              ;; has arrived
              (goto-char (max (point-min)
                              (- (http-server--parse-state-scanned state) 3)))
              (unless (search-forward "\r\n\r\n" nil t)
                (setf (http-server--parse-state-scanned state) (point-max))
                (throw 'result 'incomplete))
              (goto-char (point-min))

              (let (method target version-decimal headers)
                ;; Parse request line
                (unless (looking-at http-server--request-line-regexp)
                  (throw 'result '(Bad-Request . "Invalid request line")))
                (setq method (match-string 1)
                      target (match-string 2)
                      version-decimal (match-string 3))
                (unless (string-equal version-decimal "1")
                  (throw 'result '(HTTP-Version-Not-Supported . "Unsupported version HTTP/1.0")))
                (goto-char (match-end 0))

                ;; Parse headers
                (while (looking-at http-server--header-line-regexp)
                  (push `(,(match-string 1) . ,(or (match-string 2) "")) headers)
                  (goto-char (match-end 0)))
                (unless (looking-at "\r\n")
                  ;; Whatever we are looking at is neither a valid header line
                  ;; nor the end of the header section
                  (throw 'result '(Bad-Request . "Invalid header")))
                (setq headers (nreverse headers))
                (goto-char (match-end 0))
                (setf (http-server--parse-state-body-start state) (point))

                ;; Decide how to read the body
                (let* ((content-lengths
                        (cl-loop for (name . value) in headers
                                 when (string-equal-ignore-case name "Content-Length")
                                 collect value))
                       (transfer-encodings
                        (cl-loop for (name . value) in headers
                                 when (string-equal-ignore-case name "Transfer-Encoding")
                                 collect value))
                       (content-length (car content-lengths))
                       (transfer-encoding (car transfer-encodings)))
                  (cond
                   ;; Ambiguous content lengths and transfer encodings are invalid
                   ((cdr content-lengths)
                    (throw 'result '(Bad-Request . "Multiple Content-Length headers")))
                   ((cdr transfer-encodings)
                    (throw 'result '(Bad-Request . "Multiple Transfer-Encoding headers")))
                   ;; These are incompatible
                   ((and content-length transfer-encoding)
                    (throw 'result
                           '(Bad-Request . "Content-Length and Transfer-Encoding are incompatible")))
                   ;; Fixed-length body
                   (content-length
                    (unless (string-match-p "\\`[[:digit:]]+\\'" content-length)
                      (throw 'result '(Bad-Request . "Invalid Content-Length")))
                    (setf (http-server--parse-state-body-length state)
                          (string-to-number content-length)))
                   ;; Transfer-Encoding
                   (transfer-encoding
                    (unless (string-equal-ignore-case transfer-encoding "chunked")
                      (throw 'result '(Not-Implemented . "Unsupported Transfer-Encoding")))
                    (setf (http-server--parse-state-next-chunk state) (point)
                          headers (assoc-delete-all "Transfer-Encoding" headers
                                                    #'string-equal-ignore-case))))
                  (setf (http-server--parse-state-head state)
                        `( :method ,method
                           :target ,target
                           :headers ,headers)))))

            ;; Parse the message body
            (let ((head (http-server--parse-state-head state))
                  (buffer-end (point-max)))
              (cond
               ;; Fixed-length body
               ((http-server--parse-state-body-length state)
                (let* ((body-start (http-server--parse-state-body-start state))
                       (body-end (+ body-start (http-server--parse-state-body-length state))))
                  (when (< buffer-end body-end)
                    (throw 'result 'incomplete))
                  (goto-char body-end)
                  `(,@head :body ,(buffer-substring body-start body-end))))
               ;; Chunked body
               ((http-server--parse-state-next-chunk state)
                (while t
                  (unless (http-server--parse-state-chunk-data state)
                    (let ((line-start (http-server--parse-state-next-chunk state)))
                      ;; Only search data that arrived since the last
                      ;; attempt and match the regex only once the
                      ;; line terminator has arrived
                      (goto-char (max line-start
                                      (1- (http-server--parse-state-scanned state))))
                      (unless (search-forward "\r\n" nil t)
                        (setf (http-server--parse-state-scanned state) (point-max))
                        (throw 'result 'incomplete))
                      (goto-char line-start)
                      (unless (looking-at http-server--chunk-regexp)
                        (throw 'result '(Bad-Request . "Invalid chunk size")))
                      (setf (http-server--parse-state-chunk-data state)
                            (cons (match-end 0)
                                  (+ (match-end 0)
                                     (string-to-number (match-string 1) 16))))))
                  (pcase-let ((`(,chunk-start . ,chunk-end)
                               (http-server--parse-state-chunk-data state)))
                    ;; Wait for the chunk data and the CRLF after it
                    (when (> (+ chunk-end 2) buffer-end)
                      (throw 'result 'incomplete))
                    (when (= chunk-start chunk-end)
                      ;; Chunked trailer sections seem like an exotic HTTP feature
                      (goto-char chunk-start)
                      (unless (looking-at "\r\n")
                        (throw 'result '(Not-Implemented . "Chunked trailer sections not supported")))
                      (goto-char (match-end 0))
                      (throw 'result
                             `(,@head :body ,(apply #'concat
                                                    (reverse (http-server--parse-state-chunks
                                                              state))))))
                    (push (buffer-substring chunk-start chunk-end)
                          (http-server--parse-state-chunks state))
                    (goto-char chunk-end)
                    (unless (looking-at "\r\n")
                      (throw 'result '(Bad-Request . "Chunk data exceeds declared length")))
                    ;; Resume after this chunk
                    (setf (http-server--parse-state-next-chunk state) (match-end 0)
                          (http-server--parse-state-chunk-data state) nil))))
               ;; No body announced, so the head is the request
               (t head))))))
    (unless (eq result 'incomplete)
      (setq http-server--parse-state nil))
    result))

(defconst http-server--origin-form-regexp
  (rx-let ((unreserved (any (?a . ?z) (?A . ?Z) digit ?- ?. ?_ ?~))
           (pct-encoded (seq ?% hex-digit hex-digit))
           (sub-delims (any ?! ?$ ?& ?' ?\( ?\) ?* ?+ ?, ?\; ?=))
           (pchar (or unreserved pct-encoded sub-delims ?: ?@))
           (segment (zero-or-more pchar))
           (absolute-path (one-or-more ?/ segment))
           (query (zero-or-more (or pchar ?/ ??))))
    (rx string-start (group-n 1 absolute-path) (optional ?? (group-n 2 query)) string-end))
  "Regexp matching HTTP request targets in origin-form.")

(defun http-server--structure-request (proc request)
  "Convert a parsed REQUEST into the structure for request handlers.

Verify methods and headers against SERVER.

Add the connection PROC to the request as an escape hatch."
  (cond*
   ((bind* (method (gethash (plist-get request :method)
                            (http-server--get proc :known-methods)))))
   ;; RFC 9110 §9.1: 501 for unrecognized methods
   ((not method) '(Not-Implemented . "Unknown method"))
   ((bind* (target (http-server--split-origin-form-target (plist-get request :target)))))
   ((not target) '(Bad-Request . "Request target not in origin-form"))
   ((bind* (headers (http-server--structure-headers proc (plist-get request :headers)))))
   ;; The failure if the Host header is missing or not allowed
   ((http-server--check-host proc headers))
   (t `( :method ,method
         :path ,(car target)
         :query ,(cdr target)
         :headers ,headers
         :body ,(plist-get request :body)
         :connection ,proc))))

(defun http-server--structure-headers (proc headers)
  "Convert the names of known headers in the alist HEADERS to symbols.

Unknown headers might be interned, kept or dropped, depending on the
:unknown-header-function of PROC."
  (let ((known-headers (http-server--get proc :known-headers))
        (unknown-header-function (http-server--get proc :unknown-header-function)))
    (cl-loop for (name . value) in headers
             for key = (or (gethash (downcase name) known-headers)
                           (funcall unknown-header-function name))
             when key collect (cons key value))))

(defconst http-server--host-regexp
  (rx string-start
      (group-n 1 (or (seq ?\[ (one-or-more (not ?\])) ?\])
                     (zero-or-more (not ?:))))
      (optional ?: (zero-or-more digit))
      string-end)
  "Regexp matching a Host header value, with the host in group 1.

The host is a reg-name, an IPv4 address or an IPv6 literal in brackets,
followed by an optional port, see Section 7.2 of RFC 9110.")

(defconst http-server--rebinding-safe-host-regexp
  (rx string-start
      (or
       ;; IPv4
       (seq (one-or-more digit) (= 3 ?. (one-or-more digit)))
       ;; IPv6
       (seq ?\[ (one-or-more (any hex-digit ?: ?.)) ?\])
       ;; RFC 6761 §6.3 reserves localhost and its subdomains for
       ;; loopback addresses, also as absolute names with a final dot
       (seq (zero-or-more (one-or-more (any alnum ?- ?_)) ?.) "localhost" (optional ?.)))
      string-end)
  "Regexp matching lowercase hosts that are safe from DNS rebinding.")

(defun http-server--check-host (proc headers)
  "Return nil if HEADERS name a host that PROC allows.

Otherwise return a failure (STATUS . CONTEXT) for the response.  HEADERS
is the alist of structured headers of the request.  RFC 9112 Section 3.2
requires exactly one Host header."
  (let ((hosts (cl-loop for (name . value) in headers
                        when (eq name 'Host) collect value)))
    (cond*
     ((not (length= hosts 1))
      '(Bad-Request . "Not exactly one Host header"))
     ((bind* (allowed (http-server--get proc :allowed-hosts))))
     ((eq allowed t) nil)
     ;; Bindings for the remaining clauses
     ((bind* (value (car hosts))
             ;; The host without the port, nil if VALUE is malformed
             (host (and (string-match http-server--host-regexp value)
                        (downcase (match-string 1 value))))))
     ((and host (string-match-p http-server--rebinding-safe-host-regexp host)) nil)
     ((member host allowed) nil)
     (t `(Misdirected-Request . ,(format "Host %s not allowed" value))))))

(defun http-server--split-origin-form-target (target)
  "Split an HTTP request TARGET in origin-form into path and query.

This is the usual \"/path?query\" form for any non-proxy HTTP server as
described in Section 3.2.1 of RFC 9112.

Return (PATH . QUERY) or nil if TARGET is not in origin-form.  PATH and
QUERY are the raw, percent-encoded components.  QUERY is nil if TARGET
has no \"?\"."
  (when (string-match http-server--origin-form-regexp target)
    (cons (match-string 1 target) (match-string 2 target))))

;;; HTTP responses

(defun http-server--signal-client-disconnected (proc &optional err)
  "Signal `http-server-client-disconnected' for PROC caused by ERR."
  (signal 'http-server-client-disconnected
          (cons (format "Client %s:%d disconnected"
                        (process-contact proc :host)
                        (process-contact proc :service))
                (and err (list err)))))

(defun http-server--signal-server-closed ()
  "Signal that sending failed because the server has closed the connection."
  (signal 'http-server-error
          (list "Cannot send after the server closed the connection.")))

(defun http-server--process-send-string (proc string)
  "Send STRING to network process PROC.

Signal `http-server-client-disconnected' if sending fails because the
client has closed or reset the connection and `http-server-error' if the
server has closed it."
  (condition-case err
      (process-send-string proc string)
    (error
     (cond
      ((not (eq (process-type proc) 'network))
       (signal (car err) (cdr err)))
      ((http-server--get proc :closed-by-server)
       (http-server--signal-server-closed))
      ;; Emacs closes the process itself on EPIPE
      ((eq (process-status proc) 'closed)
       (http-server--signal-client-disconnected proc err))
      ;; For example ECONNRESET after the client closed the connection
      ;; with unread data
      ((eq (car err) 'file-error)
       ;; The connection is dead, so close it like Emacs does on EPIPE
       (delete-process proc)
       (http-server--signal-client-disconnected proc err))
      (t
       (signal (car err) (cdr err)))))))

(cl-defun http-server--send-response (proc request-id response &key upgrade)
  "Send an HTTP RESPONSE to the request REQUEST-ID on PROC.

RESPONSE is a plist (:status STATUS :headers HEADERS :body BODY) where
STATUS is either a full status line like \"200 OK\", a symbol denoting
an HTTP status or a numerical HTTP status code.  HEADERS is an alist of
\(NAME . VALUE) pairs where NAME is a known header symbol or a string and
VALUE is a string.  BODY is nil, a string, which is encoded as UTF-8 if
it is multibyte, or a function (funcall BODY SEND-CHUNK) that streams
the body, see `http-server-start'.

If UPGRADE is non-nil, leave the connection to the upgrade handler after
the response, for example to switch protocols after 101 Switching
Protocols.

Signal an error if PROC is not awaiting a response to REQUEST-ID.  Any
other error aborts the response, see `http-server--handle-error'."
  (let ((current-id (http-server--get proc :request-id)))
    (cond
     ((not (eql request-id current-id))
      (signal 'http-server-error
              (list (format "Cannot send-response to request %d while handling request %d."
                            request-id current-id))))
     ((not (eq (http-server--get proc :state) 'awaiting-response))
      (signal 'http-server-error
              (list (format "Cannot send-response to request %d twice." request-id))))))
  ;; Asynchronous responses are potentially outside of the error
  ;; handler in `http-server--process-request', so establish a new one
  (handler-bind
      (((error quit) (lambda (err) (http-server--handle-error proc request-id err))))
    (http-server--write-response proc response :upgrade upgrade)))

(defconst http-server--status-line-regexp
  (rx string-start (= 3 digit) (opt ?\s (* (not (any (?\0 . ?\x08) (?\n . ?\x1f) ?\x7f)))) string-end)
  "Regexp matching valid status lines without the HTTP version.")

(defconst http-server--field-value-regexp
  (rx string-start (* (not (any (?\0 . ?\x08) (?\n . ?\x1f) ?\x7f))) string-end)
  "Regexp matching header field values without line breaks.")

(defun http-server--parse-response-headers (proc headers)
  "Return the response HEADERS in canonical form.

Like request headers in `http-server--structure-headers', string names
of known headers of PROC become their canonical symbol, e.g.
`Content-Length', so that they can be compared with `eq'.  Other names
must be known symbols or token strings.  Signal `http-server-error' for
invalid names, values with control characters that could split the
response, and response framing headers, to make sure they do not mess
with the ones the server computes."
  (cl-loop
   with known-symbols = (http-server--get proc :known-header-symbols)
   with known-headers = (http-server--get proc :known-headers)
   for (name . value) in headers
   for key = (cond
              ((gethash name known-symbols) name)
              ((stringp name)
               (unless (string-match-p http-server--field-name-regexp name)
                 (signal 'http-server-error (list (format "Invalid header name %S" name))))
               (gethash (downcase name) known-headers name))
              (t
               (signal 'http-server-error
                       (list (if-let* (((symbolp name))
                                       (known (gethash (downcase (symbol-name name))
                                                       known-headers)))
                                 (format "Unknown header %s, did you mean %s?" name known)
                               (format "Unknown header %S, pass it in :extra-headers or as a string"
                                       name))))))
   do (when (memq key '(Content-Length Transfer-Encoding))
        (signal 'http-server-error
                (list (format "Header %s is reserved for the server" key))))
   do (unless (and (stringp value)
                   (string-match-p http-server--field-value-regexp value))
        (signal 'http-server-error
                (list (format "Invalid value %S for header %s" value key))))
   collect (cons key value)))

(cl-defun http-server--write-response (proc response &key upgrade)
  "Write RESPONSE to PROC without checking the state or handling errors.

See `http-server--send-response' for RESPONSE and UPGRADE."
  (let* ((status (if response (or (plist-get response :status) 'OK) 'Not-Found))
         (headers (plist-get response :headers))
         (body (plist-get response :body))
         (exchange (http-server--get proc :exchange))
         ;; Resolve status to a status line string
         (status-line (if (stringp status)
                          status
                        (gethash status (http-server--get proc :known-statuses)))))
    (unless status-line
      (signal 'http-server-error
              (list (format "Unknown status %s. Pass a full status line such as \"418 I'm a teapot\" for non-standard status codes."
                            status))))
    ;; Status lines from :known-statuses are valid, but
    ;; handler-provided ones could split the response
    (when (and (stringp status)
               (not (string-match-p http-server--status-line-regexp status)))
      (signal 'http-server-error (list (format "Invalid status line %S" status))))

    ;; Parse into a canonical representation, so that the header
    ;; checks below can rely on canonical symbol names
    (setq headers (http-server--parse-response-headers proc headers))

    (let ((status-code (and status-line (string-to-number status-line)))
          (close (and (not upgrade)
                      (or (http-server--exchange-close exchange)
                          (http-server--connection-close-p headers)))))
      ;; RFC 9112 §9.6: A server that closes the connection should send
      ;; the close option, which contradicts keep-alive
      (when close
        (let ((options (seq-remove
                        (lambda (option) (member-ignore-case option '("close" "keep-alive")))
                        (http-server--header-tokens headers 'Connection))))
          (setq headers (cons `(Connection . ,(string-join (cons "close" options) ", "))
                              (assq-delete-all 'Connection headers)))))
      (setf (http-server--exchange-close exchange) close)

      ;; Interim responses would end the exchange before the final
      ;; response, and 101 is only final when upgrading
      (when (and (<= 100 status-code 199) (not (and upgrade (= status-code 101))))
        (signal 'http-server-error
                (list (format "Cannot send interim response %s" status-line))))

      ;; RFC 9112 §6.3 & §15.3.6: These responses MUST not generate content.
      (when (and body (memql status-code '(101 204 205 304)))
        (signal 'http-server-error
                (list (format "A %s response cannot have a body" status-line))))

      ;; Validate body and add implied headers
      (cond
       ;; RFC 9112 §6.3: These responses end after the header section.
       ;; RFC 9110 §8.6: A server MUST NOT send Content-Length in 1xx
       ;; and 204 responses, and in 304 responses it would have to
       ;; describe the selected representation instead of the empty
       ;; body.
       ;; RFC 9110 §15.3.6: 205 responses have no content, but unlike
       ;; the others they need framing, i.e. Content-Length: 0
       ((memql status-code '(101 204 304)))
       ((stringp body)
        (setq body (http-server--maybe-encode-utf-8 body))
        (setq headers (cons `(Content-Length . ,(number-to-string (length body))) headers)))
       ((functionp body)
        (setq headers (cons `(Transfer-Encoding . "chunked") headers)))
       ((null body)
        (setq headers (cons `(Content-Length . "0") headers)))
       (t
        (signal 'http-server-error
                (list (if (symbolp body)
                          (format "Body function %S is not defined" body)
                        (format "Body must be nil, a string or a function, not of type %s"
                                (type-of body)))))))

      ;; RFC9110: An origin server with a clock MUST generate a Date header field.
      (unless (assq 'Date headers)
        (let ((system-time-locale "C"))
          (setq headers (cons (cons 'Date (format-time-string "%a, %d %b %Y %T GMT" nil t))
                              headers))))

      ;; Build and send the response header
      (let* ((header-lines (cl-loop for (name . value) in headers
                                    nconc (list (if (symbolp name) (symbol-name name) name)
                                                ": " value "\r\n")))
             (response-header (apply #'concat "HTTP/1.1 " status-line "\r\n"
                                     (append header-lines '("\r\n")))))
        (http-server--process-send-string proc response-header)
        (if upgrade
            ;; The connection belongs to the upgrade handler now, so
            ;; the request cannot be aborted anymore
            (setf (http-server--get proc :state) 'upgraded
                  (http-server--get proc :exchange) nil)
          (setf (http-server--get proc :state) 'headers-sent))
        (http-server--log proc
          (info (format "< %s" status-line))
          (debug
           (http-server--prefix-lines
            "< "
            (mapconcat (lambda (h) (http-server--log-escape
                                    (format "%s: %s" (car h) (cdr h))))
                       headers "\n")))
          (trace
           (cond
            ((stringp body)
             (http-server--prefix-lines
              "< "
              (concat "\n" (http-server--log-fill (http-server--log-escape body)))))
            ((functionp body) "Asynchronous message body")
            (t "No message body")))))

      (cond
       ;; RFC 9110 §9.3.2: The response to HEAD has the headers of the
       ;; GET response but no body
       ((eq (plist-get (http-server--exchange-request exchange) :method) 'HEAD)
        (unless upgrade (http-server--finalize-response proc)))
       ((stringp body)
        (http-server--process-send-string proc body)
        (unless upgrade (http-server--finalize-response proc)))
       ((functionp body)
        (funcall body (apply-partially #'http-server--send-chunk
                                       proc (http-server--get proc :request-id))))
       (t
        (unless upgrade (http-server--finalize-response proc)))))))

(cl-defun http-server--send-chunk (proc request-id chunk &key last)
  "Send CHUNK of the response to request REQUEST-ID on PROC.

The response is sent with chunked transfer encoding.

If LAST is non-nil, finalize the response after CHUNK.  Otherwise, keep
it open for further chunks.

Errors are only signaled to the caller.  Unlike in
`http-server--send-response', there is no error response to send,
because the headers have already been sent, and a failed send has
already closed the connection."
  (cl-check-type chunk string)
  (let ((current-id (http-server--get proc :request-id)))
    (when-let* ((message
                 (cond
                  ((not (eql request-id current-id))
                   (format "Cannot send-chunk to request %d while handling request %d."
                           request-id current-id))
                  ((not (eq (http-server--get proc :state) 'headers-sent))
                   (format "Cannot send-chunk to the finalized response to request %d."
                           request-id)))))
      (setq message (concat message " Pass :last t only with the final chunk."))
      (http-server--log proc
        (error message))
      (signal 'http-server-error (list message))))
  (setq chunk (http-server--maybe-encode-utf-8 chunk))
  ;; An empty chunk would be the last-chunk marker, so skip it
  (unless (length= chunk 0)
    (http-server--log proc
      (trace
       (http-server--prefix-lines
        "< "
        (http-server--log-fill (http-server--log-escape chunk)))))
    (http-server--process-send-string
     proc (format "%x\r\n%s\r\n" (length chunk) chunk)))
  (when last
    ;; Send the last-chunk marker and final CRLF
    (http-server--process-send-string proc "0\r\n\r\n")
    (http-server--finalize-response proc)))

;;; Utilities

(defun http-server--decode-utf-8 (bytes)
  "Decode the unibyte string BYTES from UTF-8, or return nil if it is invalid."
  ;; `utf-8-unix' keeps CR and CRLF line breaks unchanged.  Invalid
  ;; bytes are decoded into values greater than #x10FFFF, the largest
  ;; Unicode point.
  (let ((decoded (decode-coding-string bytes 'utf-8-unix)))
    ;; Check if any bytes were decoded to something other than valid
    ;; Unicode characters
    (unless (string-match-p (rx (any (#x110000 . #x3fffff))) decoded)
      decoded)))

(defun http-server--maybe-encode-utf-8 (string)
  "Encode STRING as UTF-8 if it is multibyte."
  (if (multibyte-string-p string)
      (encode-coding-string string 'utf-8-unix)
    string))

(defun http-server--percent-decode (string)
  "Decode the percent-encoded UTF-8 STRING.

Signal `http-server-bad-request' if the encoded bytes are not valid
UTF-8."
  ;; `url-unhex-string' takes quadratic time in the number of escapes
  (let ((bytes (replace-regexp-in-string
                (rx "%" hex-digit hex-digit)
                (lambda (escape)
                  (byte-to-string (string-to-number (substring escape 1) 16)))
                string t t)))
    (or (http-server--decode-utf-8 bytes)
        (signal 'http-server-bad-request
                (list (format "Invalid UTF-8 in percent-encoded %S" string))))))

(defun http-server-decode-path (path)
  "Decode the raw request PATH into a list of segments.

Split PATH at each \"/\" and decode each segment from percent-encoded
UTF-8, so that an encoded \"%2F\" stays part of its segment.  For
example, \"/files/a%2Fb/\" decodes to (\"files\" \"a/b\" \"\") and \"/\"
to (\"\").

Signal `http-server-bad-request' if a segment is not valid UTF-8."
  (mapcar #'http-server--percent-decode (cdr (split-string path "/"))))

(defun http-server-decode-query (query)
  "Decode the raw request QUERY into an alist of (NAME . VALUE).

Decode QUERY as application/x-www-form-urlencoded: split it at \"&\",
split each segment at the first \"=\", and decode both parts from
percent-encoded UTF-8 after replacing \"+\" with a space.  A parameter
without \"=\" has the value \"\".  The alist has the parameters in the
same order as in QUERY and repeated parameters produce multiple entries.
QUERY may be nil.

Signal `http-server-bad-request' if a name or value is not valid UTF-8."
  ;; WHATWG URL Standard §5.1
  (cl-flet ((decode (part) (http-server--percent-decode (string-replace "+" " " part))))
    (mapcar (lambda (field)
              (let ((sep (string-search "=" field)))
                (cons (decode (substring field 0 sep))
                      (if sep (decode (substring field (1+ sep))) ""))))
            (split-string (or query "") "&" t))))

(cl-defun http-server-url (server &optional (path "/") &key (protocol "http"))
  "Return the URL of PATH on SERVER with PROTOCOL."
  (let ((host (http-server--uri-host (http-server--get server :server-name)))
        (port (http-server-port server))
        (path (if (string-prefix-p "/" path) path (concat "/" path))))
    (url-encode-url (format "%s://%s:%d%s" protocol host port path))))

(defun http-server-port (server)
  "Return the port number that SERVER listens on."
  (process-contact server :service))

(defun http-server-log-buffer (server)
  "Return the log buffer of SERVER."
  (http-server--get server :log-buffer))

;;; Symbol lookup

(declare-function Info-find-file "info" (filename &optional noerror no-pop-to-dir))
(declare-function info-lookup-maybe-add-help "info-look" (&rest arg))
(declare-function info-lookup->topic-value "info-look" (topic))
(declare-function info-lookup-reset "info-look" ())

;; Make `info-lookup-symbol' find our functions and variables in Elisp
;; buffers via a pseudo mode in `emacs-lisp-mode's other-modes, like
;; tramp-integration.el
(with-eval-after-load 'info-look
  ;; `info-lookup' pauses for a second per index node if we register
  ;; the manual but the user has not actually installed it
  (when (Info-find-file "http-server" t)
    (info-lookup-maybe-add-help
     :mode 'http-server-info-lookup-mode :topic 'symbol
     ;; Lisp symbol characters, copied from info-look's
     ;; `emacs-lisp-mode' entry
     :regexp "[^][()`'‘’,\" \t\n]+"
     :doc-spec '(("(http-server)Function Index" nil "^ -+ .*: " "\\( \\|$\\)")
                 ("(http-server)Variable Index" nil "^ -+ .*: " "\\( \\|$\\)")))
    ;; (nth 5 entry) is the other-modes list of a mode entry
    (dolist (entry (info-lookup->topic-value 'symbol))
      (when (and (or (eq (car entry) 'emacs-lisp-mode)
                     (memq 'emacs-lisp-mode (nth 5 entry)))
                 (not (memq 'http-server-info-lookup-mode (nth 5 entry))))
        (push 'http-server-info-lookup-mode (nth 5 entry))))
    (info-lookup-reset)))

(provide 'http-server)
;;; http-server.el ends here
