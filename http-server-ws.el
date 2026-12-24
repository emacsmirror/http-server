;;; http-server-ws.el --- WebSocket support for http-server.el -*- lexical-binding: t -*-

;; Author: Marten Lienen <ml@martenlienen.com>
;; URL: https://codeberg.org/martenlienen/http-server.el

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

;; WebSocket (RFC 6455) support for http-server.el.  This module
;; implements the WebSocket protocol upgrade and data framing on top
;; of http-server.el's TCP connection infrastructure.  After a
;; successful HTTP upgrade handshake, the connection's process filter
;; is switched to `http-server-ws--filter', which parses WebSocket
;; frames, handles control frames (ping/pong/close), and reassembles
;; fragmented messages.
;;
;; Public API:
;;   `http-server-ws-upgrade-handler' -- Create an :on-upgrade handler
;;   `http-server-ws-send'            -- Send a text or binary message
;;   `http-server-ws-ping'            -- Send a ping frame
;;   `http-server-ws-close'           -- Initiate a clean close handshake
;;
;; See RFC 6455 for the complete WebSocket specification.
;;
;; In general, WebSockets try to stay close to the browser behavior:
;; - sending messages or pings on a closing WebSocket does not error
;;   to simplify handler code, which would otherwise have to worry
;;   about the connection closing while sending.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'http-server)

(define-error 'http-server-ws-error "http-server-ws" 'http-server-error)

(defconst http-server-ws--guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
  "WebSocket GUID used in the opening handshake per RFC 6455 §1.3.")

;;; §4: Opening Handshake

(defun http-server-ws--accept-key (client-key)
  "Compute Sec-WebSocket-Accept from CLIENT-KEY per RFC 6455 §4.2.2."
  (let ((hash (sha1 (concat client-key http-server-ws--guid) nil nil t)))
    (base64-encode-string hash t)))

(cl-defun http-server-ws-upgrade-handler (on-websocket &key async allowed-origins)
  "Return an upgrade handler for use as :on-upgrade in `http-server-start'.

The returned handler is a function of three arguments (CONNECTION
REQUEST SEND-RESPONSE) as required by the :on-upgrade calling
convention.  It validates the WebSocket handshake and, if valid, calls
ON-WEBSOCKET.  Requests that do not ask for an upgrade to WebSocket,
but, for example, for HTTP/2 instead, are declined, so :on-request
handles them.

ALLOWED-ORIGINS is a list of additional origins such as
\"https://example.com\" whose web pages may connect.  Otherwise, pages
from origins other than the server itself get 403 Forbidden.  Set to t
to accept any origin, for example to have ON-WEBSOCKET check the Origin
header itself.

ON-WEBSOCKET is called when a valid WebSocket upgrade request arrives.
If ASYNC is nil, it is called as (funcall ON-WEBSOCKET REQUEST) and must
return a RESULT.  If ASYNC is t, it is called as (funcall ON-WEBSOCKET
REQUEST RESPOND) and must (funcall RESPOND RESULT) exactly once, now or
at any later time.

REQUEST is the HTTP request plist with an additional :protocols key with
a list of subprotocol strings from Sec-WebSocket-Protocol headers.

RESULT must be a plist with an :on-message key to accept the upgrade.
If RESULT does not contain :on-message, it is interpreted as a normal
HTTP response plist and the upgrade is rejected.  If it has no :status,
for example because RESULT is nil, the status is 404 Not Found.

Accepted RESULT keys:

:on-message ON-MESSAGE -- Required.  Called as (funcall ON-MESSAGE CONN
TYPE MESSAGE) when a complete message arrives.  TYPE is \\='text or
\\='binary.  For text frames MESSAGE is a decoded multibyte string; for
binary frames it is a unibyte string.  Fragmented messages are
reassembled before delivery.

:on-open ON-OPEN -- Called as (funcall ON-OPEN CONN) immediately after
the protocol has been switched and the connection is ready for WebSocket
traffic.

:on-close ON-CLOSE -- Called as (funcall ON-CLOSE CONN CODE REASON) when
the connection closes, either cleanly or abnormally.  CODE is an integer
WebSocket close code: the code from the client's Close frame, 1005 if
that frame had no code, the code of a protocol error such as 1002 or
1007 if the server failed the connection, or 1006 if the connection
closed without a Close frame from the client.  REASON is a string.

:on-ping ON-PING -- Called as (funcall ON-PING CONN PAYLOAD) after the
library automatically has sent a Pong in response to a client Ping.

:on-pong ON-PONG -- Called as (funcall ON-PONG CONN PAYLOAD) when a Pong
frame arrives, for example in response to `http-server-ws-ping'.

:protocol STRING -- The selected subprotocol.  If non-nil, sent in the
Sec-WebSocket-Protocol response header.  Must be one of the values in
the :protocols list on REQUEST or nil to decline subprotocol
negotiation.  Any other value signals `http-server-ws-error' and sends
500 Internal Server Error."
  (cl-check-type async boolean)
  (unless (http-server--accepts-args-p on-websocket (if async 2 1))
    (signal 'http-server-ws-error
            (list (format (if async
                              "Asynchronous ON-WEBSOCKET must accept 2 arguments, but its arity is %S"
                            "Synchronous ON-WEBSOCKET must accept 1 argument, but its arity is %S.  Pass :async t for asynchronous handlers")
                          (func-arity on-websocket)))))
  (let ((on-websocket (if async
                          on-websocket
                        (lambda (request respond)
                          (funcall respond (funcall on-websocket request))))))
    (lambda (proc request send-response)
      (http-server-ws--handle-upgrade
       proc request on-websocket send-response allowed-origins))))

(define-obsolete-function-alias 'http-server-ws-on-upgrade
  #'http-server-ws-upgrade-handler "0.3.0")

(defun http-server-ws--origin-allowed-p (headers allowed-origins)
  "Return non-nil if a page from the Origin in HEADERS may connect.

ALLOWED-ORIGINS is as in `http-server-ws-upgrade-handler'."
  (let ((origin (alist-get 'Origin headers))
        (host (alist-get 'Host headers)))
    (or (eq allowed-origins t)
        ;; Non-browser clients usually do not send Origin
        (not origin)
        ;; Accept any scheme because a proxy could have terminated TLS
        (member-ignore-case origin `(,(concat "http://" host)
                                     ,(concat "https://" host)
                                     ,@allowed-origins)))))

(defun http-server-ws--check-protocol (proc request protocol)
  "Return PROTOCOL if it is nil or REQUEST on PROC offers it.

Otherwise, abort the response to REQUEST and signal
`http-server-ws-error', because the client would have to fail the
connection (RFC 6455 §4.1)."
  (if (or (null protocol) (member protocol (plist-get request :protocols)))
      protocol
    ;; Asynchronous handlers run outside of the error handler in
    ;; `http-server--process-request'.  Leave the connection alone if a
    ;; handler responds again after the upgrade.
    (handler-bind
        ((error (lambda (err)
                  (when (and (eql (plist-get request :id) (http-server--get proc :request-id))
                             (eq (http-server--get proc :state) 'awaiting-response))
                    (http-server--handle-error proc (plist-get request :id) err)))))
      (signal 'http-server-ws-error
              (list (format "Client did not offer subprotocol %S, only %S"
                            protocol (plist-get request :protocols)))))))

(defun http-server-ws--handle-upgrade
    (proc request on-websocket send-response allowed-origins)
  "Validate the WebSocket handshake in REQUEST on PROC, then upgrade.

ON-WEBSOCKET is the user-supplied callback as an asynchronous
function (REQUEST RESPOND).  To accept the upgrade it must respond with
a plist with at least :on-message.  To reject, it responds with a normal
HTTP response plist.  SEND-RESPONSE is a callback to send an
asynchronous HTTP response, such as 101 Switching Protocols to accept
the WebSocket connection.  ALLOWED-ORIGINS is as in
`http-server-ws-upgrade-handler'.

Return `decline' if REQUEST does not ask for WebSocket, otherwise nil."
  (catch 'http-server-ws--upgrade-done
    (let* ((headers (plist-get request :headers))
           (version (alist-get 'Sec-WebSocket-Version headers))
           (key (alist-get 'Sec-WebSocket-Key headers)))

      ;; Clients such as curl --http2 offer other protocols in normal
      ;; requests and RFC 9110 §7.8 allows ignoring them
      (unless (and (member-ignore-case "websocket" (http-server--header-tokens headers 'Upgrade))
                   (member-ignore-case "upgrade" (http-server--header-tokens headers 'Connection)))
        (throw 'http-server-ws--upgrade-done 'decline))

      ;; RFC 6455 §4.2.1: opening handshake MUST be a GET request
      (when (not (eq (plist-get request :method) 'GET))
        (funcall send-response '(:status Bad-Request))
        (throw 'http-server-ws--upgrade-done nil))

      ;; RFC 6455 §4.2.1: version MUST be 13
      (when (not (equal version "13"))
        (funcall send-response
                 ;; RFC 9110 §15.5.22: 426 MUST be sent with Upgrade
                 '( :status Upgrade-Required
                    :headers ((Upgrade . "websocket")
                              (Connection . "Upgrade")
                              (Sec-WebSocket-Version . "13"))))
        (throw 'http-server-ws--upgrade-done nil))

      ;; Sec-WebSocket-Key must be present
      (when (not key)
        (funcall send-response '(:status Bad-Request))
        (throw 'http-server-ws--upgrade-done nil))

      ;; RFC 6455 §10.2: Verify the origin
      (unless (http-server-ws--origin-allowed-p headers allowed-origins)
        (http-server--log proc
          (info (format "Origin %s not allowed" (alist-get 'Origin headers))))
        (funcall send-response '(:status Forbidden))
        (throw 'http-server-ws--upgrade-done nil))

      (let* ((protocols (http-server--header-tokens headers 'Sec-WebSocket-Protocol))
             (augmented-request (plist-put (copy-sequence request) :protocols protocols))
             (accept-key (http-server-ws--accept-key key))
             (respond
              (lambda (result)
                (if (plist-get result :on-message)
                    (let* ((chosen-protocol
                            (http-server-ws--check-protocol
                             proc augmented-request (plist-get result :protocol)))
                           (response-headers
                            `((Upgrade . "websocket")
                              (Connection . "Upgrade")
                              (Sec-WebSocket-Accept . ,accept-key)
                              ,@(when chosen-protocol
                                  `((Sec-WebSocket-Protocol . ,chosen-protocol))))))
                      (funcall send-response `( :status Switching-Protocols
                                                :headers ,response-headers))
                      (http-server-ws--install proc result))
                  (funcall send-response
                           (if (plist-get result :status)
                               result
                             `(:status Not-Found ,@result)))))))
        (funcall on-websocket augmented-request respond)
        ;; Do not let ON-WEBSOCKET decline by accident
        nil))))

(defmacro http-server-ws--with-error-handling (proc &rest body)
  "Execute BODY and fail WebSocket connection PROC if it signals or quits.

Quits still propagate after closing the connection."
  (declare (indent 1) (debug t))
  (let ((conn (make-symbol "proc")))
    `(let ((,conn ,proc))
       (condition-case nil
           ;; A callback that quits, e.g. from C-g, has lost its
           ;; message, so the connection cannot just continue with the
           ;; next frame
           (handler-bind
               (((error quit) (lambda (err) (http-server-ws--handle-error ,conn err))))
             ,@body)
         ;; Stop errors from escaping a server running in the
         ;; background unless `debug-on-error'
         ((debug error) nil)))))

(defsubst http-server-ws--get (proc key)
  "Return the value of KEY in the WebSocket state of connection PROC.

The state is a plist under the single key `http-server-ws' in the
process plist, like that of `http-server--get'.  This function is a
generalized variable."
  (declare (gv-setter
            (lambda (value)
              (macroexp-let2 nil value value
                `(progn
                   (process-put ,proc 'http-server-ws
                                (plist-put (process-get ,proc 'http-server-ws) ,key ,value))
                   ,value)))))
  (plist-get (process-get proc 'http-server-ws) key))

;; The :state of a WebSocket connection is one of
;;
;; - open: Messages flow in both directions.
;; - closing: The server has sent a close frame with
;;   `http-server-ws-close' and waits for the client's close frame,
;;   dropping any messages that arrive before it.  Pings are still
;;   answered, but :on-message, :on-ping and :on-pong are no longer
;;   called.
;; - closed: The WebSocket connection has ended and nothing is
;;   processed anymore.  `http-server-ws--finish' enters this state
;;   first and only then sends the final close frame, calls :on-close
;;   and closes the TCP connection, because a send that blocks on a
;;   full socket buffer can run the filter and the sentinel.

(defun http-server-ws--install (proc properties)
  "Switch PROC to WebSocket mode using callbacks from PROPERTIES."
  (process-put proc 'http-server-ws
               (list :on-message      (plist-get properties :on-message)
                     :on-open         (plist-get properties :on-open)
                     :on-close        (plist-get properties :on-close)
                     :on-ping         (plist-get properties :on-ping)
                     :on-pong         (plist-get properties :on-pong)
                     :state           'open
                     :fragments       nil
                     :fragment-type   nil))

  (set-process-filter proc #'http-server-ws--filter)
  (set-process-sentinel proc #'http-server-ws--sentinel)

  (http-server-ws--with-error-handling proc
    (when-let* ((on-open (plist-get properties :on-open)))
      (funcall on-open proc))

    ;; Process messages that have already arrived with the handshake
    (http-server-ws--process-frames proc)))

;;; §5: Data Framing

(defun http-server-ws--unmask (payload masking-key)
  "XOR-unmask PAYLOAD using 4-byte MASKING-KEY per RFC 6455 §5.3."
  (let* ((len (length payload))
         (result (make-string len 0)))
    (dotimes (idx len)
      (aset result idx (logxor (aref payload idx) (aref masking-key (% idx 4)))))
    result))

(cl-defun http-server-ws--parse-frame (&key (require-masked t))
  "Parse and validate a WebSocket frame from the current buffer.

Returns:
  \\='incomplete     -- more data needed
  (CODE . REASON) -- protocol violation; CODE is a WebSocket close code
                     and REASON a string for logging
  plist           -- (:fin FIN :opcode OPCODE :payload PAYLOAD)

FIN is t or nil.  OPCODE is an integer.  The PAYLOAD is always returned
unmasked.

When REQUIRE-MASKED is non-nil (the default), unmasked frames are
rejected as a protocol violation per RFC 6455 §5.1.

On success, point is after the last consumed byte."
  (goto-char (point-min))
  (let ((buf-end (point-max)))
    (if (< (- buf-end (point-min)) 2)
        'incomplete
      (let* ((pos (point-min))
             (byte0 (char-after pos))
             (fin (not (zerop (logand byte0 #x80))))
             (rsv (logand byte0 #x70))
             (opcode (logand byte0 #x0f))
             (byte1 (char-after (1+ pos)))
             (masked (not (zerop (logand byte1 #x80))))
             (payload-len-byte (logand byte1 #x7f)))
        ;; Resolve extended payload length, advancing cursor past length bytes.
        (let* ((cursor (+ pos 2))
               (payload-len
                (cond
                 ((= payload-len-byte 126)
                  (if (< (- buf-end cursor) 2)
                      'incomplete
                    (prog1 (logior (ash (char-after cursor) 8)
                                   (char-after (1+ cursor)))
                      (setq cursor (+ cursor 2)))))
                 ((= payload-len-byte 127)
                  (if (< (- buf-end cursor) 8)
                      'incomplete
                    (let ((n 0))
                      (dotimes (i 8)
                        (setq n (logior (ash n 8) (char-after (+ cursor i)))))
                      (setq cursor (+ cursor 8))
                      n)))
                 (t payload-len-byte))))
          (if (eq payload-len 'incomplete)
              'incomplete
            ;; Check we have enough bytes for the optional masking key and payload
            (if (> (+ cursor (if masked 4 0) payload-len) buf-end)
                'incomplete
              (let* ((payload
                      (if masked
                          (let* ((masking-key (buffer-substring cursor (+ cursor 4)))
                                 (cursor      (+ cursor 4)))
                            (prog1 (http-server-ws--unmask
                                    (buffer-substring cursor (+ cursor payload-len))
                                    masking-key)
                              (goto-char (+ cursor payload-len))))
                        (prog1 (buffer-substring cursor (+ cursor payload-len))
                          (goto-char (+ cursor payload-len))))))
                ;; Validate frame constraints per the RFC
                (cond
                 ;; RFC 6455 §5.2: RSV bits MUST be 0 unless an extension is negotiated
                 ((not (zerop rsv))
                  '(1002 . "RSV bits set"))
                 ;; RFC 6455 §5.2: Known opcodes
                 ((not (memq opcode '(#x0 #x1 #x2 #x8 #x9 #xA)))
                  '(1002 . "Unknown opcode"))
                 ;; RFC 6455 §5.1: clients MUST mask all frames
                 ((and require-masked (not masked))
                  '(1002 . "Client frame not masked"))
                 ;; RFC 6455 §5.5: Control frame constraints
                 ((and (>= opcode #x8) (> (length payload) 125))
                  '(1002 . "Control frame payload too large"))
                 ((and (>= opcode #x8) (not fin))
                  '(1002 . "Fragmented control frame"))
                 (t
                  (list :fin fin :opcode opcode :payload payload)))))))))))

(defun http-server-ws--build-frame (opcode payload &optional fragment)
  "Build a server-to-client WebSocket frame.

OPCODE is the frame opcode integer.  PAYLOAD is a unibyte string.
When FRAGMENT is non-nil, the FIN bit is cleared (non-final fragment
frame).  Otherwise the FIN bit is set.  Returns an unibyte string.

Signals `http-server-ws-error' if PAYLOAD exceeds 125 bytes for a
control frame (RFC 6455 §5.5).

Server frames are NOT masked per RFC 6455 §5.1."
  (when (and (>= opcode #x8) (> (length payload) 125))
    (signal 'http-server-ws-error
            (list (format "Control frame payload too large (%d > 125)"
                          (length payload)))))
  (let* ((fin-bit (not fragment))
         (payload-len (length payload))
         ;; Byte 0: FIN bit + opcode
         (byte0 (logior (if fin-bit #x80 #x00) opcode))
         (len-bytes
          (cond
           ((<= payload-len 125)
            (list payload-len))
           ((<= payload-len 65535)
            (list #x7E
                  (ash payload-len -8)
                  (logand payload-len #xff)))
           (t
            (list #x7F
                  ;; 8 bytes big-endian
                  (logand (ash payload-len -56) #xff)
                  (logand (ash payload-len -48) #xff)
                  (logand (ash payload-len -40) #xff)
                  (logand (ash payload-len -32) #xff)
                  (logand (ash payload-len -24) #xff)
                  (logand (ash payload-len -16) #xff)
                  (logand (ash payload-len -8)  #xff)
                  (logand payload-len           #xff)))))
         (header (apply #'unibyte-string byte0 len-bytes)))
    (concat header payload)))

;;; §6: Sending and Receiving Data

(defun http-server-ws--send-frame (proc frame)
  "Send FRAME on PROC.

Return t if successful and nil if the client or the server has already
closed the connection."
  (condition-case err
      (progn
        (http-server--process-send-string proc frame)
        t)
    (http-server-error
     (http-server--log proc
       (debug (format "Discarded frame: %s"
                      (http-server--log-escape (error-message-string err)))))
     nil)))

(defun http-server-ws--handle-error (proc err)
  "Log error ERR in the filter or sentinel of PROC and fail the connection."
  (http-server--log proc
    (error (format "WebSocket error: %s"
                   (http-server--log-escape (error-message-string err))))
    (debug (concat "Backtrace:\n"
                   (http-server--log-backtrace 'http-server-ws--handle-error))))
  (ignore-errors
    (http-server-ws--fail proc 1011 "Internal error")))

(defun http-server-ws--filter (proc chunk)
  "Process filter for WebSocket connections on PROC, receiving CHUNK."
  (http-server-ws--with-error-handling proc
    (http-server--log proc
      (debug (format "WS chunk received: %d bytes" (length chunk))))

    ;; Append chunk to the connection buffer at the process mark
    (when-let* ((buffer (process-buffer proc))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (goto-char (process-mark proc))
        (insert chunk)
        (set-marker (process-mark proc) (point))))

    (http-server-ws--process-frames proc)))

(defun http-server-ws--receiving-p (proc)
  "Return non-nil if frames from PROC should still be processed."
  (and (process-live-p proc)
       (buffer-live-p (process-buffer proc))
       (not (eq (http-server-ws--get proc :state) 'closed))))

(defun http-server-ws--process-frames (proc)
  "Parse and dispatch all WebSocket frames from the buffer of PROC."
  (let ((continue t))
    ;; Callbacks and failures can close the connection while a chunk
    ;; holds more frames, which must then be dropped (RFC 6455
    ;; §7.1.7).
    (while (and continue (http-server-ws--receiving-p proc))
      (pcase (with-current-buffer (process-buffer proc)
               (http-server-ws--parse-frame))
        ('incomplete
         (setq continue nil))
        (`(,(and code (pred numberp)) . ,reason)
         (http-server-ws--fail proc code reason))
        (frame
         (let ((opcode  (plist-get frame :opcode))
               (payload (plist-get frame :payload)))
           (http-server--log proc
             (debug (format "WS frame: opcode=#x%x payload=%d fin=%s"
                            opcode (length payload) (plist-get frame :fin)))
             (trace (http-server--prefix-lines
                     "> "
                     (concat "\n" (http-server--log-fill
                                   (http-server--log-escape payload))))))
           ;; Clear frame from request buffer to prepare for the next one.
           (with-current-buffer (process-buffer proc)
             (delete-region (point-min) (point)))
           (pcase opcode
             ((or #x0 #x1 #x2)
              ;; Drop messages that cross the server's close frame,
              ;; because handlers cannot reply to them anymore.
              (when (eq (http-server-ws--get proc :state) 'open)
                (http-server-ws--handle-data-frame proc frame)))
             (#x8 (http-server-ws--handle-close-frame proc frame))
             (#x9 (http-server-ws--handle-ping proc frame))
             (#xA (http-server-ws--handle-pong proc frame)))))))))

(defun http-server-ws--handle-data-frame (proc frame)
  "Handle a data or continuation FRAME on PROC."
  (catch 'done
    (let* ((opcode (plist-get frame :opcode))
           (fin (plist-get frame :fin))
           (payload (plist-get frame :payload)))

      (pcase opcode
        ;; New text or binary message
        ((or #x1 #x2)
         (when (http-server-ws--get proc :fragments)
           (http-server-ws--fail proc 1002 "Interleaved data frame")
           (throw 'done nil))
         (setf (http-server-ws--get proc :fragment-type) (if (= opcode #x1) 'text 'binary)
               (http-server-ws--get proc :fragments) (list payload)))

        ;; Continuation frame
        (#x0
         (when (not (http-server-ws--get proc :fragments))
           (http-server-ws--fail proc 1002 "Continuation without start")
           (throw 'done nil))
         (push payload (http-server-ws--get proc :fragments))))

      ;; Unless this is the final fragment, wait for more.
      (when fin
        ;; Message complete: reassemble and deliver.
        (let* ((complete-payload
                (apply #'concat (nreverse (http-server-ws--get proc :fragments))))
               (fragment-type (http-server-ws--get proc :fragment-type))
               (on-message (http-server-ws--get proc :on-message))
               (decoded
                (if (eq fragment-type 'text)
                    (if-let* ((valid-utf-8 (http-server--decode-utf-8 complete-payload)))
                        valid-utf-8
                      ;; RFC 6455 §8.1
                      (http-server-ws--fail proc 1007 "Invalid UTF-8")
                      (throw 'done nil))
                  complete-payload)))
          ;; Clear fragment state.
          (setf (http-server-ws--get proc :fragments) nil
                (http-server-ws--get proc :fragment-type) nil)
          (funcall on-message proc fragment-type decoded))))))

(defun http-server-ws--handle-close-frame (proc frame)
  "Handle a close FRAME received on PROC.

Complete the closing handshake if the close code and reason are valid,
and fail the connection otherwise."
  (let ((payload (plist-get frame :payload)))
    ;; Parse optional close code and reason per RFC 6455 §5.5.1.
    (pcase (length payload)
      (0
       ;; RFC 6455 §7.1.5: The close code is considered to be 1005
       (http-server-ws--finish proc 1005 ""))
      (1
       (http-server-ws--fail proc 1002 "Malformed close frame"))
      (_
       (let ((code (logior (ash (aref payload 0) 8) (aref payload 1)))
             (reason (http-server--decode-utf-8 (substring payload 2))))
         (cond
          ((not (http-server-ws--valid-close-code-p code))
           (http-server-ws--fail proc 1002 (format "Invalid close code %d" code)))
          ((not reason)
           ;; RFC 6455 §8.1
           (http-server-ws--fail proc 1007 "Invalid UTF-8 in close reason"))
          (t
           ;; RFC 6455 §5.5.1: An endpoint typically echoes only the code
           (http-server-ws--finish proc code reason :send-reason nil))))))))

(defun http-server-ws--handle-ping (proc frame)
  "Handle a ping FRAME on PROC by sending a pong and calling :on-ping."
  (let* ((payload (plist-get frame :payload))
         (on-ping (http-server-ws--get proc :on-ping)))
    ;; Respond with pong using same payload. RFC 6455 §5.5.3.
    (http-server--log proc
      (debug (format "Pong (%d bytes)" (length payload)))
      (trace (when (length> payload 0)
               (http-server--prefix-lines
                "< "
                (concat "\n" (http-server--log-fill (http-server--log-escape payload)))))))
    (http-server-ws--send-frame proc (http-server-ws--build-frame #xA payload))
    ;; Don't deliver pings when the socket is closing
    (when (and on-ping (eq (http-server-ws--get proc :state) 'open))
      (funcall on-ping proc payload))))

(defun http-server-ws--handle-pong (proc frame)
  "Handle a pong FRAME on PROC by calling :on-pong unless PROC is closing."
  (when-let* (((eq (http-server-ws--get proc :state) 'open))
              (on-pong (http-server-ws--get proc :on-pong)))
    (funcall on-pong proc (plist-get frame :payload))))

;;; §7: Closing the Connection

(defun http-server-ws--valid-close-code-p (code)
  "Return non-nil if CODE is allowed in a close frame.

See RFC 6455 §7.4.1 and §7.4.2, and the IANA WebSocket Close Code Number
Registry, which adds 1012-1014: 1004 is reserved, 1005, 1006 and 1015
must not be sent, 1016-2999 are unassigned, and 3000-4999 are for
libraries, applications and private use."
  (and (integerp code)
       (or (<= 1000 code 1003) (<= 1007 code 1014) (<= 3000 code 4999))))

(defun http-server-ws--close-frame (&optional code reason)
  "Build a close frame with CODE and REASON.

Without CODE, build a close frame without a payload.  Signal
`http-server-ws-error' if REASON is longer than 123 bytes in UTF-8."
  (http-server-ws--build-frame
   #x8 (if code
           (concat (unibyte-string (logand (ash code -8) #xff) (logand code #xff))
                   (encode-coding-string (or reason "") 'utf-8-unix))
         "")))

(cl-defun http-server-ws--finish (proc code reason &key (send-reason t))
  "Close the WebSocket connection PROC with close CODE and REASON.

Send a close frame with CODE, and REASON if SEND-REASON is non-nil,
unless the server has already sent one, then call :on-close and close
the connection.  Do nothing but close the connection if it is already
closed."
  (let ((state (http-server-ws--get proc :state)))
    (unwind-protect
        (unless (eq state 'closed)
          (setf (http-server-ws--get proc :state) 'closed)
          ;; RFC 6455 §7.4.1: 1005 and 1006 must not be sent in a close
          ;; frame
          (when (and (eq state 'open) (/= code 1006))
            (http-server-ws--send-frame
             proc (if (= code 1005)
                      (http-server-ws--close-frame)
                    (http-server-ws--close-frame code (when send-reason reason)))))
          (when-let* ((on-close (http-server-ws--get proc :on-close)))
            (funcall on-close proc code reason)))
      (http-server--close-connection proc))))

(defun http-server-ws--fail (proc code &optional reason)
  "Fail the WebSocket connection on PROC with close CODE and REASON.

Send a close frame unless the server has already sent one, call
:on-close and close the connection right away.  RFC 6455 §7.1.7 forbids
waiting for the client's close frame or processing any further data.  Do
nothing if the connection is already closed."
  (unless (eq (http-server-ws--get proc :state) 'closed)
    (http-server--log proc
      (error (format "WebSocket failure: %d %s" code
                     (http-server--log-escape (or reason "")))))
    (http-server-ws--finish proc code (or reason ""))))

(defun http-server-ws--sentinel (proc event)
  "Sentinel for WebSocket connections on PROC receiving EVENT.

Called when the underlying TCP connection closes or errors.  Unless the
connection is already closed, it closed without a close frame from the
client, so call :on-close with code 1006 (abnormal closure)."
  (http-server-ws--with-error-handling proc
    (unless (string-prefix-p "open" event)
      (http-server--log proc
        (trace (format "Process event: %s" (string-trim event))))
      (unless (eq (http-server-ws--get proc :state) 'closed)
        ;; RFC 6455 §7.1.5: Without a close frame from the client, the
        ;; close code is 1006, even if the server has sent a close frame
        (http-server--log proc
          (info (if (http-server--get proc :closed-by-server)
                    "Connection closed by the server without closing handshake (1006)"
                  "Abnormal closure (1006)"))))
      (http-server-ws--finish proc 1006 ""))))

;;; Public API

(defun http-server-ws--check-open (conn action)
  "Return t if ACTION is possible on WebSocket connection CONN."
  (or (eq (http-server-ws--get conn :state) 'open)
      (progn
        (http-server--log conn
          (debug (format "Ignoring %s on closed WebSocket connection" action)))
        nil)))

(defun http-server-ws-send (conn type message)
  "Send MESSAGE over WebSocket connection CONN.

TYPE is \\='text or \\='binary.  For text frames, MESSAGE is a multibyte
string that will be UTF-8 encoded.  For binary frames, a unibyte MESSAGE
is sent as-is and a multibyte MESSAGE encoded as UTF-8.

Return t if MESSAGE was sent (not delivered) and nil if it was discarded
because the connection is closing or closed for any reason."
  (when (http-server-ws--check-open conn "send")
    (let* ((text-p (eq type 'text))
           (opcode (if text-p #x1 #x2))
           (payload (if text-p
                        (encode-coding-string message 'utf-8-unix)
                      (http-server--maybe-encode-utf-8 message))))
      (http-server--log conn
        (debug (format "WS %s (%d bytes)" type (length payload)))
        (trace (http-server--prefix-lines
                "< "
                (concat "\n" (http-server--log-fill (http-server--log-escape payload))))))
      (http-server-ws--send-frame conn (http-server-ws--build-frame opcode payload)))))

(cl-defun http-server-ws-ping (conn &optional (payload ""))
  "Send a ping frame over WebSocket connection CONN with optional PAYLOAD.

A unibyte PAYLOAD is sent as-is and a multibyte PAYLOAD encoded as
UTF-8.  Signal `http-server-ws-error' if it is longer than 125 bytes.

Return t if the ping was sent and nil if it was discarded because the
connection is closing or closed for any reason."
  (when (http-server-ws--check-open conn "ping")
    (setq payload (http-server--maybe-encode-utf-8 payload))
    (http-server--log conn
      (debug (format "Ping (%d bytes)" (length payload)))
      (trace (when (length> payload 0)
               (http-server--prefix-lines
                "< "
                (concat "\n" (http-server--log-fill (http-server--log-escape payload)))))))
    (http-server-ws--send-frame conn (http-server-ws--build-frame #x9 payload))))

(cl-defun http-server-ws-close (conn &optional (code 1000) (reason ""))
  "Initiate the closing handshake on WebSocket connection CONN.

CODE defaults to 1000 (normal closure).  It must be a code that RFC 6455
allows in close frames, for example 1001 (going away) or one from
3000-4999 for libraries and applications.  REASON is an optional human-
readable string of at most 123 bytes in UTF-8.  Signal
`http-server-ws-error' if either is invalid.

After sending the close frame the connection waits for the client's
echoed close before the TCP connection is closed.  Messages, pings and
pongs that arrive in the meantime do not call :on-message, :on-ping and
:on-pong anymore."
  (when (eq (http-server-ws--get conn :state) 'open)
    ;; Validate CODE and REASON before the state changes
    (unless (http-server-ws--valid-close-code-p code)
      (signal 'http-server-ws-error (list (format "Invalid close code %S" code))))
    (let ((frame (http-server-ws--close-frame code reason)))
      (http-server--log conn
        (info (format "Close: %d %s" code (http-server--log-escape reason))))
      (setf (http-server-ws--get conn :state) 'closing)
      (http-server-ws--send-frame conn frame))))

(provide 'http-server-ws)
;;; http-server-ws.el ends here
