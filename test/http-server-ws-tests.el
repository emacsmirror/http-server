;;; http-server-ws-tests.el --- Test suite for http-server-ws.el -*- lexical-binding: t -*-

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

(require 'ert)
(require 'cl-lib)
(require 'http-server)
(require 'http-server-ws)
(require 'websocket)
(require 'http-server-test-helpers
         (expand-file-name "http-server-test-helpers"
                           (file-name-directory (macroexp-file-name))))

;;; Helpers

(defconst hst-ws-upgrade-key "dGhlIHNhbXBsZSBub25jZQ=="
  "RFC 6455 example Sec-WebSocket-Key value.")

(cl-defun hst-ws-make-upgrade-request (&key (method "GET") (path "/") (host "localhost")
                                            (version "13") (key hst-ws-upgrade-key) origin
                                            (upgrade "websocket") (connection "Upgrade")
                                            protocols)
  "Build a raw WebSocket upgrade request string.
METHOD, PATH, HOST, VERSION, KEY, UPGRADE and CONNECTION are keyword
arguments with sensible defaults.  Set KEY to nil to omit the
Sec-WebSocket-Key header.  ORIGIN is the Origin header, if any.
PROTOCOLS is a list of values for repeated Sec-WebSocket-Protocol
headers."
  (concat method " " path " HTTP/1.1\r\n"
          "Host: " host "\r\n"
          "Upgrade: " upgrade "\r\n"
          "Connection: " connection "\r\n"
          (when key (concat "Sec-WebSocket-Key: " key "\r\n"))
          "Sec-WebSocket-Version: " version "\r\n"
          (when origin (concat "Origin: " origin "\r\n"))
          (mapconcat (lambda (value) (concat "Sec-WebSocket-Protocol: " value "\r\n"))
                     protocols)
          "\r\n"))

(defmacro hst-with-websocket (ws form &rest body)
  "Bind WS to FORM, execute BODY, then close."
  (declare (indent 2) (debug (symbolp sexp body)))
  `(let ((,ws ,form))
     (unwind-protect
         (progn ,@body)
       (when (websocket-openp ,ws)
         (websocket-close ,ws)))))

(defmacro hst-with-recording-ws-server (server events &rest body)
  "Bind SERVER to a WebSocket server recording its callbacks in EVENTS.

EVENTS is a list of (open CONN), (message TYPE MESSAGE) and (close CODE
REASON) entries, most recent first.  Execute BODY, then stop the server."
  (declare (indent 2) (debug (symbolp symbolp body)))
  `(let ((,events nil))
     (hst-with-server ,server
         (hst-start
          :on-upgrade (http-server-ws-upgrade-handler
                       (lambda (_req)
                         (list :on-open (lambda (conn) (push (list 'open conn) ,events))
                               :on-message (lambda (_conn type message)
                                             (push (list 'message type message) ,events))
                               :on-close (lambda (_conn code reason)
                                           (push (list 'close code reason) ,events))))))
       ,@body)))

(defun hst-ws-events (events kind)
  "Return the arguments of all KIND entries in EVENTS in chronological order."
  (mapcar #'cdr (seq-filter (lambda (event) (eq (car event) kind)) (reverse events))))

(cl-defun hst-ws-client-frame (opcode payload &key (fin t))
  "Build a masked client frame with OPCODE and a unibyte PAYLOAD below 126 bytes.

Clear the FIN bit if FIN is nil."
  (let ((masking-key (unibyte-string 1 2 3 4)))
    (concat (unibyte-string (logior (if fin #x80 #x00) opcode)
                            (logior #x80 (length payload)))
            masking-key
            ;; Masking and unmasking are the same XOR operation
            (http-server-ws--unmask payload masking-key))))

(defun hst-ws-raw-upgrade (conn)
  "Upgrade the raw connection CONN to WebSocket and clear its buffer."
  (process-send-string conn (hst-ws-make-upgrade-request))
  (with-current-buffer (process-buffer conn)
    (hst-wait-for (progn (goto-char (point-min))
                         (search-forward "\r\n\r\n" nil t)))
    (erase-buffer)))

(defun hst-ws-await-closed (conn)
  "Wait until the server has closed CONN and late callbacks had a chance to run."
  (hst-wait-for (not (process-live-p conn)))
  (accept-process-output nil 0.1))

(ert-deftest http-server-ws-accept-key ()
  "RFC 6455 §1.3 example for Sec-WebSocket-Accept computation."
  (should (equal (http-server-ws--accept-key "dGhlIHNhbXBsZSBub25jZQ==")
                 "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=")))

;;; Frame Parsing (RFC Examples)

(ert-deftest http-server-ws-parse-unmasked-text ()
  "RFC §5.7 example 1: single-frame unmasked text \"Hello\" (server-to-client)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=1 (text), MASK=0, len=5, literal "Hello"
    (insert #x81 #x05 #x48 #x65 #x6c #x6c #x6f)
    (let ((frame (http-server-ws--parse-frame :require-masked nil)))
      (should (listp frame))
      (should (eq (plist-get frame :fin) t))
      (should (= (plist-get frame :opcode) #x1))
      (should (equal (plist-get frame :payload) "Hello"))))
  ;; With default require-masked, this is a protocol violation.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x05 #x48 #x65 #x6c #x6c #x6f)
    (should (equal (http-server-ws--parse-frame) '(1002 . "Client frame not masked")))))

(ert-deftest http-server-ws-parse-masked-text ()
  "RFC §5.7 example 2: single-frame masked text \"Hello\"."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=1 (text), MASK=1, len=5, key=#x37fa213d, masked "Hello"
    (insert #x81 #x85 #x37 #xfa #x21 #x3d #x7f #x9f #x4d #x51 #x58)
    (let ((frame (http-server-ws--parse-frame)))
      (should (listp frame))
      (should (eq (plist-get frame :fin) t))
      (should (= (plist-get frame :opcode) #x1))
      (should (equal (plist-get frame :payload) "Hello")))))

(ert-deftest http-server-ws-parse-fragmented-frames ()
  "RFC §5.7 example 3: fragmented unmasked text \"Hel\" + \"lo\" (server-to-client)."
  ;; First frame: FIN=0, opcode=1 (text), MASK=0, len=3, literal "Hel"
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x01 #x03 #x48 #x65 #x6c)
    (let ((frame (http-server-ws--parse-frame :require-masked nil)))
      (should (eq (plist-get frame :fin) nil))
      (should (= (plist-get frame :opcode) #x1))
      (should (equal (plist-get frame :payload) "Hel"))))
  ;; Second frame: FIN=1, opcode=0 (continuation), MASK=0, len=2, literal "lo"
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x80 #x02 #x6c #x6f)
    (let ((frame (http-server-ws--parse-frame :require-masked nil)))
      (should (eq (plist-get frame :fin) t))
      (should (= (plist-get frame :opcode) #x0))
      (should (equal (plist-get frame :payload) "lo")))))

(ert-deftest http-server-ws-parse-masked-pong ()
  "RFC §5.7 example 4: masked pong with \"Hello\" (client-to-server frame)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=10 (pong), MASK=1, len=5, key=#x37fa213d, masked "Hello"
    (insert #x8a #x85 #x37 #xfa #x21 #x3d #x7f #x9f #x4d #x51 #x58)
    (let ((frame (http-server-ws--parse-frame)))
      (should (eq (plist-get frame :fin) t))
      (should (= (plist-get frame :opcode) #xa))
      (should (equal (plist-get frame :payload) "Hello")))))

(ert-deftest http-server-ws-parse-256-byte-binary ()
  "RFC §5.7 example 5: 256-byte binary with 16-bit extended length (server-to-client)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=2 (binary), MASK=0, 16-bit length=256
    (let* ((len 256)
           (header (unibyte-string #x82 #x7e (ash len -8) (logand len #xff))))
      (insert header)
      (insert (make-string len 0)))
    (let ((frame (http-server-ws--parse-frame :require-masked nil)))
      (should (= (plist-get frame :opcode) #x2))
      (should (= (length (plist-get frame :payload)) 256)))))

(ert-deftest http-server-ws-parse-64k-binary ()
  "RFC §5.7 example 6: 64KiB binary with 64-bit extended length (server-to-client)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=2 (binary), MASK=0, 64-bit length=65536
    (let* ((len 65536)
           (header (unibyte-string #x82 #x7f
                                   0 0 0 0
                                   (ash len -24) (logand (ash len -16) #xff)
                                   (logand (ash len -8) #xff) (logand len #xff))))
      (insert header)
      (insert (make-string len 0)))
    (let ((frame (http-server-ws--parse-frame :require-masked nil)))
      (should (= (plist-get frame :opcode) #x2))
      (should (= (length (plist-get frame :payload)) 65536)))))

;;; More Frame Parsing

(ert-deftest http-server-ws-parse-unmasks-payload ()
  "Parser XORs payload bytes with the masking key, cycling every 4 bytes.

Uses key #x11223344.  The fifth payload byte is XORed with key byte 0
again, verifying the cycle."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; FIN=1, opcode=1 (text), MASK=1, len=5, key=#x11223344
    ;; H=0x48^0x11=0x59, e=0x65^0x22=0x47, l=0x6c^0x33=0x5f,
    ;; l=0x6c^0x44=0x28, o=0x6f^0x11=0x7e  (key cycles: byte 5 uses key[0])
    (insert #x81 #x85 #x11 #x22 #x33 #x44 #x59 #x47 #x5f #x28 #x7e)
    (let ((frame (http-server-ws--parse-frame)))
      (should (equal (plist-get frame :payload) "Hello")))))

(ert-deftest http-server-ws-parse-incomplete ()
  "Parser returns `incomplete' for all truncated frame positions."
  ;; Missing byte 1 (length/mask byte).
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; Header complete (unmasked, len=5) but payload missing entirely.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x05)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; Header complete (unmasked, len=5) but payload truncated (2 of 5 bytes).
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x05 #x48 #x65)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; 16-bit extended length: only 1 of 2 length bytes present.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x82 #x7e #x01)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; 64-bit extended length: only 4 of 8 length bytes present.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x82 #x7f #x00 #x00 #x00 #x00)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; Masked frame: masking key truncated (2 of 4 key bytes present, no payload).
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x85 #x37 #xfa)
    (should (eq (http-server-ws--parse-frame) 'incomplete)))
  ;; Masked frame: key complete but payload truncated (3 of 5 bytes).
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x85 #x37 #xfa #x21 #x3d #x7f #x9f #x4d)
    (should (eq (http-server-ws--parse-frame) 'incomplete))))

(ert-deftest http-server-ws-parse-rsv-bits ()
  "RSV bits set without negotiated extensions results in 1002."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; RSV1 set: 0x81 | 0x40 = 0xC1; masked "Hello" with key #x37fa213d
    (insert #xC1 #x85 #x37 #xfa #x21 #x3d #x7f #x9f #x4d #x51 #x58)
    (should (equal (http-server-ws--parse-frame) '(1002 . "RSV bits set")))))

(ert-deftest http-server-ws-parse-multiple-frames ()
  "Two complete frames concatenated in the buffer are both parsed correctly.

This simulates two frames arriving in quick succession."
  ;; Masked "Hi" (text, opcode=1) then masked "!" (text, opcode=1).
  ;; Masking key #x00000000 is the identity XOR so the payload is literal.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert #x81 #x82 #x00 #x00 #x00 #x00 ?H ?i)  ; frame 1: "Hi"
    (insert #x81 #x81 #x00 #x00 #x00 #x00 ?!)     ; frame 2: "!"
    ;; Parse first frame.
    (let ((frame1 (http-server-ws--parse-frame)))
      (should (equal (plist-get frame1 :payload) "Hi"))
      ;; Simulate what the filter does: delete consumed bytes.
      (delete-region (point-min) (point)))
    ;; Parse second frame from what remains.
    (let ((frame2 (http-server-ws--parse-frame)))
      (should (equal (plist-get frame2 :payload) "!")))))

;;; Frame Building & Unmask

(ert-deftest http-server-ws-build-frame-text ()
  "Build a simple text frame and verify the header."
  (let* ((payload "Hello")
         (frame (http-server-ws--build-frame #x1 payload)))
    ;; Byte 0: FIN=1 opcode=1 → #x81
    (should (= (aref frame 0) #x81))
    ;; Byte 1: no mask, len=5 → #x05
    (should (= (aref frame 1) #x05))
    ;; Remaining is the payload.
    (should (equal (substring frame 2) payload))))

(ert-deftest http-server-ws-build-frame-no-fin ()
  "Build a non-final fragment frame."
  ;; Pass a non-nil FRAGMENT arg to suppress the FIN bit.
  (let* ((frame (http-server-ws--build-frame #x1 "Hel" 'fragment)))
    ;; Byte 0: FIN=0 opcode=1 → #x01
    (should (= (aref frame 0) #x01))))

(ert-deftest http-server-ws-build-frame-16bit-length ()
  "Build a frame with 16-bit length encoding."
  (let* ((payload (make-string 256 ?x))
         (frame (http-server-ws--build-frame #x2 payload)))
    ;; Byte 1 should be 0x7E (126) for 16-bit extended length.
    (should (= (aref frame 1) #x7E))
    ;; Bytes 2-3: 256 = 0x01 0x00
    (should (= (aref frame 2) #x01))
    (should (= (aref frame 3) #x00))))

(ert-deftest http-server-ws-build-frame-control-too-large ()
  "Building a control frame with payload > 125 bytes signals http-server-ws-error."
  ;; All control opcodes (close=8, ping=9, pong=10) must be checked.
  (dolist (opcode '(#x8 #x9 #xA))
    (should-error
     (http-server-ws--build-frame opcode (make-string 126 0))
     :type 'http-server-ws-error))
  ;; 125 bytes is the boundary: must succeed.
  (dolist (opcode '(#x8 #x9 #xA))
    (should (http-server-ws--build-frame opcode (make-string 125 0)))))

(ert-deftest http-server-ws-unmask-identity ()
  "Unmasking with all-zero key returns payload unchanged."
  (let* ((payload "Hello World")
         (key (unibyte-string 0 0 0 0))
         (result (http-server-ws--unmask payload key)))
    (should (equal result payload))))

(ert-deftest http-server-ws-unmask-roundtrip ()
  "Masking twice with the same key recovers the original."
  (let* ((payload (unibyte-string 1 2 3 4 5 6 7 8))
         (key (unibyte-string #xAB #xCD #xEF #x01))
         (masked (http-server-ws--unmask payload key))
         (unmasked (http-server-ws--unmask masked key)))
    (should (equal unmasked payload))))

;;; Integration Tests (raw TCP)

(ert-deftest http-server-ws-upgrade-success ()
  "Successful WebSocket upgrade returns 101 with correct headers."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request))
      (let ((response (hst-raw-received conn 1)))
        (should response)
        (should (= (hst-raw-status response) 101))
        (should (string-match-p "Upgrade: websocket" response))
        (should (string-match-p "Connection: Upgrade" response))
        (should (string-match-p
                 (regexp-quote
                  (concat "Sec-WebSocket-Accept: "
                          (http-server-ws--accept-key hst-ws-upgrade-key)))
                 response))
        ;; RFC 9110 §8.6: No Content-Length in 1xx responses
        (should-not (string-match-p "^Content-Length:" response))))))

(ert-deftest http-server-ws-upgrade-without-handler ()
  "Without :on-websocket, upgrade requests are treated as normal HTTP."
  (hst-with-server server
      (hst-start
       :on-request (lambda (_req) '(:status OK)))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request))
      (let ((response (hst-raw-received conn 1)))
        (should (= (hst-raw-status response) 200))))))

(ert-deftest http-server-ws-declines-other-upgrades ()
  "Requests that do not ask for WebSocket are handled by :on-request."
  (hst-with-server server
      (hst-start
       :on-request (lambda (request)
                     (list :body (format "normal %s" (plist-get request :method))))
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (pcase-dolist (`(,method ,upgrade ,connection)
                   '(("GET" "h2c" "Upgrade, HTTP2-Settings")
                     ("POST" "h2c" "Upgrade, HTTP2-Settings")
                     ("GET" "websocket2" "Upgrade")
                     ("GET" "websocket" "keep-alive")))
      (hst-with-raw-connection conn server
        (let ((response (hst-raw-response
                         conn (hst-ws-make-upgrade-request
                               :method method :upgrade upgrade :connection connection))))
          (should (= (hst-raw-status response) 200))
          (should (string-search (concat "normal " method) response)))))))

(ert-deftest http-server-ws-upgrade-header-lists ()
  "Upgrade and Connection are case-insensitive lists, possibly in repeated fields."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (pcase-dolist (`(,upgrade ,connection)
                   '(("h2c, WebSocket" "keep-alive, upgrade")
                     ("h2c\r\nUpgrade: websocket" "keep-alive\r\nConnection: Upgrade")))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request
                                   :upgrade upgrade :connection connection))
        (should (= (hst-raw-status (hst-raw-received conn 1)) 101))))))

(ert-deftest http-server-ws-subprotocols ()
  "The handler gets the requested subprotocols as a list and can select one."
  (pcase-dolist (`(,header-lines ,expected)
                 '((() nil)
                   (("chat") ("chat"))
                   (("chat, superchat") ("chat" "superchat"))
                   ;; Repeated headers form a single list (RFC 9110 §5.3)
                   (("chat" "v2.chat,superchat") ("chat" "v2.chat" "superchat"))
                   ;; Empty elements are ignored (RFC 9110 §5.6.1.2)
                   ((" , chat ,\t,superchat,") ("chat" "superchat"))
                   (("") nil)))
    (let ((protocols 'not-called))
      (hst-with-server server
          (hst-start
           :on-upgrade (http-server-ws-upgrade-handler
                        (lambda (request)
                          (setq protocols (plist-get request :protocols))
                          (list :on-message #'ignore :protocol (car protocols)))))
        (hst-with-raw-connection conn server
          (let ((response (hst-raw-response
                           conn (hst-ws-make-upgrade-request
                                 :protocols header-lines))))
            (should (= (hst-raw-status response) 101))
            (should (equal protocols expected))
            (should (equal (hst-raw-header response "Sec-WebSocket-Protocol")
                           (take 1 expected)))))))))

(ert-deftest http-server-ws-async-handler-cannot-decline ()
  "The return value of an asynchronous ON-WEBSOCKET has no meaning."
  (let (requested)
    (hst-with-server server
        (hst-start
         :on-request (lambda (_req) (setq requested t) nil)
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_request respond)
                        (run-at-time 0 nil respond (list :on-message #'ignore))
                        'decline)
                      :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request))
        (should (= (hst-raw-status (hst-raw-received conn 1)) 101))
        (should-not requested)))))

(ert-deftest http-server-ws-upgrade-asynchronously ()
  "An asynchronous handler can accept the upgrade after it has returned."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_request respond)
                      (run-at-time 0 nil respond (list :on-message #'ignore)))
                    :async t))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request))
      (should (= (hst-raw-status (hst-raw-received conn 1)) 101)))))

(ert-deftest http-server-ws-rejection-status ()
  "Rejections without a status get 404 instead of 200."
  (pcase-dolist (`(,result . ,status)
                 '((nil . 404)
                   ((:body "no") . 404)
                   ((:status Gone) . 410)))
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler (lambda (_req) result)))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request))
        (should (= (hst-raw-status (hst-raw-received conn 1)) status))))))

(ert-deftest http-server-ws-upgrade-wrong-version ()
  "Wrong Sec-WebSocket-Version results in 426."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request :version "8"))
      (let ((response (hst-raw-received conn 1)))
        (should (= (hst-raw-status response) 426))
        (should (string-match-p "Sec-WebSocket-Version: 13" response))
        ;; RFC 9110 §15.5.22: 426 must name the required protocol
        (should (equal (hst-raw-header response "Upgrade") '("websocket")))
        (should (equal (hst-raw-header response "Connection") '("Upgrade")))))))

(ert-deftest http-server-ws-rejects-protocol-not-offered ()
  "Selecting a subprotocol that the client did not offer is an error and sends 500."
  (dolist (async '(nil t))
    (let* ((signaled nil)
           (result (list :on-message #'ignore :protocol "zzz"))
           (respond-and-record
            (lambda (respond)
              (condition-case err
                  (funcall respond result)
                (http-server-ws-error (setq signaled err))))))
      (hst-with-server server
          (hst-start
           :on-upgrade (http-server-ws-upgrade-handler
                        (if async
                            (lambda (_request respond)
                              (run-at-time 0 nil respond-and-record respond))
                          (lambda (_request) result))
                        :async async))
        (dolist (protocols '(nil ("chat, superchat")))
          (setq signaled nil)
          (hst-with-raw-connection conn server
            (let ((response (hst-raw-response
                             conn (hst-ws-make-upgrade-request :protocols protocols))))
              (should (= (hst-raw-status response) 500))
              (when async
                (hst-wait-for signaled)))))))))

(defun hst-ws-origin-accepted-p (origins origin &optional host)
  "Return non-nil if an upgrade from ORIGIN to HOST is accepted.

ORIGINS is the :allowed-origins of the upgrade handler.  Fail if a
rejected request reaches the handler or gets a status other than 403."
  (let (called)
    (hst-with-server server
        (http-server-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (setq called t)
                        (list :on-message #'ignore))
                      :allowed-origins origins))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request :origin origin
                                                               :host (or host "localhost:80")))
        (let ((status (hst-raw-status (hst-raw-received conn 1))))
          (unless (eql status 101)
            (should-not called)
            (should (eql status 403)))
          (eql status 101))))))

(ert-deftest http-server-ws-upgrade-same-origin ()
  "By default, only web pages of the server itself can connect."
  (dolist (origin '(nil "http://localhost:80" "https://localhost:80" "http://LOCALHOST:80"))
    (should (hst-ws-origin-accepted-p nil origin)))
  (should (hst-ws-origin-accepted-p nil "http://localhost" "LOCALHOST"))
  (dolist (origin '("http://evil.example" "http://localhost" "http://localhost:3000"
                    "http://localhost:80.evil.example" "http://127.0.0.1:80"
                    "localhost:80" "null" ""))
    (should-not (hst-ws-origin-accepted-p nil origin))))

(ert-deftest http-server-ws-upgrade-allowed-origins ()
  (dolist (origin '("https://app.example" "http://localhost:80"))
    (should (hst-ws-origin-accepted-p '("https://App.example") origin)))
  (dolist (origin '("http://app.example" "https://app.example:81"))
    (should-not (hst-ws-origin-accepted-p '("https://App.example") origin)))
  (should (hst-ws-origin-accepted-p t "http://evil.example")))

(ert-deftest http-server-ws-upgrade-missing-key ()
  "Missing Sec-WebSocket-Key results in 400."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request :key nil))
      (let ((response (hst-raw-received conn 1)))
        (should (= (hst-raw-status response) 400))))))

(ert-deftest http-server-ws-upgrade-non-get-method ()
  "Non-GET request with Upgrade header results in 400 per RFC 6455 §4.2.1."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req) (list :on-message #'ignore))))
    (hst-with-raw-connection conn server
      (process-send-string conn (hst-ws-make-upgrade-request :method "POST"))
      (let ((response (hst-raw-received conn 1)))
        (should (= (hst-raw-status response) 400))))))

(ert-deftest http-server-ws-upgrade-on-open-called ()
  ":on-open callback is invoked after upgrade completes."
  (let (open-proc)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'ignore
                              :on-open (lambda (conn) (setq open-proc conn))))))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request))
        (hst-raw-received conn 1)
        (should (processp open-proc))))))

;;; Integration Tests (using websocket client)

(ert-deftest http-server-ws-upgrade-clears-on-abort ()
  "An upgrade ends the request, so its abort functions never run."
  (let (closed aborted)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (request)
                        (http-server-on-abort request (lambda (_reason) (setq aborted t)))
                        (list :on-message #'ignore
                              :on-close (lambda (&rest _) (setq closed t))))))
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws"))
        ;; See `http-server-ws-on-close-called-on-disconnect'
        (hst-wait-for (eq (websocket-ready-state ws) 'open))
        (websocket-close ws)
        (hst-wait-for closed)
        (should-not aborted)))))

(ert-deftest http-server-ws-echo-roundtrip ()
  "Full text message round-trip through an echo server."
  (let (received)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'http-server-ws-send))))
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws")
                          :on-message (lambda (_ws frame)
                                        (push (websocket-frame-text frame) received)))
        (websocket-send-text ws "hello")
        (hst-wait-for received)
        (should (equal (car received) "hello"))))))

(ert-deftest http-server-ws-binary-message ()
  "Binary message round-trip."
  (let (received)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'http-server-ws-send))))
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws")
                          :on-message (lambda (_ws frame)
                                        (push (websocket-frame-payload frame) received)))
        (websocket-send ws (make-websocket-frame
                            :opcode 'binary
                            :payload (unibyte-string 1 2 3 4 5)
                            :completep t))
        (hst-wait-for received)
        (should (equal (car received) (unibyte-string 1 2 3 4 5)))))))

(ert-deftest http-server-ws-encodes-multibyte-payloads-as-utf-8 ()
  "Multibyte binary messages and pings are sent as UTF-8 with their length in bytes."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      (let ((server-conn (caar (hst-ws-events events 'open)))
            (expected (concat (unibyte-string #x82 2 #xc3 #xa9)
                              ;; Unibyte strings are sent as-is
                              (unibyte-string #x82 1 #xe9)
                              (unibyte-string #x89 6 #xe6 #x97 #xa5 #xe6 #x9c #xac))))
        (http-server-ws-send server-conn 'binary "é")
        (http-server-ws-send server-conn 'binary (unibyte-string #xe9))
        (http-server-ws-ping server-conn "日本")
        ;; The limit for control frames applies to the encoded payload
        (should-error (http-server-ws-ping server-conn (make-string 63 ?é))
                      :type 'http-server-ws-error)
        (hst-wait-for (length> (hst-raw-received conn 0) (1- (length expected))))
        (should (equal (hst-raw-received conn 0) expected))))))

(ert-deftest http-server-ws-server-initiated-ping ()
  "Server-initiated ping via `http-server-ws-ping'."
  (let (server-conn pong-received)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'ignore
                              :on-open (lambda (conn) (setq server-conn conn))
                              :on-pong (lambda (_conn _payload)
                                         (setq pong-received t))))))
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws"))
        (hst-wait-for server-conn)
        (http-server-ws-ping server-conn "ping-data")
        (hst-wait-for pong-received)
        (should pong-received)))))

(ert-deftest http-server-ws-server-initiated-close ()
  "Server can initiate a clean close."
  (let (server-conn client-closed)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'ignore
                              :on-open (lambda (conn) (setq server-conn conn))))))
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws")
                          :on-close (lambda (_ws) (setq client-closed t)))
        (hst-wait-for server-conn)
        (http-server-ws-close server-conn 1000 "bye")
        (hst-wait-for client-closed)
        (should client-closed)))))

;; These tests use raw connections, because websocket.el sends unmasked
;; close frames, which the server rejects with 1002 (protocol error).
(ert-deftest http-server-ws-on-close-called-on-disconnect ()
  ":on-close gets 1006 when the client disconnects without a close frame."
  (let (close-calls)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'ignore
                              :on-close (lambda (_conn code _reason)
                                          (push code close-calls))))))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request))
        (hst-raw-received conn 1)
        (delete-process conn)
        (hst-wait-for close-calls)
        ;; Give a second, erroneous call the chance to happen
        (accept-process-output nil 0.1)
        (should (equal close-calls '(1006)))))))

(ert-deftest http-server-ws-unmasked-frame-protocol-error ()
  "Receiving an unmasked frame from a client causes a 1002 close."
  (hst-with-server server
      (hst-start
       :on-upgrade (http-server-ws-upgrade-handler
                    (lambda (_req)
                      (list :on-message #'ignore
                            :on-close #'ignore))))
    (hst-with-raw-connection conn server
      ;; Complete the upgrade first.
      (process-send-string conn (hst-ws-make-upgrade-request))
      (hst-raw-received conn 1)
      ;; Clear the buffer.
      (with-current-buffer (process-buffer conn)
        (erase-buffer))
      ;; Send an unmasked text frame (mask bit = 0).
      ;; FIN=1, opcode=1, mask=0, len=5, "Hello"
      (process-send-string conn (unibyte-string #x81 #x05 ?H ?e ?l ?l ?o))
      ;; Server should respond with a close frame (opcode=8).
      (let ((response (hst-raw-received conn 1)))
        (should (= (logand (aref response 0) #x0f) #x8))))))

(ert-deftest http-server-ws-http-and-ws-coexistence ()
  "HTTP and WebSocket endpoints work on the same server."
  (let (ws-message-received)
    (hst-with-server server
        (hst-start
         :on-request (lambda (req)
                       (if (equal (plist-get req :path) "/http")
                           '(:status OK :body "http ok")
                         '(:status Not-Found)))
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message (lambda (conn _type msg)
                                            (setq ws-message-received msg)
                                            (http-server-ws-send conn 'text "ws ok"))))))

      ;; Test HTTP endpoint via raw TCP.
      (hst-with-raw-connection http-conn server
        (process-send-string http-conn (hst-raw-request "GET" "/http"))
        (let ((http-response (hst-raw-received http-conn 1)))
          (should (= (hst-raw-status http-response) 200))))

      ;; Test WebSocket endpoint.
      (hst-with-websocket ws
          (websocket-open (http-server-url server "/" :protocol "ws")
                          :on-message #'ignore)
        (websocket-send-text ws "hello ws")
        (hst-wait-for ws-message-received)
        (should (equal ws-message-received "hello ws"))))))

(ert-deftest http-server-ws-pipelined-upgrade-and-message ()
  "WebSocket frame pipelined with the Upgrade request is processed correctly."
  (let (received)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message (lambda (conn _type msg)
                                            (setq received msg))))))
      (hst-with-raw-connection conn server
        ;; Send upgrade request and a masked "Hi" frame in one write.
        ;; Masking key #x00000000 is the identity so payload is literal.
        (process-send-string conn (concat (hst-ws-make-upgrade-request)
                                          (unibyte-string #x81 #x82 #x00 #x00 #x00 #x00 ?H ?i)))
        (hst-wait-for received)
        (should (equal received "Hi"))))))

;;; UTF-8

(ert-deftest http-server-ws-fails-on-invalid-utf-8 ()
  "Invalid UTF-8 in text messages and close reasons fails the connection with 1007."
  (hst-with-recording-ws-server server events
    (dolist (case `((,(hst-ws-client-frame #x1 (unibyte-string #xff #xfe)) . "Invalid UTF-8")
                    (,(hst-ws-client-frame #x8 (unibyte-string #x03 #xe8 #xff))
                     . "Invalid UTF-8 in close reason")))
      (setq events nil)
      (hst-with-raw-connection conn server
        (hst-ws-raw-upgrade conn)
        (process-send-string conn (car case))
        (hst-ws-await-closed conn)
        (should-not (hst-ws-events events 'message))
        (should (equal (hst-ws-events events 'close) `((1007 ,(cdr case)))))
        ;; Close frame with code 1007
        (should (string-prefix-p (unibyte-string #x88) (hst-raw-received conn 0)))
        (should (string-prefix-p (unibyte-string #x03 #xef)
                                 (substring (hst-raw-received conn 0) 2)))))))

;;; Closing and failing connections

(ert-deftest http-server-ws-fails-on-callback-error ()
  "An error in a callback fails only its connection and does not leave the filter."
  (hst-with-server server
      (hst-start :on-upgrade (http-server-ws-upgrade-handler
                              (lambda (_request)
                                (list :on-message (lambda (&rest _) (error "Boom"))))))
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (process-send-string conn (hst-ws-client-frame #x1 "a"))
      (hst-ws-await-closed conn)
      ;; Close frame with code 1011
      (should (string-prefix-p (unibyte-string #x03 #xf3)
                               (substring (hst-raw-received conn 0) 2)))
      ;; Logged with a backtrace
      (with-current-buffer (http-server-log-buffer server)
        (should (string-search "error(\"Boom\")" (buffer-string)))))))

(ert-deftest http-server-ws-fails-on-callback-quit ()
  "A quit in a callback fails the connection instead of delaying later frames."
  (let (messages closed)
    ;; Quits propagate out of the process filter, which would exit batch Emacs
    (cl-letf (((symbol-function 'http-server-ws--filter)
               (let ((filter (symbol-function 'http-server-ws--filter)))
                 (lambda (proc chunk)
                   (condition-case nil
                       (funcall filter proc chunk)
                     (quit nil))))))
      (hst-with-server server
          (hst-start :on-upgrade (http-server-ws-upgrade-handler
                                  (lambda (_request)
                                    (list :on-message (lambda (_conn _type message)
                                                        (push message messages)
                                                        (signal 'quit nil))
                                          :on-close (lambda (_conn code _reason)
                                                      (push code closed))))))
        (hst-with-raw-connection conn server
          (hst-ws-raw-upgrade conn)
          (process-send-string conn (concat (hst-ws-client-frame #x1 "a")
                                            (hst-ws-client-frame #x1 "b")))
          (hst-ws-await-closed conn)
          (should (equal messages '("a")))
          (should (equal closed '(1011))))))))

(ert-deftest http-server-ws-fails-on-error-in-early-message ()
  "An error for a message sent with the handshake fails an async connection."
  (let (messages closed)
    (hst-with-server server
        (hst-start :on-upgrade (http-server-ws-upgrade-handler
                                (lambda (_request respond)
                                  (run-at-time
                                   0 nil respond
                                   (list :on-message (lambda (_conn _type message)
                                                       (push message messages)
                                                       (error "Boom"))
                                         :on-close (lambda (_conn code _reason)
                                                     (push code closed)))))
                                :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (concat (hst-ws-make-upgrade-request)
                                          (hst-ws-client-frame #x1 "a")
                                          (hst-ws-client-frame #x1 "b")))
        (hst-ws-await-closed conn)
        (should (equal messages '("a")))
        (should (equal closed '(1011)))))))

(ert-deftest http-server-ws-on-close-error-after-disconnect ()
  "An error in :on-close after a client disconnect does not leave the sentinel."
  (let (closed)
    (hst-with-server server
        (hst-start :on-upgrade (http-server-ws-upgrade-handler
                                (lambda (_request)
                                  (list :on-message #'ignore
                                        :on-close (lambda (_conn code _reason)
                                                    (setq closed code)
                                                    (error "Boom"))))))
      (hst-with-raw-connection conn server
        (hst-ws-raw-upgrade conn)
        (delete-process conn)
        (hst-wait-for closed)
        (should (= closed 1006))
        ;; Logged with a backtrace
        (with-current-buffer (http-server-log-buffer server)
          (should (string-search "error(\"Boom\")" (buffer-string))))))))

(ert-deftest http-server-ws-protocol-errors-drop-later-frames ()
  "Protocol errors fail the connection with 1002 and drop all frames after them."
  (hst-with-recording-ws-server server events
    (dolist (case `((,(unibyte-string #x81 #x01 ?x) . "Client frame not masked")
                    (,(hst-ws-client-frame #x0 "x") . "Continuation without start")
                    (,(concat (hst-ws-client-frame #x1 "a" :fin nil) (hst-ws-client-frame #x1 "b"))
                     . "Interleaved data frame")))
      (setq events nil)
      (hst-with-raw-connection conn server
        (hst-ws-raw-upgrade conn)
        ;; RFC 6455 §7.1.7: A valid message in the same chunk after the
        ;; error must not be processed
        (process-send-string conn (concat (car case) (hst-ws-client-frame #x1 "after")))
        (hst-ws-await-closed conn)
        (should-not (hst-ws-events events 'message))
        (should (equal (hst-ws-events events 'close) `((1002 ,(cdr case)))))))))

(ert-deftest http-server-ws-handles-client-close-frames ()
  "Client close frames with valid or no codes are echoed, others fail with 1002."
  (hst-with-recording-ws-server server events
    (cl-flet ((close-with (payload)
                (setq events nil)
                (hst-with-raw-connection conn server
                  (hst-ws-raw-upgrade conn)
                  (process-send-string conn (hst-ws-client-frame #x8 payload))
                  (hst-wait-for (not (process-live-p conn)))
                  (hst-raw-received conn 0))))
      ;; RFC 6455 §7.4.1: 1005 must not be sent in a close frame
      (should (string-prefix-p (unibyte-string #x88 #x00) (close-with "")))
      (should (equal (hst-ws-events events 'close) '((1005 ""))))
      (dolist (code '(1000 1003 1007 3000 4999))
        (let ((code-bytes (unibyte-string (ash code -8) (logand code #xff))))
          (should (string-prefix-p (concat (unibyte-string #x88 #x02) code-bytes)
                                   (close-with code-bytes)))
          (should (equal (hst-ws-events events 'close) `((,code ""))))))
      (dolist (code '(1004 1005 1016 5000))
        (let ((received (close-with (unibyte-string (ash code -8) (logand code #xff)))))
          ;; Close frame with code 1002
          (should (string-prefix-p (unibyte-string #x88) received))
          (should (string-prefix-p (unibyte-string #x03 #xea) (substring received 2)))
          (should (equal (hst-ws-events events 'close)
                         `((1002 ,(format "Invalid close code %d" code))))))))))

(ert-deftest http-server-ws-server-initiated-close-reports-client-code ()
  "A server close reports the client's code if it replies and 1006 if it disconnects."
  (dolist (reply-p '(t nil))
    (hst-with-recording-ws-server server events
      (hst-with-raw-connection conn server
        (hst-ws-raw-upgrade conn)
        (hst-wait-for (hst-ws-events events 'open))
        (let ((server-conn (caar (hst-ws-events events 'open))))
          (http-server-ws-close server-conn 1001 "going away")
          (hst-wait-for (length> (hst-raw-received conn 0) 0))
          (should (string-prefix-p (concat (unibyte-string #x88 12 #x03 #xe9) "going away")
                                   (hst-raw-received conn 0)))
          (if reply-p
              (progn
                (process-send-string conn (hst-ws-client-frame #x8 (unibyte-string #x03 #xe8)))
                (hst-ws-await-closed conn)
                ;; No echo of the client's close frame
                (should-not (string-prefix-p (unibyte-string #x88)
                                             (substring (hst-raw-received conn 0) 14)))
                (should (equal (hst-ws-events events 'close) '((1000 "")))))
            (delete-process conn)
            (hst-wait-for (hst-ws-events events 'close))
            (accept-process-output nil 0.1)
            (should (equal (hst-ws-events events 'close) '((1006 "")))))
          ;; Sending is still ignored after the connection has closed
          (should-not (http-server-ws-send server-conn 'text "x")))))))

(ert-deftest http-server-ws-drops-messages-after-server-close ()
  "Messages arriving after `http-server-ws-close' are dropped until the close frame."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      ;; The close interrupts a fragmented message
      (process-send-string conn (concat (hst-ws-client-frame #x1 "before")
                                        (hst-ws-client-frame #x1 "frag" :fin nil)))
      (hst-wait-for (hst-ws-events events 'message))
      (http-server-ws-close (caar (hst-ws-events events 'open)) 1001 "going away")
      (process-send-string conn (concat (hst-ws-client-frame #x0 "ment")
                                        (hst-ws-client-frame #x2 "after")
                                        (hst-ws-client-frame #x8 (unibyte-string #x03 #xe8))))
      (hst-ws-await-closed conn)
      (should (equal (hst-ws-events events 'message) '((text "before"))))
      (should (equal (hst-ws-events events 'close) '((1000 "")))))))

(ert-deftest http-server-ws-ignores-pings-and-pongs-after-server-close ()
  "After `http-server-ws-close', pings are answered without calling callbacks."
  (let (server-conn calls)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_req)
                        (list :on-message #'ignore
                              :on-open (lambda (conn) (setq server-conn conn))
                              :on-ping (lambda (_conn payload) (push (list 'ping payload) calls))
                              :on-pong (lambda (_conn payload) (push (list 'pong payload) calls))
                              :on-close (lambda (_conn code _reason)
                                          (push (list 'close code) calls))))))
      (hst-with-raw-connection conn server
        (hst-ws-raw-upgrade conn)
        (hst-wait-for server-conn)
        (http-server-ws-close server-conn 1001)
        ;; Ignored, so they must not show up in the received data below
        (should-not (http-server-ws-send server-conn 'text "x"))
        (should-not (http-server-ws-ping server-conn "x"))
        (process-send-string conn (concat (hst-ws-client-frame #x9 "a")
                                          (hst-ws-client-frame #xA "b")
                                          (hst-ws-client-frame #x8 (unibyte-string #x03 #xe8))))
        (hst-ws-await-closed conn)
        ;; Close frame followed by the pong
        (should (string-prefix-p (unibyte-string #x88 2 #x03 #xe9 #x8a 1 ?a)
                                 (hst-raw-received conn 0)))
        (should (equal calls '((close 1000))))))))

(ert-deftest http-server-ws-send-detects-connection-loss ()
  "Sending returns nil if the client has gone before the sentinel has run."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      (let ((server-conn (caar (hst-ws-events events 'open))))
        (should (http-server-ws-send server-conn 'text "x"))
        (should (http-server-ws-ping server-conn))
        ;; Simulate the failure, because sending to a disconnected
        ;; client kills Emacs with SIGPIPE in batch mode
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (&rest _)
                     (signal 'file-error '("Writing to process" "Connection reset by peer")))))
          (should-not (http-server-ws-send server-conn 'text "x")))
        (should-not (http-server-ws-ping server-conn))
        (hst-wait-for (hst-ws-events events 'close))
        (accept-process-output nil 0.1)
        (should (equal (hst-ws-events events 'close) '((1006 ""))))))))

(ert-deftest http-server-ws-send-after-server-stop ()
  "Sending returns nil after `http-server-stop'."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      (let ((server-conn (caar (hst-ws-events events 'open))))
        (http-server-stop server)
        (should-not (http-server-ws-send server-conn 'text "x"))
        (should-not (http-server-ws-ping server-conn))))))

(ert-deftest http-server-ws-close-rejects-long-reason ()
  "An overlong close reason signals an error and leaves the connection open."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      (let ((server-conn (caar (hst-ws-events events 'open))))
        (should-error (http-server-ws-close server-conn 1000 (make-string 124 ?x))
                      :type 'http-server-ws-error)
        (http-server-ws-send server-conn 'text "still open")
        (hst-wait-for (length> (hst-raw-received conn 0) 0))
        (should (string-prefix-p (concat (unibyte-string #x81 10) "still open")
                                 (hst-raw-received conn 0)))
        (with-current-buffer (process-buffer conn)
          (erase-buffer))
        ;; 2 bytes for the code and 123 for the reason are the maximum
        (http-server-ws-close server-conn 1000 (make-string 123 ?x))
        (hst-wait-for (length> (hst-raw-received conn 0) 0))
        (should (string-prefix-p (unibyte-string #x88 125) (hst-raw-received conn 0)))))))

(ert-deftest http-server-ws-second-response-keeps-connection-open ()
  "Responding again after the upgrade is an error, but leaves the WebSocket open."
  (let (respond server-conn)
    (hst-with-server server
        (hst-start
         :on-upgrade (http-server-ws-upgrade-handler
                      (lambda (_request respond-function) (setq respond respond-function))
                      :async t))
      (hst-with-raw-connection conn server
        (process-send-string conn (hst-ws-make-upgrade-request))
        (hst-wait-for respond)
        (funcall respond (list :on-message #'ignore
                               :on-open (lambda (conn) (setq server-conn conn))))
        (should-error (funcall respond (list :on-message #'ignore :protocol "zzz"))
                      :type 'http-server-ws-error)
        (should (http-server-ws-send server-conn 'text "x"))))))

(ert-deftest http-server-ws-close-rejects-invalid-codes ()
  "Codes that must not be sent signal an error and leave the connection open."
  (hst-with-recording-ws-server server events
    (hst-with-raw-connection conn server
      (hst-ws-raw-upgrade conn)
      (hst-wait-for (hst-ws-events events 'open))
      (let ((server-conn (caar (hst-ws-events events 'open))))
        (dolist (code '(999 1004 1005 1006 1015 1016 2999 5000 70000))
          (should-error (http-server-ws-close server-conn code) :type 'http-server-ws-error))
        (should (http-server-ws-send server-conn 'text "x"))
        (http-server-ws-close server-conn 4999)
        (hst-wait-for (length> (hst-raw-received conn 0) 6))
        (should (equal (hst-raw-received conn 0)
                       (unibyte-string #x81 1 ?x #x88 2 #x13 #x87)))))))

(ert-deftest http-server-ws-on-close-on-server-stop ()
  ":on-close gets 1006 when the server stops, and the log blames the server."
  (let* ((close-calls nil)
         (server (hst-start
                  :kill-log-buffer nil
                  :on-upgrade (http-server-ws-upgrade-handler
                               (lambda (_req)
                                 (list :on-message #'ignore
                                       :on-close (lambda (_conn code _reason)
                                                   (push code close-calls)))))))
         (log-buffer (http-server-log-buffer server)))
    (unwind-protect
        (hst-with-raw-connection conn server
          (hst-ws-raw-upgrade conn)
          (http-server-stop server)
          (accept-process-output nil 0.1)
          (should (equal close-calls '(1006)))
          (with-current-buffer log-buffer
            (goto-char (point-min))
            (should (search-forward "closed by the server" nil t))
            (goto-char (point-min))
            (should-not (search-forward "Abnormal closure" nil t))))
      (kill-buffer log-buffer))))

(provide 'http-server-ws-tests)
;;; http-server-ws-tests.el ends here
