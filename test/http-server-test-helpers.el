;;; http-server-test-helpers.el --- Shared helpers for the http-server tests -*- lexical-binding: t -*-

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

;; Servers, raw TCP clients and waiting helpers shared by the HTTP and
;; WebSocket test suites.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'http-server)

;;; Servers

(defmacro hst-with-server (server form &rest body)
  "Bind SERVER to FORM, execute BODY, then stop the server."
  (declare (indent 2) (debug (symbolp sexp body)))
  `(let* ((,server ,form))
     (unwind-protect
         (progn ,@body)
       (http-server-stop ,server))))

(defun hst-start (&rest args)
  "Start a server with ARGS for `http-server-start' that logs at trace level.

ARGS can override :log-level.

Do not use `should' in handlers, because the server catches their errors
and the test would pass regardless.  Store values in variables instead
and check them in the test body."
  ;; Log at trace level to exercise all logging code in tests
  (apply #'http-server-start (append args '(:log-level trace))))

;;; Waiting

(cl-defmacro hst-wait-for (form &key (timeout 1))
  "Process events until FORM is non-nil and signal an error after TIMEOUT seconds."
  (declare (debug (form &rest sexp)))
  `(with-timeout (,timeout (error "Timed out waiting for %S" ',form))
     (while (not ,form)
       (accept-process-output nil 0.01))))

;;; Raw connections

(defun hst-raw-connect (server)
  "Return a raw TCP connection to SERVER that receives into a unibyte buffer."
  (let ((buffer (generate-new-buffer " *raw-client*")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil))
    (make-network-process :name "raw-client"
                          :buffer buffer
                          :host "127.0.0.1"
                          :service (process-contact server :service)
                          :coding 'binary
                          :sentinel #'ignore)))

(defmacro hst-with-raw-connection (conn server &rest body)
  "Bind CONN to a raw TCP connection to SERVER, execute BODY, then close CONN.

Unlike curl, a raw connection exposes connection reuse and closing."
  (declare (indent 2) (debug (symbolp form body)))
  `(let ((,conn (hst-raw-connect ,server)))
     (unwind-protect
         (progn ,@body)
       (delete-process ,conn)
       (kill-buffer (process-buffer ,conn)))))

(defun hst-raw-request (method path &rest header-lines)
  "Return a raw HTTP/1.1 METHOD request for PATH on localhost.

Add each of HEADER-LINES such as \"Connection: close\" after the Host
header."
  (concat method " " path " HTTP/1.1\r\nHost: localhost\r\n"
          (mapconcat (lambda (line) (concat line "\r\n")) header-lines)
          "\r\n"))

(defun hst--raw-response-end ()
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

(cl-defun hst-raw-read-response (conn &key (timeout 1))
  "Wait for the next complete response on CONN and return it as a string."
  (with-current-buffer (process-buffer conn)
    (let (end)
      (with-timeout (timeout (error "Incomplete response: %S" (buffer-string)))
        (while (not (setq end (hst--raw-response-end)))
          (accept-process-output conn 0.01)))
      (prog1 (buffer-substring (point-min) end)
        (delete-region (point-min) end)))))

(cl-defun hst-raw-response (conn request &key (timeout 1))
  "Send REQUEST on CONN and return the complete response as a string."
  (process-send-string conn request)
  (hst-raw-read-response conn :timeout timeout))

(defun hst-raw-get (conn path)
  "Send a GET request for PATH on CONN and return the complete response."
  (hst-raw-response conn (hst-raw-request "GET" path)))

(defun hst-raw-received (conn &optional wait)
  "Return everything received on CONN so far without consuming it.

First wait until output arrives, but at most WAIT seconds, which
defaults to 0.1.  If WAIT is 0, do not wait."
  (let ((wait (or wait 0.1)))
    (when (> wait 0)
      (accept-process-output conn wait)))
  (with-current-buffer (process-buffer conn)
    (buffer-string)))

(defun hst-raw-received-head (conn)
  "Wait until CONN received complete response headers and return all received.

Use this for responses to HEAD requests, whose Content-Length does not
tell where the response ends."
  (hst-wait-for (string-search "\r\n\r\n" (hst-raw-received conn 0)))
  (hst-raw-received conn 0))

(cl-defun hst-raw-closed-p (conn &key (timeout 0.2))
  "Return non-nil if the server closes CONN within TIMEOUT seconds."
  (with-timeout (timeout nil)
    (while (process-live-p conn)
      (accept-process-output conn 0.01))
    t))

;;; Raw responses

(defun hst-raw-status (response)
  "Return the status code of the raw RESPONSE string as an integer or nil."
  (when (string-match "\\`HTTP/1\\.1 \\([0-9]\\{3\\}\\)" response)
    (string-to-number (match-string 1 response))))

(defun hst-raw-header (response name)
  "Return the values of header NAME in the raw RESPONSE string."
  (let ((header-end (string-search "\r\n\r\n" response))
        (start 0)
        values)
    (while (and (string-match (format "^%s: \\(.*\\)\r$" (regexp-quote name)) response start)
                (< (match-beginning 0) header-end))
      (push (match-string 1 response) values)
      (setq start (match-end 0)))
    (nreverse values)))

(defun hst-raw-body (response)
  "Return the body of the raw RESPONSE string as received, i.e. still chunked."
  (substring response (+ (string-search "\r\n\r\n" response) 4)))

(provide 'http-server-test-helpers)
;;; http-server-test-helpers.el ends here
