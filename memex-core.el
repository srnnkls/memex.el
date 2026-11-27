;;; memex-core.el --- Transport for the memex RPC -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Sören Nikolaus

;; Author: Sören Nikolaus <soeren@code17.io>
;; Version: 0.1.0
;; Keywords: convenience, tools, matching
;; URL: https://github.com/srnnkls/memex.el

;;; Commentary:

;; Request/response plumbing for memex's stdio RPC.  `memex rpc' reads one
;; JSON request from stdin, writes one response to stdout and exits, so
;; every call gets a process of its own and there is no server to manage.
;; The wrappers in memex-api.el and the commands in memex.el sit on top of
;; this.

;;; Code:

(require 'subr-x)

(defgroup memex nil
  "Search indexed agent conversation history with memex."
  :group 'external
  :prefix "memex-")

(defcustom memex-executable "memex"
  "Name of, or path to, the memex executable."
  :type 'string)

(defcustom memex-rpc-timeout 30
  "Seconds `memex-rpc' gives a request before it fails and is killed.
Read when the request is sent."
  :type 'number)

(defconst memex-protocol-version 1
  "Version of memex's RPC protocol this client speaks.")

(define-error 'memex-error "memex error")
(define-error 'memex-rpc-error "memex answered with an error" 'memex-error)
(define-error 'memex-transport-error "cannot talk to memex" 'memex-error)
(define-error 'memex-protocol-error "memex speaks another protocol" 'memex-error)

(defun memex--encode-request (op &optional fields)
  "Return the JSON envelope requesting OP with FIELDS.
FIELDS is an alist encoded as siblings of the operation tag, which is
what memex's internally tagged `RpcOperation' expects."
  (json-serialize `((protocol . ,memex-protocol-version)
                    (request . ,(cons (cons 'op op) fields)))))

(defun memex--decode (string)
  "Return the memex JSON in STRING as an alist.
Null and false both decode to nil: memex emits null for
`SessionContext.cwd' and `next_offset', and false for
`usage_activity.partial'."
  (json-parse-string string :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defconst memex--stderr-grace 0.5
  "Seconds a finished request waits for its stderr pipe to close.
A child memex left behind can hold the pipe open past the exit.")

(defvar memex--binary-versions (make-hash-table :test #'equal)
  "Versions memex binaries reported, keyed by path and modification time.")

(defun memex--binary-key (executable)
  "Return the key EXECUTABLE's version is cached under, or nil when it is missing."
  (when-let* ((path (executable-find executable)))
    (cons path (file-attribute-modification-time (file-attributes path)))))

(defun memex--binary-version-async (executable callback)
  "Call CALLBACK with the version EXECUTABLE reports, or nil when the probe fails.
A version probed before is answered from `memex--binary-versions' before
this returns.  Otherwise EXECUTABLE is probed by a process of its own,
which is returned, and its answer is cached once it arrives."
  (let* ((key (memex--binary-key executable))
         (cached (and key (gethash key memex--binary-versions))))
    (if (or cached (null key))
        (progn (funcall callback cached) nil)
      (let ((buffer (generate-new-buffer " *memex-version*" t))
            (default-directory temporary-file-directory))
        (condition-case nil
            (make-process
             :name "memex-version"
             :command (list executable "--version")
             :buffer buffer
             :connection-type 'pipe
             :noquery t
             :sentinel
             (lambda (probe _event)
               (unless (process-live-p probe)
                 (let ((version
                        (and (eq (process-status probe) 'exit)
                             (zerop (process-exit-status probe))
                             (buffer-live-p buffer)
                             (let ((output (string-trim
                                            (with-current-buffer buffer
                                              (buffer-string)))))
                               (unless (string-empty-p output) output)))))
                   (memex--kill-buffer buffer)
                   (when version
                     (puthash key version memex--binary-versions))
                   (funcall callback version)))))
          (error
           (memex--kill-buffer buffer)
           (funcall callback nil)
           nil))))))

(defun memex--fail (errback symbol data)
  "Report the error SYMBOL carrying DATA to ERRBACK.
Reports through `message' instead when ERRBACK is nil, since a sentinel
cannot signal to the caller."
  (if errback
      (funcall errback (cons symbol data))
    (message "memex: %S" (cons symbol data))))

(defun memex--kill-buffer (buffer)
  "Kill BUFFER when it is live."
  (when (buffer-live-p buffer)
    (kill-buffer buffer)))

(defun memex--buffer-text (buffer)
  "Return BUFFER's text, or the empty string when it was killed."
  (if (buffer-live-p buffer)
      (with-current-buffer buffer (buffer-string))
    ""))

(defun memex--response-payload (decoded)
  "Return the response object in DECODED, or nil when it is malformed."
  (let ((payload (alist-get 'response decoded)))
    (and (consp payload)
         (consp (car payload))
         (stringp (alist-get 'kind payload))
         payload)))

(defun memex--dispatch-result (status output stderr executable callback errback)
  "Dispatch a finished request to CALLBACK or ERRBACK.
STATUS is the exit status, OUTPUT what memex wrote to stdout and
STDERR what it wrote to stderr.  EXECUTABLE is the binary that
answered.  CALLBACK receives the response payload; ERRBACK receives
the error object.  A protocol mismatch reaches ERRBACK once
EXECUTABLE's version is known; returns the process probing it while
the version is still to come."
  (let* ((decoded (and (zerop status)
                       (condition-case nil
                           (let ((envelope (memex--decode output)))
                             (and (listp envelope) envelope))
                         (json-error nil))))
         (payload (and decoded (memex--response-payload decoded))))
    (cond
     ((null decoded)
      (memex--fail errback 'memex-transport-error
                   (list :exit-status status :stderr stderr))
      nil)
     ((not (equal (alist-get 'protocol decoded) memex-protocol-version))
      (memex--binary-version-async
       executable
       (lambda (version)
         (memex--fail errback 'memex-protocol-error
                      (list :expected memex-protocol-version
                            :received (alist-get 'protocol decoded)
                            :version version)))))
     ((null payload)
      (memex--fail errback 'memex-transport-error
                   (list :exit-status status :stderr stderr))
      nil)
     ((equal (alist-get 'kind payload) "error")
      (memex--fail errback 'memex-rpc-error
                   (list :message (alist-get 'message payload)))
      nil)
     (t (funcall callback payload) nil))))

(defun memex--release (process stdout stderr)
  "Stop PROCESS's timers and delete it, its stderr pipe and its version probe.
STDOUT and STDERR are its buffers, killed as well."
  (dolist (key '(memex-grace memex-deadline))
    (when-let* ((timer (process-get process key)))
      (cancel-timer timer)))
  (let ((probe (process-get process 'memex-probe)))
    (dolist (each (list process (process-get process 'memex-stderr-pipe) probe))
      (when (processp each)
        (delete-process each)))
    (when (processp probe)
      (memex--kill-buffer (process-buffer probe))))
  (memex--kill-buffer stdout)
  (memex--kill-buffer stderr))

(defun memex--settle (process stdout stderr outcome)
  "Release PROCESS and call OUTCOME, unless PROCESS's request has settled.
STDOUT and STDERR are its buffers.  Returns non-nil when it settled now."
  (unless (process-get process 'memex-settled)
    (process-put process 'memex-settled t)
    (memex--release process stdout stderr)
    (funcall outcome)
    t))

(defun memex--dispatch-once (process stdout stderr executable callback errback)
  "Dispatch PROCESS's finished request, unless it was dispatched or settled.
STDOUT and STDERR are its buffers and EXECUTABLE the binary that
answered; CALLBACK and ERRBACK are as `memex--dispatch-result' takes
them.  The sentinels of PROCESS and of its stderr pipe and the grace
timer after PROCESS exits all call this, so the request is dispatched
by whichever comes first once the pipe has closed or the timer fired."
  (unless (or (process-get process 'memex-dispatched)
              (process-get process 'memex-settled))
    (process-put process 'memex-dispatched t)
    (let ((status (process-exit-status process))
          (output (memex--buffer-text stdout))
          (stderr-text (memex--buffer-text stderr)))
      (let ((probe
             (memex--dispatch-result
              status output stderr-text executable
              (lambda (payload)
                (memex--settle process stdout stderr
                               (lambda () (funcall callback payload))))
              (lambda (err)
                (memex--settle process stdout stderr
                               (lambda () (memex--fail errback (car err) (cdr err))))))))
        (when (and (processp probe) (not (process-get process 'memex-settled)))
          (process-put process 'memex-probe probe))))))

(defun memex--expire (process stdout stderr seconds errback)
  "Fail PROCESS's request through ERRBACK, SECONDS after it was sent.
STDOUT and STDERR are its buffers, killed with PROCESS and its pipe."
  (let ((stderr-text (memex--buffer-text stderr)))
    (memex--settle process stdout stderr
                   (lambda ()
                     (memex--fail errback 'memex-transport-error
                                  (list :timeout seconds :stderr stderr-text))))))

(defun memex-rpc (op fields callback &optional errback deadline)
  "Run OP with FIELDS through `memex rpc' and return the process.
FIELDS is an alist of request fields.  CALLBACK is called with the
response payload alist once memex exits, the envelope stripped and its
`kind' tag kept.  ERRBACK is called with the error object
\(SYMBOL . PLIST) instead when the request fails; without one the
failure is reported through `message'.  DEADLINE is the seconds the
request is given, by default `memex-rpc-timeout'; past it the request
fails and its process is killed.  A missing executable fails the
request through ERRBACK as well, before this returns nil.  Signals
`memex-error' before starting anything only when the request does not
encode."
  (let ((executable memex-executable)
        (request (condition-case err (memex--encode-request op fields)
                   (error (signal 'memex-error
                                  (list :message
                                        (format "cannot encode the %s request: %s"
                                                op (error-message-string err))))))))
    (if (not (executable-find executable))
        (progn
          (memex--fail errback 'memex-transport-error
                       (list :message (format "memex executable not found: %s"
                                              executable)))
          nil)
      (let* ((seconds (or deadline memex-rpc-timeout))
             (stdout (generate-new-buffer " *memex-rpc*" t))
             (stderr (generate-new-buffer " *memex-rpc-stderr*" t))
             (default-directory temporary-file-directory)
             (process
              (make-process
               :name "memex-rpc"
               :command (list executable "rpc")
               :buffer stdout
               :stderr stderr
               :connection-type 'pipe
               :coding 'utf-8-unix
               :noquery t
               :sentinel #'ignore))
             (pipe (get-buffer-process stderr))
             (dispatch (lambda ()
                         (memex--dispatch-once process stdout stderr executable
                                               callback errback))))
        (process-put process 'memex-stderr-pipe pipe)
        (process-put process 'memex-deadline
                     (run-at-time seconds nil #'memex--expire
                                  process stdout stderr seconds errback))
        (set-process-sentinel
         process
         (lambda (process _event)
           (unless (or (process-live-p process)
                       (process-get process 'memex-settled))
             (if (process-live-p pipe)
                 (unless (process-get process 'memex-grace)
                   (process-put process 'memex-grace
                                (run-at-time memex--stderr-grace nil dispatch)))
               (funcall dispatch)))))
        (when pipe
          (set-process-sentinel
           pipe
           (lambda (pipe _event)
             (unless (or (process-live-p pipe) (process-live-p process))
               (funcall dispatch)))))
        (condition-case send
            (progn (process-send-string process request)
                   (process-send-eof process))
          (error
           (memex--settle process stdout stderr
                          (lambda ()
                            (memex--fail errback 'memex-transport-error
                                         (list :exit-status (process-exit-status process)
                                               :stderr (error-message-string send)))))))
        process))))

(defun memex-cancel-rpc (process)
  "Abandon PROCESS's request, non-nil when it had not settled yet.
PROCESS, its stderr pipe, its timers and its buffers are released even
when PROCESS has exited and the request still waits on its stderr or
on the binary's version.  Returns nil when PROCESS is nil or its
request has settled, so calling it twice or on a completed request is
a no-op.  Neither the callback nor the errback of `memex-rpc' is called
and nothing is reported, since a cancelled request has not failed."
  (when (processp process)
    (memex--settle process (process-buffer process)
                   (when-let* ((pipe (process-get process 'memex-stderr-pipe)))
                     (process-buffer pipe))
                   #'ignore)))

(provide 'memex-core)
;;; memex-core.el ends here
