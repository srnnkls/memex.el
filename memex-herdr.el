;;; memex-herdr.el --- Resume an indexed session in a herdr tab -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Sören Nikolaus

;; Author: Sören Nikolaus <soeren@code17.io>
;; Version: 0.1.0
;; Keywords: convenience, tools, matching
;; URL: https://github.com/srnnkls/memex.el

;;; Commentary:

;; `memex-herdr-resume' takes a session memex indexed back to a live
;; agent: herdr resumes it with the harness of its source, in a tab at
;; the session's working directory.  A session memex knows
;; no resume command for, and one whose transcript is gone from disk, are
;; shown in the read-only viewer instead.
;;
;; Sessions are looked up over memex's RPC, filtered to the `session_id'
;; at the `source_path' asked for - a `session_id' names a session only
;; along with the transcript it was read from.
;;
;; `memex-herdr-open-agent-session' goes the other way: from the terminal
;; of an agent herdr attached, to the indexed transcript of the session it
;; is running.  herdr reports that session by id or by transcript path and
;; the viewer is keyed by both, so the same lookup pairs them.  A session
;; memex has not indexed yet is indexed once, in the background, and
;; looked up again.
;;
;; herdr and the `+ws-pin' helpers of the user's Doom configuration are
;; both optional: each is probed for at call time and its absence costs
;; only the feature it carries.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'memex-core)
(require 'memex-api)
(require 'memex-completion)
(require 'memex-view)
(require 'transient)
(require 'eieio)

(declare-function memex-anchor--herdr-p "memex-anchor" ())
(declare-function memex-anchor-resume "memex-anchor" (record resume))
(declare-function herdr-agent-resume "ext:herdr-agent"
                  (kind name reference &rest keys))
(declare-function herdr-agent-session-pane "ext:herdr-agent" (session))
(declare-function herdr-api-pane-get "ext:herdr-api" (pane-id))
(defvar herdr-session)
(defvar herdr-socket-path)
(defvar herdr-agent-harnesses)
(declare-function +ws-pin-of "ext:+workspace-pins" (buffer))
(declare-function +ws-pin-buffer "ext:+workspace-pins"
                  (buffer &optional workspace))
(declare-function +ws-pin-follow "ext:+workspace-pins" (buffer))
(declare-function transient-append-suffix "transient" (prefix loc suffix &optional keep-other))
(declare-function herdr-read-agent "ext:herdr" (prompt &optional entries))
(declare-function herdr--prune-session-targets "ext:herdr" (entries))
(declare-function herdr-agent--send-candidates "ext:herdr-agent" ())
(declare-function herdr-agent--workspace-entries "ext:herdr-agent" (entries))
(declare-function transient-get-suffix "transient" (prefix loc))

(defconst memex-herdr--branch-window 50
  "How many of a directory's newest sessions are searched for a branch.")

(defcustom memex-herdr-display-action nil
  "How the bridge shows the viewer it opens from a herdr terminal.
Nil leaves the choice to `display-buffer' and whatever the editor's own
window rules say, which is where a popup framework keeps its opinion.
A rule in `display-buffer-alist' outranks whatever is set here."
  :type 'sexp
  :group 'memex)

(defun memex-herdr--display (buffer)
  "Show BUFFER in the workspace it belongs to.
An unpinned buffer is pinned to the current workspace and one already
pinned is followed to its own.  Following is idempotent and so is the
`display-buffer' advice the pins install, so neither switches twice.
Where the viewer goes is `display-buffer''s to decide, so a window rule
of the editor's places it as it places any other buffer."
  (when (fboundp '+ws-pin-of)
    (if (+ws-pin-of buffer)
        (when (fboundp '+ws-pin-follow) (+ws-pin-follow buffer))
      (when (fboundp '+ws-pin-buffer) (+ws-pin-buffer buffer))))
  (display-buffer buffer memex-herdr-display-action))

;;;###autoload
(defun memex-herdr-open-session (session-id source-path &optional doc-id)
  "Show the session SESSION-ID at SOURCE-PATH and return its process.
Point lands on the record DOC-ID, or at the start of the transcript
without one.  The viewer goes up in the workspace the session is pinned
to where the `+ws-pin' helpers are installed, and in whatever window
`display-buffer' picks where they are not."
  (memex-view-session session-id source-path doc-id #'memex-herdr--display))

(defun memex-herdr--ready ()
  "Ready the session lookup, refusing without `memex-executable' on PATH.
The lookup shells it out, so a resume without it on PATH comes back with
no row and reads as a session out of the lookup window; refusing here is
what keeps the two apart."
  (unless (executable-find memex-executable)
    (user-error "Memex executable not found: %s" memex-executable)))

(defun memex-herdr--sessions (callback &rest keys)
  "Call CALLBACK with the sessions KEYS select, newest first.
KEYS are `memex-api-sessions' keywords.  A request that fails answers
with no rows, which every caller reports as the session it could not
find."
  (apply #'memex-api-sessions callback
         :errback (lambda (_failure) (funcall callback nil))
         keys))

(defun memex-herdr--row (session-id source-path callback)
  "Call CALLBACK with what memex knows of SESSION-ID at SOURCE-PATH, or nil."
  (memex-herdr--sessions
   (lambda (rows)
     (funcall callback
              (seq-find (lambda (row)
                          (and (equal (alist-get 'session_id row) session-id)
                               (equal (alist-get 'source_path row) source-path)))
                        rows)))
   :session-id session-id :source-path source-path :limit 2))

(defun memex-herdr--directory (row)
  "Return the directory a resume of ROW begins in.
The session's own working directory, else the root of the repository it
was recorded in, else the directory its transcript sits in."
  (or (alist-get 'cwd row)
      (alist-get 'git_root row)
      (file-name-directory (alist-get 'source_path row))))

(defcustom memex-herdr-start-timeout 20000
  "Milliseconds herdr waits for a resumed agent to come up.
herdr answers only once it has seen the agent it was asked for in the
pane, so this is also how long a refused resume takes to report."
  :type 'natnum
  :group 'memex)

(defun memex-herdr--reference (row command)
  "Return the session reference COMMAND resumes ROW by.
memex records a resume as the harness's own command line, whose last
word names the session: by id for most harnesses, by transcript path
for some."
  (or (car (last (ignore-errors (split-string-shell-command command))))
      (alist-get 'session_id row)))

(defun memex-herdr--start (row command &optional attach)
  "Resume ROW's session in a new herdr tab and return the tab's pane.
COMMAND is the resume command memex recorded for it.  ATTACH non-nil
attaches the agent's terminal as well."
  (let ((kind (alist-get 'source row)))
    (unless (or (fboundp 'herdr-agent-resume) (require 'herdr-agent nil t))
      (user-error "Herdr is not installed"))
    (unless (assoc kind herdr-agent-harnesses)
      (user-error "Herdr has no harness for %s sessions" (or kind "these")))
    (condition-case failure
        (herdr-agent-session-pane
         (herdr-agent-resume kind nil (memex-herdr--reference row command)
                             :project-root (memex-herdr--directory row)
                             :attach attach
                             :timeout-ms memex-herdr-start-timeout))
      (herdr-error (user-error "Cannot resume in herdr: %s"
                               (error-message-string failure))))))

;;;###autoload
(defun memex-herdr-resume (record)
  "Resume the session RECORD belongs to in a Herdr terminal.
RECORD is the alist carried by Memex selectors and session buffers.  An
existing agent is attached by exact session reference; otherwise the
same anchor resolver starts it from Memex's recorded resume command.
Missing transcripts or resume commands open the indexed session."
  (interactive
   (list (if (derived-mode-p 'memex-session-mode)
             (list (cons 'session_id memex-view-session-id)
                   (cons 'source_path memex-view-source-path)
                   (cons 'source memex-view-source))
           (memex-read-session))))
  (let ((session-id (alist-get 'session_id record))
        (source-path (alist-get 'source_path record))
        (source (alist-get 'source record))
        (doc-id (alist-get 'doc_id record)))
    (memex-herdr--ready)
    (if (not (file-exists-p source-path))
        (progn
          (message "memex resume: nothing is left at %s, showing what memex indexed"
                   source-path)
          (memex-herdr-open-session session-id source-path doc-id))
      (memex-herdr--row
       session-id source-path
       (lambda (row)
         (let ((command (alist-get 'resume_cmd row)))
           (condition-case failure
               (cond
                ((null row)
                 (user-error "Memex has indexed no session %s at %s"
                             session-id source-path))
                ((or (null command) (string-empty-p command))
                 (message "memex resume: no %s resume command for this session, showing the transcript"
                          source)
                 (memex-herdr-open-session session-id source-path doc-id))
                ((not (require 'memex-anchor nil t))
                 (user-error "Memex anchor support is unavailable"))
                ((not (memex-anchor--herdr-p))
                 (user-error "Herdr is not installed"))
                (t (memex-anchor-resume record (cons command row))))
             (user-error (message "%s" (error-message-string failure))))))))))

;;;; Reading the session an attached agent is running

(declare-function herdr-agent-buffer-target "ext:herdr-agent" (buffer))

(defun memex-herdr--attached-agent (buffer)
  "Return the herdr agent whose terminal is drawn in BUFFER, or nil.
The agent is looked for on every herdr server Emacs talks to, matched by
the server and terminal herdr stamped on BUFFER when it attached it."
  (when-let* (((buffer-live-p buffer))
              ((or (fboundp 'herdr-agent-buffer-target)
                   (require 'herdr-agent nil t)))
              (target (herdr-agent-buffer-target buffer)))
    (seq-find (lambda (agent)
                (equal (cons (alist-get 'server_key agent)
                             (alist-get 'terminal_id agent))
                       target))
              (memex-herdr--running-agents))))

(defun memex-herdr--newest-branch (row rows)
  "Return the newest of ROWS branched from ROW at any depth, else ROW.
ROWS are newest first, as `memex sessions' answers."
  (let ((seen (list (alist-get 'session_id row))))
    (while-let ((branch (seq-find
                         (lambda (candidate)
                           (and (equal (alist-get 'forked_from candidate)
                                       (alist-get 'session_id row))
                                (not (member (alist-get 'session_id candidate)
                                             seen))))
                         rows)))
      (push (alist-get 'session_id branch) seen)
      (setq row branch))
    row))

(defun memex-herdr--ref-row (reference directory callback)
  "Call CALLBACK with the session memex indexed for herdr's REFERENCE, or nil.
herdr names a session by id or by transcript path and the viewer needs
both, so the index is what pairs the one herdr reports with the other.
A session branched since herdr last heard from the agent is the one the
agent is writing, so the newest branch among the latest sessions of
DIRECTORY, else of the session's own directory, is taken."
  (let* ((value (alist-get 'value reference))
         (field (pcase (alist-get 'kind reference)
                  ("id" 'session_id)
                  ("path" 'source_path))))
    (if (not (and value field))
        (funcall callback nil)
      (memex-herdr--sessions
       (lambda (rows)
         (let* ((row (seq-find (lambda (row) (equal (alist-get field row) value))
                               rows))
                (directory (and row (or directory (alist-get 'cwd row)))))
           (if directory
               (memex-herdr--sessions
                (lambda (candidates)
                  (funcall callback (memex-herdr--newest-branch row candidates)))
                :cwd directory :limit memex-herdr--branch-window)
             (funcall callback row))))
       (if (eq field 'session_id) :session-id :source-path) value
       :limit 2))))

;;;###autoload
(defun memex-herdr-session-scope (reference directory callback)
  "Call CALLBACK with the session scope for herdr's REFERENCE, or nil.
REFERENCE is the `agent_session' record herdr reports for an agent and
DIRECTORY is where that agent works.  The scope is a plist of `:source',
`:session-id' and `:source-path', which is one element of the scope
`memex-search-in-sessions' takes."
  (memex-herdr--ref-row
   reference directory
   (lambda (row)
     (funcall callback
              (and row
                   (list :source (alist-get 'source row)
                         :session-id (alist-get 'session_id row)
                         :source-path (alist-get 'source_path row)))))))

;;;; The session a pane attached to a background job shows

(defcustom memex-herdr-claude-jobs-directory "~/.claude/jobs"
  "Where Claude keeps the state of its background jobs.
A pane running `claude attach JOB' shows the session JOB's state names."
  :type 'directory
  :group 'memex)

(defun memex-herdr--attached-job (agent)
  "Return the Claude job AGENT's pane is attached to, or nil."
  (when-let* ((pane (alist-get 'pane_id agent))
              ((equal (alist-get 'agent agent) "claude"))
              ((fboundp 'herdr-api-pane-get))
              (info (ignore-errors
                      (let* ((value (alist-get 'session agent))
                             (herdr-socket-path (if (and value
                                                         (not (equal value herdr-session)))
                                                    nil
                                                  herdr-socket-path))
                             (herdr-session (or value herdr-session)))
                        (herdr-api-pane-get pane))))
              (argv (alist-get 'argv (alist-get 'foreground_process
                                                (alist-get 'pane info))))
              (tail (member "attach" (cdr argv))))
    (cadr tail)))

(defun memex-herdr--agent-reference (agent)
  "Return the session reference for AGENT, as herdr's `agent_session' is.
A pane attached to a background job is answered from the job, which
herdr does not hear of; any other from what herdr reports."
  (or (when-let* ((job (memex-herdr--attached-job agent))
                  (state (expand-file-name
                          (concat (file-name-nondirectory job) "/state.json")
                          memex-herdr-claude-jobs-directory))
                  ((file-readable-p state))
                  (session (ignore-errors
                             (alist-get 'sessionId
                                        (json-parse-string
                                         (with-temp-buffer
                                           (insert-file-contents state)
                                           (buffer-string))
                                         :object-type 'alist)))))
        `((source . "herdr:claude") (agent . "claude")
          (kind . "id") (value . ,session)))
      (alist-get 'agent_session agent)))

;;;###autoload
(defun memex-herdr-open-agent (agent)
  "Show memex's transcript of the session AGENT is running.
AGENT is a row of the agents herdr reports.  The transcript is the whole
conversation, including what the terminal has scrolled past, and reading
it leaves the agent alone.

A session memex has not indexed yet is indexed in the background and
opened once it is; one herdr has not reported, or indexing does not
find, is refused by name rather than opened empty."
  (let ((reference (memex-herdr--agent-reference agent)))
    (unless reference
      (user-error "Herdr reports no session for %s"
                  (or (alist-get 'name agent) (alist-get 'agent agent)
                      "this agent")))
    (memex-herdr--ready)
    (let* ((directory (alist-get 'cwd agent))
           (missing (format "Memex has indexed no session %s"
                            (alist-get 'value reference)))
           (open (lambda (row)
                   (memex-herdr-open-session (alist-get 'session_id row)
                                             (alist-get 'source_path row)))))
      (memex-herdr--ref-row
       reference directory
       (lambda (row)
         (if row
             (funcall open row)
           (message "memex: indexing...")
           (memex-api-index
            (lambda (_result)
              (memex-herdr--ref-row
               reference directory
               (lambda (row)
                 (if row (funcall open row) (message "%s" missing)))))
            :errback (lambda (_failure) (message "%s" missing)))))))))

(defun memex-herdr--running-agents ()
  "Return the agents herdr reports, refusing without herdr itself."
  (unless (or (fboundp 'herdr-agent--send-candidates)
              (require 'herdr-agent nil t))
    (user-error "Reading an agent requires herdr"))
  (let ((entries (herdr-agent--send-candidates)))
    (herdr--prune-session-targets entries)
    entries))

;;;###autoload
(defun memex-herdr-switch-session (&optional all)
  "Read one of this workspace's agents and show its transcript.
The agents are the ones `herdr-switch-agent' offers, in the same rows
and the same order; ALL, the prefix argument, offers every agent running
instead.  The agent keeps running and its terminal stays where it is:
this reads what it has said, not what it is doing."
  (interactive "P")
  (let* ((entries (memex-herdr--running-agents))
         (pool (if all entries (herdr-agent--workspace-entries entries))))
    (unless pool
      (user-error "No herdr agent is running"))
    (memex-herdr-open-agent
     (herdr-read-agent (if all "Transcript of agent: " "Transcript of agent here: ")
                       pool))))

;;;###autoload
(defun memex-herdr-open-agent-session (&optional buffer)
  "Show memex's transcript of the session the agent in BUFFER is running.
BUFFER defaults to the current one and is an attached herdr terminal."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (agent (memex-herdr--attached-agent buffer)))
    (unless agent
      (user-error "No herdr agent is attached to %s" (buffer-name buffer)))
    (memex-herdr-open-agent agent)))

;;;###autoload
(defun memex-herdr-setup ()
  "Offer an attached agent's transcript from herdr's own transient.
Absent herdr the command remains, reachable by name; this only puts it
where the rest of the agent commands are.  Herdr binds `x' to stopping an
agent, so the transcript goes under `v'."
  (when (and (fboundp 'transient-append-suffix)
             (not (ignore-errors (transient-get-suffix 'herdr-transient "v"))))
    (ignore-errors
      (transient-append-suffix 'herdr-transient "i"
        '("v" "memex transcript" memex-herdr-open-agent-session)))))

(with-eval-after-load 'herdr-transient (memex-herdr-setup))
;;;###autoload (with-eval-after-load 'herdr-transient (memex-herdr-setup))

;;;; The dashboard's own searches

(declare-function memex-search-in-sessions "memex" (scope &optional mode initial))
(declare-function herdr-status-visible-agents "ext:herdr-status" ())
(declare-function herdr-herd-member-entries "ext:herdr-herd" (name))
(declare-function herdr-entry-label "ext:herdr" (entry))
(declare-function magit-current-section "ext:magit-section" ())
(defvar herdr-status-mode-map)

(defun memex-herdr--dashboard-p ()
  "Return non-nil when point stands in herdr's dashboard."
  (and (fboundp 'herdr-status-visible-agents)
       (derived-mode-p 'herdr-status-mode)))

(defun memex-herdr--agents-at-point ()
  "Return the agent entries the dashboard section at point stands for.
An agent row is itself; a herd is its live members; anywhere else in the
dashboard is every agent the filters leave.  Outside the dashboard there
is nothing to narrow by and the answer is nil."
  (when-let* (((memex-herdr--dashboard-p))
              (section (magit-current-section)))
    (pcase (oref section type)
      ('herdr-status-agent (list (oref section value)))
      ('herdr-status-herd (herdr-herd-member-entries (oref section value)))
      (_ (herdr-status-visible-agents)))))

(defun memex-herdr--scope (entries callback)
  "Call CALLBACK with the session scope covering ENTRIES, in their order.
An entry herdr reports no session for, or memex has not indexed, drops out."
  (let* ((scopes (make-vector (length entries) nil))
         (left (length entries))
         (settle (lambda ()
                   (when (zerop (setq left (1- left)))
                     (funcall callback (delq nil (append scopes nil)))))))
    (if (null entries)
        (funcall callback nil)
      (seq-do-indexed
       (lambda (entry index)
         (if-let* ((reference (memex-herdr--agent-reference entry)))
             (memex-herdr-session-scope
              reference (alist-get 'cwd entry)
              (lambda (scope)
                (aset scopes index scope)
                (funcall settle)))
           (funcall settle)))
       entries))))

(defun memex-herdr--scope-at-point (callback)
  "Call CALLBACK with the scope for the section at point.
Nil means a search across everything and is answered only where point
asked for one.  Agents whose sessions memex has all missed are reported,
not widened to everything."
  (let ((entries (memex-herdr--agents-at-point)))
    (if (null entries)
        (funcall callback nil)
      (memex-herdr--scope
       entries
       (lambda (scope)
         (if scope
             (funcall callback scope)
           (message "Memex has indexed no session of %s"
                    (if (cdr entries) "these agents" "this agent"))))))))

;;;###autoload
(defun memex-herdr-search (&optional mode)
  "Search memex over the sessions the dashboard section at point stands for.
MODE is `lexical', `semantic' or `hybrid'."
  (interactive)
  (memex-herdr--scope-at-point
   (lambda (scope)
     (run-at-time 0 nil #'memex-search-in-sessions scope mode))))

;;;###autoload
(defun memex-herdr-search-globally (&optional mode)
  "Search memex across every indexed session, ignoring point.
MODE is `lexical', `semantic' or `hybrid'."
  (interactive)
  (memex-search-in-sessions nil mode))

(defun memex-herdr--session-at-point (callback)
  "Call CALLBACK with the scope entry of the single agent at point."
  (let ((entries (memex-herdr--agents-at-point)))
    (unless (and entries (null (cdr entries)))
      (user-error "Point is on no single agent"))
    (memex-herdr--scope
     entries
     (lambda (scope)
       (if scope
           (funcall callback (car scope))
         (message "Memex has indexed no session of this agent"))))))

;;;###autoload
(defun memex-herdr-transcript-at-point ()
  "Show the transcript of the session the agent at point is running."
  (interactive)
  (memex-herdr--session-at-point
   (lambda (scope)
     (memex-herdr-open-session (plist-get scope :session-id)
                               (plist-get scope :source-path)))))

;;;###autoload
(defun memex-herdr-resume-at-point ()
  "Resume the session the agent at point is running in a herdr tab."
  (interactive)
  (memex-herdr--session-at-point
   (lambda (scope)
     (memex-herdr-resume
      `((session_id . ,(plist-get scope :session-id))
        (source_path . ,(plist-get scope :source-path))
        (source . ,(plist-get scope :source)))))))

(defun memex-herdr--scope-description ()
  "Return what a search from point would be narrowed to."
  (let ((entries (memex-herdr--agents-at-point)))
    (cond
     ((null entries) "search everything")
     ((null (cdr entries)) (format "search %s" (herdr-entry-label (car entries))))
     (t (format "search %d listed agents" (length entries))))))

;;;###autoload
(transient-define-prefix memex-herdr-dispatch ()
  "Search and read the history of the agents herdr runs."
  [["Scope"
    ("s" memex-herdr-search :description memex-herdr--scope-description)
    ("g" "search everything" memex-herdr-search-globally)]
   ["Mode"
    ("S" "semantic" (lambda () (interactive) (memex-herdr-search 'semantic)))
    ("L" "lexical" (lambda () (interactive) (memex-herdr-search 'lexical)))
    ("H" "hybrid" (lambda () (interactive) (memex-herdr-search 'hybrid)))]
   ["This agent"
    ("RET" "transcript" memex-herdr-transcript-at-point)
    ("r" "resume" memex-herdr-resume-at-point)]])

(defun memex-herdr--free-key-p (map key)
  "Return non-nil when KEY in MAP is unbound or already memex's own."
  (let ((bound (keymap-lookup map key)))
    (or (null bound)
        (and (symbolp bound)
             (string-prefix-p "memex-" (symbol-name bound))))))

(defun memex-herdr-install-keys ()
  "Bind the search keys in herdr's dashboard.
The dashboard knows nothing of memex; what it offers is a keymap, and
this is memex taking it up where both are installed.  A key someone else
has already bound is left alone, so loading memex after a configuration
has had its say does not undo it."
  (when (boundp 'herdr-status-mode-map)
    (dolist (binding '(("s" . memex-herdr-search) ("m" . memex-herdr-dispatch)
                       ("t" . memex-herdr-transcript-at-point)))
      (when (memex-herdr--free-key-p herdr-status-mode-map (car binding))
        (keymap-set herdr-status-mode-map (car binding) (cdr binding))))))

;;;###autoload
(defun memex-herdr-install-dashboard ()
  "Offer memex's search commands from herdr's dashboard, where herdr is installed.
The dashboard knows nothing of memex; what it offers is a keymap and a
transient, and this is memex taking both up."
  (memex-herdr-install-keys)
  (when (and (fboundp 'transient-append-suffix)
             (not (ignore-errors
                    (transient-get-suffix 'herdr-status-dispatch "m"))))
    (ignore-errors
      (transient-append-suffix 'herdr-status-dispatch '(0 -1)
        ["Search"
         ("s" "search" memex-herdr-search)
         ("m" "memex" memex-herdr-dispatch)]))))

(with-eval-after-load 'herdr-status (memex-herdr-install-dashboard))
;;;###autoload (with-eval-after-load 'herdr-status (memex-herdr-install-dashboard))

(provide 'memex-herdr)
;;; memex-herdr.el ends here
