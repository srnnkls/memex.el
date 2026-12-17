;;; memex-evil.el --- Evil bindings for the session viewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Sören Nikolaus

;; Author: Sören Nikolaus <soeren@code17.io>
;; Version: 0.1.0
;; Keywords: convenience, tools, matching
;; URL: https://github.com/srnnkls/memex.el

;;; Commentary:

;; `memex-session-mode' reaches its verbs on plain keys, all of which evil
;; normal state shadows.  `memex-evil-setup' gives each verb a normal-state
;; key of its own in the auxiliary keymap evil keeps inside
;; `memex-session-mode-map', so the major mode stays evil-agnostic and its
;; plain keys keep answering wherever evil is not.
;;
;; Motion stays evil's own, and so does every key the viewer is given:
;; `n' and `N' go on repeating a search.  Only `a' and `m', which append
;; and set a mark in a buffer that is never edited or marked, are taken:
;; they open the agent running the session and write it a message.
;; `i m' and `a m' select an entry, `i t' and `a t' a tool's block.  Neither evil nor the herdr bridge is loaded by
;; this file - the bindings are made when evil loads, and resume is reached
;; through an autoload.

;;; Code:

(require 'memex-view)

(declare-function evil-define-key* "evil-core"
                  (state keymap key def &rest bindings))
(declare-function evil-jump-backward "evil-commands" nil t)
(declare-function evil-jump-forward "evil-commands" nil t)

(autoload 'memex-herdr-resume "memex-herdr" nil t)
(autoload 'memex-anchor-show "memex-anchor" nil t)
(autoload 'memex-anchor-message "memex-anchor" nil t)

(defun memex-evil-setup ()
  "Give the session viewer's verbs a key in evil normal state.
`M-n' and `M-p' walk the records, keeping Emacs's own sense of a next
and a previous element, since evil's `g n' and `g p' are match motions.
The rest sit under evil's `g' prefix, which is where a mode's own verbs
belong: `g TAB' folds a tool result, `g f' chooses what the transcript
shows, `g s' searches the session and `g r' resumes it in herdr.  `g U',
`g A', `g T' and `g S' put one kind of entry in or out of the view,
taking evil's `g' prefix rather than the bare keys the viewer binds them
on, which normal state spends on its own verbs.

`a' opens the agent still running the session at the record at point,
and `m' writes that agent a message; `g a' stays the older key for the
first.

`q' and `g Q' quit the viewer through `memex-view-quit'.  The `q' that
magit-section's evil bindings would otherwise lend the viewer is
`quit-window', and a popup framework that remaps it closes the window
the transcript borrowed rather than handing it back.

`C-o' and `C-i' walk evil's jump list.  magit-section's evil bindings
spend `TAB', which a terminal cannot tell from `C-i', on folding a
section; the fold stays on the `<tab>' key a graphical frame sends."
  (evil-define-key* 'normal memex-session-mode-map
                    (kbd "C-o") #'evil-jump-backward
                    (kbd "C-i") #'evil-jump-forward
                    [C-i] #'evil-jump-forward
                    (kbd "<tab>") #'magit-section-toggle
                    (kbd "M-n") #'memex-view-next-record
                    (kbd "M-p") #'memex-view-previous-record
                    (kbd "g TAB") #'memex-view-toggle-tool-content
                    (kbd "g f") #'memex-view-filter
                    (kbd "g U") #'memex-view-toggle-human
                    (kbd "g A") #'memex-view-toggle-assistant
                    (kbd "g T") #'memex-view-toggle-tool
                    (kbd "g S") #'memex-view-toggle-system
                    (kbd "g W") #'memex-view-widen
                    (kbd "g s") #'memex-view-search-in-session
                    (kbd "g b") #'memex-view-switch-buffer
                    (kbd "g r") #'memex-herdr-resume
                    (kbd "g a") #'memex-anchor-show
                    (kbd "a") #'memex-anchor-show
                    (kbd "m") #'memex-anchor-message
                    (kbd "q") #'memex-view-quit
                    (kbd "g Q") #'memex-view-quit))

(with-eval-after-load 'evil (memex-evil-setup))

(declare-function evil-range "evil-common" (beg end &optional type &rest properties))

(defun memex-evil--range (class inner type)
  "Return the evil range of the CLASS section at point, INNER or whole.
TYPE is the type the operator asked for, else the text is charwise."
  (pcase (memex-view-section-bounds class inner)
    (`(,beg . ,end) (evil-range beg end (or type 'exclusive)))
    (_ (user-error "No %s at point"
                   (if (eq class 'memex-view-tool-section) "tool block" "message")))))

(defconst memex-evil-text-objects
  '((memex-evil-inner-message "i m" memex-view-record-section t)
    (memex-evil-a-message "a m" memex-view-record-section nil)
    (memex-evil-inner-tool "i t" memex-view-tool-section t)
    (memex-evil-a-tool "a t" memex-view-tool-section nil))
  "The viewer's text objects: command, key, the section it selects, inner.
The m object is one entry of the transcript and the t object a block of
what a tool was given or returned; the inner object leaves out the heading.")

(defun memex-evil-text-objects-setup ()
  "Define the viewer's text objects and bind them in its own keymap.
They are bound for operator and visual state on the viewer's map alone,
so evil's own `i t' and `a t' keep selecting tags everywhere else.
Defined only once evil is loaded, since the definition is evil's macro."
  (pcase-dolist (`(,name ,key ,class ,inner) memex-evil-text-objects)
    (eval `(evil-define-text-object ,name (_count &optional _beg _end type)
             ,(format "Select %s the %s at point."
                      (if inner "inside" "all of")
                      (if (eq class 'memex-view-tool-section) "tool block" "message"))
             (memex-evil--range ',class ,inner type))
          t)
    (evil-define-key* '(operator visual) memex-session-mode-map (kbd key) name)))

(with-eval-after-load 'evil (memex-evil-text-objects-setup))

(declare-function transient-suffix-put "transient" (prefix loc prop value))
(declare-function evil-make-overriding-map "ext:evil-core" (keymap &optional state copy))
(defvar evil-normal-state-map)
(defvar evil-motion-state-map)
(defvar memex-status-mode-map)

(defconst memex-evil-status-renames '(("g" . "gr") ("P" . "p"))
  "Dashboard keys that evil's normal state keeps for itself.
Each pair is a key in `memex-status-mode-map' and the key its command
moves to, leaving evil its `g' prefix and its `P' paste.")

(defun memex-evil--own (key)
  "Return evil's normal-state binding of KEY, a fresh prefix where it is one.
The fresh prefix inherits evil's, so binding into it leaves evil's alone."
  (let ((own (delq nil (list (keymap-lookup evil-normal-state-map key)
                             (keymap-lookup evil-motion-state-map key)))))
    (if (keymapp (car own))
        (let ((prefix (make-sparse-keymap)))
          (set-keymap-parent prefix (make-composed-keymap (seq-filter #'keymapp own)))
          prefix)
      (car own))))

(defun memex-evil-status-setup ()
  "Put the dashboard's keys ahead of evil's normal state.
Keys other packages add to `memex-status-mode-map' later take effect
too, since evil consults the keymap itself."
  (evil-make-overriding-map memex-status-mode-map 'normal)
  (pcase-dolist (`(,key . ,_) memex-evil-status-renames)
    (evil-define-key* 'normal memex-status-mode-map (kbd key) (memex-evil--own key)))
  (pcase-dolist (`(,key . ,moved) memex-evil-status-renames)
    (let ((command (keymap-lookup memex-status-mode-map key)))
      (evil-define-key* 'normal memex-status-mode-map (kbd moved) command)
      (transient-suffix-put 'memex-status-dispatch command :key moved))))

(with-eval-after-load 'evil
  (with-eval-after-load 'memex-status (memex-evil-status-setup)))

(provide 'memex-evil)
;;; memex-evil.el ends here
