;; -*- mode: eask; lexical-binding: t -*-

(package "memex"
         "0.1.0"
         "Search indexed agent conversation history")

(website-url "https://github.com/srnnkls/memex.el")
(license "GPL-3.0-or-later")

(keywords "convenience" "tools" "matching")

(package-file "memex.el")

(source 'gnu)
(source 'nongnu)
(source 'melpa)

;; Every eask call rebuilds lectio from its clone under .eask with git.  A
;; git hook exports GIT_DIR and GIT_INDEX_FILE, which would point those git
;; calls at this checkout instead.
(dolist (variable '("GIT_DIR" "GIT_INDEX_FILE" "GIT_WORK_TREE"))
  (setenv variable))

(depends-on "emacs" "29.1")
(depends-on "lectio" :repo "srnnkls/lectio" :fetcher 'github)
(depends-on "magit-section" "4.0.0")
(depends-on "transient" "0.9.0")

;; The aggregate suite exercises the fallback where Consult cannot be loaded.
;; Installing it in that test environment changes five tests to the live path.
(development
 (depends-on "embark")
 (depends-on "evil")
 (depends-on "marginalia"))

(load-paths ".")

(files "memex*.el" "LICENSE"
       '(:exclude "memex*-tests.el"))

(defconst memex-test-file-spec
  '("memex-tests.el")
  "File spec for the aggregate ERT suite, which loads every other suite.")

(script "test"
        (let* ((default-directory (file-name-directory load-file-name))
               (files (eask-expand-file-specs memex-test-file-spec)))
          (unless files
            (error "No test file matches %S under %s"
                   memex-test-file-spec default-directory))
          (mapconcat #'identity
                     (cons "eask test ert"
                           (mapcar #'shell-quote-argument files))
                     " ")))

(add-hook 'eask-before-compile-hook
          (lambda ()
            (setq byte-compile-error-on-warn t)))
