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

;; `eask lint indent' installs any dependency that is missing, and installing
;; lectio clones it with git.  A git hook exports GIT_DIR and GIT_INDEX_FILE,
;; which would point that clone at this checkout instead.
(dolist (variable '("GIT_DIR" "GIT_INDEX_FILE" "GIT_WORK_TREE"))
  (setenv variable))

;; Cloning lectio would also record its checkout in the project list, a file
;; outside .eask.
(setq package-vc-register-as-project nil)

(depends-on "emacs" "29.1")
(depends-on "lectio" :vc "https://github.com/srnnkls/lectio")
(depends-on "magit-section" "4.0.0")
(depends-on "transient" "0.9.0")

;; The aggregate suite exercises the fallback where Consult cannot be loaded.
;; Installing it in that test environment changes five tests to the live path.
;;
;; `eask lint package' installs a missing package-lint into eask's global
;; directory, and the package list it then lints against has lost lectio.
(development
 (depends-on "embark")
 (depends-on "evil")
 (depends-on "marginalia")
 (depends-on "package-lint"))

(load-paths ".")

(files "memex*.el" "LICENSE"
       '(:exclude "memex*-tests.el"))

(defconst memex-test-file-spec
  '("memex-tests.el")
  "File spec for the aggregate ERT suite, which loads every other suite.")

(load (expand-file-name ".loqui/elisp/strict.el"
                        (file-name-directory load-file-name))
      nil t)

(script "test" (loqui-eask-command "eask test ert" memex-test-file-spec))
