;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; -------------------------------
;; Packages repository
;; -------------------------------
(after! package
  (add-to-list 'package-archives '("etaf" . "https://etaf.top/packages/")))

;; Once etaf is installed, add the installed directories to load-path directly:
(let* ((elpa (file-name-concat doom-local-dir "elpa/"))
       (dirs (and (file-directory-p elpa)
                  (directory-files elpa t "\\`\\(etaf\\(-[a-z]+\\)?\\|ebox\\|ecss\\)-[0-9.]+\\'"))))
  (if (seq-some (lambda (d) (string-match-p "/etaf-md-" d)) dirs)
      (dolist (d dirs)                    ; fast path: no package.el
        (add-to-list 'load-path d)
        (dolist (al (directory-files d t "-autoloads\\.el\\'"))
          (load al nil t)))
    ;; Load package only if needed
    (require 'package)
    ;; Read metadata of installed packages without activating all of them
    (package-initialize t)
    (dolist (pkg '(etaf-install etaf-md))
      (unless (package-installed-p pkg) (package-install pkg))
      (package-activate pkg))))

;; -------------------------------
;; Globals & defaults
;; -------------------------------

(use-package! emacs
  :config
  ;;(setq shell-file-name (executable-find "bash"))
  (setq shell-file-name "/usr/local/bin/bash")
  ;; Fix for https://debbugs.gnu.org/cgi/bugreport.cgi?bug=44007
  ;; Taken from: https://www.reddit.com/r/emacs/comments/17nl7cw/comment/k7u1ueu/?utm_source=share&utm_medium=web2x&context=3
  (setq process-adaptive-read-buffering nil)
  (setq read-process-output-max (* 4 1024 1024))

  (setq default-directory "~")
  (setq delete-by-moving-to-trash t)
  (setq auto-save-default t))

;; -------------------------------
;; Evil
;; -------------------------------
(load! "+evil.el")

;; -------------------------------
;; Editor and UI
;; -------------------------------
(load! "+editor+ui.el")

;; -------------------------------
;; Shells and terminals
;; -------------------------------
(load! "+shell+terminal.el")

;; -------------------------------
;; Dired and Tramp
;; -------------------------------
(load! "+dired+tramp.el")

;; -------------------------------
;; Spelling and grammar
;; -------------------------------
(load! "+spelling+grammar.el")

;; -------------------------------
;; Programming languages and modes
;; -------------------------------
(use-package! rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(load! "+lang+go.el")
(load! "+lang+dart.el")
(load! "+lang+web.el")
(load! "+lang+json.el")
(load! "+lang+sql.el")

;; -------------------------------
;; org-mode and other documents
;; -------------------------------
(load! "+org+doc.el")

;; -------------------------------
;; Internet services & multimedia
;; -------------------------------
(load! "+internet+multimedia.el")

;; -------------------------------
;; Edit with emacs Everywhere
;; https://github.com/dmgerman/editWithEmacs.spoon
;; -------------------------------
(if (featurep :system 'macos)
    (load! "../.hammerspoon/Spoons/editWithEmacs.spoon/hammerspoon.el"))

;; -------------------------------
;; Mail
;; -------------------------------
(load! "+mail.el")

;; -------------------------------
;; Calendar
;; -------------------------------
(load! "+calendar.el")

;; -------------------------------
;; GPX, maps, GIS
;; -------------------------------
(load! "+geo.el")
