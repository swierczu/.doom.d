;;; +shell+terminal.el -*- lexical-binding: t; -*-

(after! shell
  (setq-default explicit-shell-file-name "/usr/local/bin/fish"))

(use-package! eshell
  :defer t
  :custom
  (eshell-visual-commands nil)
  :config
  (map! :mode eshell-mode
        :i "C-r" #'consult-history
        :i "RET" #'eshell-send-input
        (:when (featurep :system 'macos)
          :i "M-RET" #'detached-eshell-send-input)))

(use-package ghostel
  :defer 2
  :config
  (ghostel-status-indicator-mode t)
  (setq ghostel-module-auto-install 'download)
  (map! :leader
        :desc "Switch ghostel terminal" "b T" #'ghostel-list-buffers))

(use-package ghostel-eshell
  :hook
  (eshell-load . ghostel-eshell-visual-command-mode))

(use-package ghostel-compile
  :after compile
  :config (ghostel-compile-global-mode))

(use-package ghostel-shell-command
  :defer 2
  :config (ghostel-shell-command-global-mode))

(use-package ghostel-comint
  :after comint
  :config (ghostel-comint-global-mode))

(use-package ghostel-org
  :after (org ghostel))

(use-package! eat
  ;; :disabled t
  ;; Don't forget to run tic -x eat.ti (found on the source)
  ;; or run https://elpa.nongnu.org/nongnu-devel/doc/eat.html#Not-Recognized
  :defer t
  :hook (eshell-load . eat-eshell-mode))

(use-package! vterm
  :disabled t
  :defer t
  :config
  (setq-default vterm-shell "/usr/local/bin/fish")
  (add-to-list 'vterm-tramp-shells '("sshx" "/bin/sh"))
  (add-to-list 'vterm-tramp-shells '("ssh" "/bin/sh")))

;; Proced config
;; source: https://www.rahuljuliato.com/posts/proced-macos
(use-package proced
  :commands proced
  :custom
  (proced-enable-color-flag t)
  (proced-tree-flag t)
  (proced-auto-update-flag 'visible)
  (proced-auto-update-interval 1)
  (proced-descend t)
  (proced-format 'medium)
  (proced-filter 'user)
  :config
  (when (eq system-type 'darwin)
    (defvar emacs-solo--proced-ps-cache (make-hash-table))
    (defvar emacs-solo--proced-ps-timer nil)

    (defun emacs-solo--proced-ps-do-refresh ()
      (make-process
       :name "proced-ps-refresh"
       :buffer (generate-new-buffer " *proced-ps-temp*")
       :command '("env" "LC_ALL=C" "ps" "-axo"
		  "pid=,%cpu=,%mem=")
       :noquery t
       :sentinel
       (lambda (proc _event)
	 (when (eq (process-status proc) 'exit)
	   (let ((new-cache (make-hash-table)))
	     (with-current-buffer (process-buffer proc)
	       (goto-char (point-min))
	       (while (not (eobp))
		 (when (looking-at
			(rx (* blank)
			    (group (+ digit))
			    (+ blank)
			    (group (+ (any digit ?.)))
			    (+ blank)
			    (group (+ (any digit ?.)))))
		   (puthash
		    (string-to-number (match-string 1))
		    (cons (string-to-number
			   (match-string 2))
			  (string-to-number
			   (match-string 3)))
		    new-cache))
		 (forward-line 1)))
	     (kill-buffer (process-buffer proc))
	     (setq emacs-solo--proced-ps-cache new-cache))))))

    (defun emacs-solo--proced-pcpu (pid)
      (car (gethash pid emacs-solo--proced-ps-cache)))

    (defun emacs-solo--proced-pmem (pid)
      (cdr (gethash pid emacs-solo--proced-ps-cache)))

    (add-hook 'proced-mode-hook
	      (lambda ()
		(unless (file-remote-p default-directory)
		  (setq emacs-solo--proced-ps-timer
			(run-with-timer 0 2
					#'emacs-solo--proced-ps-do-refresh)))))

    (add-hook 'kill-buffer-hook
	      (lambda ()
		(when (and (derived-mode-p 'proced-mode)
			   (timerp emacs-solo--proced-ps-timer))
		  (cancel-timer emacs-solo--proced-ps-timer)
		  (setq emacs-solo--proced-ps-timer nil))))

    (setq proced-custom-attributes
	  (list
	   (lambda (attrs)
	     (unless (file-remote-p default-directory)
	       (when-let*
		   ((pid (cdr (assq 'pid attrs)))
		    (v (emacs-solo--proced-pcpu pid)))
		 (cons 'pcpu v))))
	   (lambda (attrs)
	     (unless (file-remote-p default-directory)
	       (when-let*
		   ((pid (cdr (assq 'pid attrs)))
		    (v (emacs-solo--proced-pmem pid)))
		 (cons 'pmem v))))))))

(use-package! detached
  :if (string-equal system-type "darwin")
  :init
  (detached-init)
  :bind (;; Replace `async-shell-command' with `detached-shell-command'
         ([remap async-shell-command] . detached-shell-command)
         ;; Replace `compile' with `detached-compile'
         ([remap compile] . detached-compile)
         ([remap recompile] . detached-compile-recompile)
         ;; Replace built in completion of sessions with `consult'
         ([remap detached-open-session] . detached-consult-session))
  :custom ((detached-show-output-on-attach t)
           (detached-terminal-data-command system-type))
  :config
  (setq detached-shell-program "/usr/local/bin/zsh")
  (set-popup-rule! "^\\*detached-" :size 0.5)
  (set-popup-rule! "^\\*Detached" :size 0.3))

(use-package! gptel
  :defer t
  :if (string-equal system-type "darwin")
  :config
  (setq gptel-track-media 't)
  (setq gptel-default-mode 'org-mode)
  ;; Load personal gptel configuration:
  (let ((file-path (expand-file-name "priv/gptel-key.el" doom-user-dir)))
    (when (file-exists-p file-path)
      (load file-path))))

(use-package! gptel-agent
  :after gptel
  :config
  (gptel-agent-update))

(use-package! dwim-shell-command
  :defer 5
  :config
  ;; from: https://taonaw.com/2026/06/03/correcting-photo-orientation-for-orgmode.html
  (defun other/dwim-image-auto-orient ()
    "Auto-orient images based on EXIF data using mogrify."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Auto-orient images"
     "mogrify -auto-orient '<<f>>'"
     :utils "mogrify"
     :silent-success t))

  (defun dwim-shell-commands-convert-to-mkv ()
    "Convert to mkv"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to mkv"
     ;; "ffmpeg -fflags +genpts -i input.avi -c:v copy -c:a copy output.mkv"
     "ffmpeg -i '<<f>>' -fflags +genpts -c:v copy -c:a copy '<<fne>>'.mp4" 
     :utils "ffmpeg")))

(defun +other/file-notify-rm-all-watches ()
  "Remove all existing file notification watches from Emacs. \
   It is usefull when Emacs is slowing down due to large number of open files by Tramp"
  ;; Code from: https://www.blogbyben.com/2022/05/gotcha-emacs-on-mac-os-too-many-files.html
  (interactive)
  (maphash
   (lambda (key _value)
     (file-notify-rm-watch key))
   file-notify-descriptors))

(use-package! agent-shell
  :defer t
  ;; :ensure-system-package
  ;; ((claude . "brew install claude-code")
  ;;  (claude-agent-acp . "npm install -g @agentclientprotocol/claude-agent-acp"))
  :config
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  )

(use-package! agent-shell-macext
  :after agent-shell
  :hook (agent-shell-mode . agent-shell-macext-setup)
  :custom
  (agent-shell-macext-file-copy-policy 'auto)    ; auto, always-copy, always-original
  (agent-shell-macext-notifications t)           ; enable native notifications
  (agent-shell-macext-notify-current-buffer nil)) ; nil = suppress when shell/viewport is current and Emacs is focused

(use-package! agent-shell-org-transcript
  :after agent-shell
  :config
  (setq agent-shell-org-transcript-directory
        (concat org-roam-directory "/agents")))
