;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; (package! vue-mode)
;; (package! pocket-reader)
(package! dired-narrow)
(package! dired-subtree)
(package! dired-filter)
(package! mu4e-alert)
(package! google-translate)
(package! kubernetes)
(package! kubernetes-evil)
(package! openapi-yaml-mode
  :recipe (:host github :repo "magoyette/openapi-yaml-mode"))
(package! evil-owl)
(package! evil-goggles)
(package! ct
  :recipe (:host github :repo "neeasade/ct.el"))
(package! org-roam-ui)
(package! eat
  :recipe (:type git :host codeberg :repo "akib/emacs-eat"
           :files ("*.el" ("term" "term/*.el") "*.texi"
                   "*.ti" ("terminfo/e" "terminfo/e/*")
                   ("terminfo/65" "terminfo/65/*")
                   ("integration" "integration/*")
                   (:exclude ".dir-locals.el" "*-tests.el"))))
(package!  mermaid-mode
  :recipe (:host github :repo "abrochard/mermaid-mode"))
(package!  ob-mermaid
  :recipe (:host github :repo "arnm/ob-mermaid"))
(package!  org-noter
  :recipe (:host github :repo "org-noter/org-noter"))
(package! xr)
(package! gnugo)
(package! autothemer)
(package! spacious-padding)
(package! hcl-mode)
(package! hurl-mode
  :recipe (:host github :repo "jaszhe/hurl-mode" :files ("*.el")))
(package! rainbow-delimiters)
(package! nov
  :recipe (:host github :repo "emacsmirror/nov"))
(package! shrface)
(package! fish-mode)
(package! jinx)

;; For MacOS only:
(when (string-equal system-type "darwin")
  (package! detached)
  (package! elfeed-tube-mpv)
  (package! nov-xwidget
    :recipe (:host github :repo "chenyanming/nov-xwidget"))
  (package! mpv)
  (package! dwim-shell-command
    :recipe (:host github :repo "xenodium/dwim-shell-command"))
  (package!  treesitter-context
    :recipe (:host github :repo "zbelial/treesitter-context.el"))
  (package! pg
    :recipe (:host github :repo "emarsden/pg-el"))
  (package! pgmacs
    :recipe (:host github :repo "emarsden/pgmacs"))
  (package! tramp-rpc
    :recipe (:host github :repo "ArthurHeymans/emacs-tramp-rpc"))
  (package! swagg
    :recipe (:host github :repo "isamert/swagg.el"))
  (package! go-fill-struct
    :recipe (:host github :repo "s-kostyaev/go-fill-struct"))
  (package! go-add-tags
    :recipe (:host github :repo "emacsorphanage/go-add-tags"))
  (package! go-prettify-mode
    :recipe (:host codeberg :repo "snyssfx/go-prettify-mode.el"))
  (package! go-tag)
  (package! go-template-mode)
  (package! emacs-imessage
    :recipe (:host gitlab :repo "aimebertrand/emacs-imessage"))
  (package! gpx)
  (package! osm) ;; NOTE: conflict with global-visual-line-mode
  (package! calibredb
    :recipe (:host github :repo "chenyanming/calibredb.el"))
  (package! msgpack))

;; For testing and checking:
(package! verb)
(package! dslide)
;; (package! ecss
;;   :recipe (:host github :repo "emacs-taf/ecss"))
;; (package! ebox
;;   :recipe (:host github :repo "emacs-taf/ebox"))
;; (package! etaf
;;   :recipe (:host github :repo "emacs-taf/etaf"))

;; (package!
;;   :recipe (:host github :repo ""))

;; ghostel
(package! ghostel-eshell
  :recipe (:host github :repo "dakra/ghostel"
           :files ("lisp/*.el")))
(package! ghostel-compile
  :recipe (:host github :repo "dakra/ghostel"
           :files ("lisp/*.el")))
(package! ghostel-shell-command
  :recipe (:host github :repo "dakra/ghostel"
           :files ("lisp/*.el")))
(package! ghostel-comint
  :recipe (:host github :repo "dakra/ghostel"
           :files ("lisp/*.el")))
(package! ghostel-org
  :recipe (:host github :repo "dakra/ghostel"
           :files ("lisp/*.el")))

;; agent-shell
(package! shell-maker)
(package! acp)
(package! agent-shell)
(package! agent-shell-macext
  :recipe (:host github :repo "cxa/agent-shell-macext"))
(package! agent-shell-org-transcript
  :recipe (:host github :repo "lllShamanlll/agent-shell-org-transcript"))

;; gptel
(package! gptel-agent
  :recipe (:host github :repo "karthink/gptel-agent"))

;; Unpined packages:
(unpin! (:app rss))
(unpin! ghostel)
