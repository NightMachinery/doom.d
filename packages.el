;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here, run 'doom sync' on
;; the command line, then restart Emacs for the changes to take effect.
;; Alternatively, use M-x doom/reload.


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
                                        ;(unpin! pinned-package)
;; ...or multiple packages
                                        ;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
                                        ;(unpin! t)


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
                                        ;(package! some-package)

;; To install a package directly from a particular repo, you'll need to specify
;; a `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; @docs https://github.com/raxod502/straight.el#the-recipe-format
                                        ;(package! another-package
                                        ;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
                                        ;(package! this-package
                                        ;  :recipe (:host github :repo "username/repo"
                                        ;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, for whatever reason,
;; you can do so here with the `:disable' property:
                                        ;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
                                        ;(package! builtin-package :recipe (:nonrecursive t))
                                        ;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
                                        ;(package! builtin-package :recipe (:branch "develop"))

;;;
;; Manually delete the built repo:
;; `trs straight/build-29.0.92/jupyter`
;; Then do `doom-sync` to build the version at =~/.emacs.d/.local/straight/repos/jupyter=.
;;
;; `doom-sync -u` is needed for the unpinnings to take effect

(unpin! hl-todo)

(package! yasnippet
  :recipe (:host github
           :repo "NightMachinery/yasnippet"
           :branch "fix-stale-active-field"))
(unpin! yasnippet)

;;;
;; (package! flycheck
;;     :recipe (:build (:not native-compile compile)))
;;;
;; (unpin! jupyter)
(package! jupyter
  :recipe (:build (:not native-compile compile))
  ;; [[https://github.com/emacs-jupyter/jupyter/issues/297][ZMQ subprocess error · Issue #297 · emacs-jupyter/jupyter]]

  ;; :pin "053a78d"
  :pin "1baabc8"
  ;; :pin "da306a6"
  )

(package! racket-mode :pin "22e319754dcf650e282b3ba33b9d0ee3cda81007")
;; (package! ob-racket
;;   ;; doom uses https://github.com/DEADB17/ob-racket
;;   ;;;
;;   :recipe (:host github :repo "togakangaroo/ob-racket") ;; @bug `Invalid function: (requires (assoc 'requires params))`
;;   )
;;; @themes
(package! solarized-theme)
(package! humanoid-themes)
(package! kaolin-themes)
(package! spacemacs-theme)
(package! apropospriate-theme)
(package! darktooth-theme)
(package! rebecca-theme)
(package! solo-jazz-theme)
(package! github-theme)
(package! night-owl-theme)
(package! colorless-themes)
(package! leuven-theme)
(package! modus-themes)
(package! ef-themes)
(package! material-theme)
(package! tao-theme)
(package! organic-green-theme)
(package! color-theme-sanityinc-tomorrow)

;; (package! chatgpt-shell
;;   :recipe (:host github :repo "xenodium/chatgpt-shell" :branch "main"))
;; (unpin! chatgpt-shell)
(package! chatgpt-shell)
(package! ob-chatgpt-shell)
(package! dall-e-shell)
(package! ob-dall-e-shell)
(package! pcsv)  ;; needed by =chatgpt-shell=
(unpin! chatgpt-shell ob-chatgpt-shell dall-e-shell ob-dall-e-shell)

;; [[id:c0713162-d1bd-46fc-9ef4-f5495d7ff16f][doom/bugs, issues:@upstreamBug hlissner/doom-emacs#5629 {BUG} Some themes fail to build]]
;; (package! soft-stone-theme
;;   :recipe (:build (:not native-compile compile)))
;; (package! jetbrains-darcula-theme)
;; (package! doom-themes
;;   :recipe (:build (:not native-compile compile)))

(package! base16-theme)
(package! anti-zenburn-theme)
(package! moe-theme)                    ;; Optimized for terminal’s 256 color palettes
(package! poet-theme)                   ;; Exclusively aimed at graphical emacs
(package! zaiste-theme
  :recipe (:host github :repo "zaiste/zaiste-emacs-theme"))

(package! tramp-theme)
(package! load-theme-buffer-local :recipe (:build (:not native-compile compile)))      ;; @noNativeComp
;;; @experimental
(package! dired-quick-sort)
;;;
(package! magit-section) ;; needed by doom
;;;
(package! prism
  :recipe (:host github :repo "alphapapa/prism.el"))

(package! orgmdb
  :recipe (:host github :repo "isamert/orgmdb.el"))
(package! ox-ipynb
  :recipe (:host github :repo "jkitchin/ox-ipynb"))

(package! explain-pause-mode
  :recipe (:host github :repo "lastquestion/explain-pause-mode"))

(package! teco-screenshot
  ;; [[https://github.com/tecosaur/screenshot/issues/12][tecosaur/screenshot#12 `(require 'posframe)` makes the package unusable on the TUI]]
  :recipe (:host github :repo "tecosaur/screenshot"))
;;;
(package! plz
  :recipe (:host github :repo "alphapapa/plz.el"))
(package! ement
  :recipe (:host github :repo "alphapapa/ement.el"))
;;;
(package! gnus)
;;;
;; Mail: see docs/email.md. notmuch.el must match the notmuch CLI, so it is
;; pinned to the tag of the version Homebrew installed. After `brew upgrade
;; notmuch', re-pin to the new tag's commit and bump
;; `night/notmuch-pinned-version' in autoload/night-email.el:
;;   git ls-remote https://git.notmuchmail.org/git/notmuch 'refs/tags/0.40^{}'
;; brew's own copy is not used because its .elc files are built by brew's
;; newer Emacs.
(package! notmuch :pin "cee41bccc054617b0cffe12759b209ff66066563") ; 0.40
(package! ol-notmuch)
(package! consult-notmuch)
(package! org-mime)
;;;
(package! org-transclusion)
;;;
(package! ediprolog)
;;;
(package! htmlize)
;;;
(unpin! company-mode)
(package! helm-company)
(unpin! helm-company)
;;;
;; (package! fuz
;;   :recipe (:host github :repo "rustify-emacs/fuz.el"))

;; (package! snails
;;   :recipe (:build (:not compile) :host github :repo "manateelazycat/snails"))
;;;
(package! vundo ;; needs at least emacs@28
  :recipe (:host github :repo "casouri/vundo"))
(unpin! vundo)
;;;
;; this git repo was outdated, I am installing directly from emacswiki
;; (package! highlight
;;   ;; @example
;;   :recipe (:host nil :repo "https://framagit.org/steckerhalter/highlight.el" :branch "master"))
;;;
(package! ov
  :recipe (:host github :repo "emacsorphanage/ov")) ;; needed by our rainbow-mode
(unpin! rainbow-mode)
(package! rainbow-mode
  ;; my fork uses overlays instead of text properties so that it is not erased by hl-line
  :recipe (:host github :repo "NightMachinery/rainbow-mode"))
;; (package! rainbow-mode :recipe (:local-repo "path/to/repo"))
;;;
(package! org-super-links
  :recipe (:repo "toshism/org-super-links" :type git :host github :branch "develop"))

(package! targets
  :recipe (:repo "noctuid/targets.el" :type git :host github))
(package! exato)

;; (package! term-cursor
;;   :recipe (:repo "h0d/term-cursor.el" :type git :host github))
(package! evil-terminal-cursor-changer)

(package! mips-mode)

(package! async-await)

(package! org-sticky-header)

(package! applescript-mode)
;; (package! magit-vcsh)
(package! smeargle)                     ;; Highlighting Regions by Last Updated Time
(package! org-web-tools)
(package! helm-org-rifle)
(package! zoom)
(package! embark)
(package! sudoku)
(package! blacken)
(package! elpy)
(package! pyvenv)
(package! lispyville)
;; (package! dimmer)
(package! google-translate)
(package! move-text)
(package! rg)
(package! deadgrep)
(package! git-link)
(package! neuron-mode)
;;;
;; (package! nov)
;; git host of =nov= is down
;; [jalali:1403/04/12/16:06]
;;;
(package! hungry-delete)
(package! ob-tmux)
(package! iscroll)

(package! evil-tutor)

(package! orderless)
(package! vertico)
(package! consult
  ;; :pin "3755ed7d0f17e69a209705ff76798a96e6531441"
  )
(package! embark-consult)
(package! marginalia)
(package! cape)

(unpin! julia-mode julia-repl eglot-jl)
(package! julia-mode)
(package! julia-repl)
(package! eglot)
(package! eglot-jl)
;; (when (package! eglot)
;;   (package! eglot-jl))

;; (package! fzf)
(package! counsel-fd)

(package! org-drill)
(package! org-ql)

(package! org-ref)

(package! org-vcard)

(package! org-books)
(package! helm-org-ql)
(package! toc-org)
(package! org-fragtog)

(package! nndiscourse)

(package! org-reveal)
(package! org-tree-slide :pin "d6529bc2df727d09014e0e56abf4f15a8e8fc20f")
;; Org's `engraved' source-block backend for LaTeX export (autoload/org/night-latex.el),
;; which replaced minted so exports need no -shell-escape. From GNU ELPA's
;; emacs-straight mirror; 031e18c is its 2024-07-16 "Update engrave-faces".
(package! engrave-faces :pin "031e18c1261165cf462d18da403d67d0fcbf0d89")


(package! company-try-hard)

(package! a)

(package! vlf)
(package! bug-hunter)
(package! telega)
(package! disk-usage)
;; CONSTRAINT (security, not compatibility): dired+ comes from emacsmirror's
;; copy of EmacsWiki, where anyone can edit a page without an account, and it
;; is required at startup (autoload/night-dired.el). So it never floats: move
;; this pin only after reading the diff between the old and new commit.
;; bc49d62 is 2025.08.21, the commit straight-versions.el records.
(package! dired+ :pin "bc49d6283f89b80d32bdb47d52ff6c3302b61564")
(package! poporg)

(package! memoize)

(package! vimrc-mode)

(package! eredis)

(package! evil-mc)

(package! outshine)
(package! navi-mode)

(package! xterm-color)

(package! code-cells)

(package! ob-mermaid)
(package! org-inline-pdf)

;;;
;; * [[https://github.com/dalanicolai/image-roll.el][dalanicolai/image-roll.el: Virtual scroll display engine for Emacs]]
(package! pdf-tools :recipe
  (:host github
   :repo "dalanicolai/pdf-tools"
   :branch "pdf-roll"
   :files ("lisp/*.el"
           "README"
           ("build" "Makefile")
           ("build" "server")
           (:exclude "lisp/tablist.el" "lisp/tablist-filter.el"))))
(package! image-roll :recipe
          (:host github
                 :repo "dalanicolai/image-roll.el"))
;;;
(package! company-quickhelp) ;; uses pos-tip which only works in GUI
(package! company-quickhelp-terminal)

(package! company-box)
(unpin! company-box)

(package! eldoc-box)                    ;; GUI-only: https://github.com/casouri/eldoc-box/issues/35

;; (package! evil-better-visual-line) ; @todo fork this and reverse its behavior? Just disable evil-respect-visual...?

;;;
;; (package! gerbil-mode
;;   :recipe (:host github :repo "vyzo/gerbil"
;;            :files ("etc/gerbil-mode.el")))

;; (package! gambit-mode
;;   :recipe (:host github :repo "gambit/gambit"
;;            :files ("misc/gambit.el")))
;;;
(package! clipetty)
;;;
(package! org-make-toc)
;;;
(package! copilot
  :recipe (:host github :repo "zerolfx/copilot.el" :files ("*.el" "dist")))

(package! gptel)
(package! llm)
(package! ellama)

(package! whisper
  :recipe (:host github :repo "natrys/whisper.el"))

(unpin! gptel llm ellama copilot)
;;;
(package! osx-plist)
;;;
(package! sdcv)
;;;
(package! compat)
(unpin! compat)
;;;
(package! exec-path-from-shell)
;;;
;; (package! pinentry)
;; [[id:009289d7-7de0-4d0b-b43f-b22dfdf0ef1f][gpg: use emacs' minibuffer for passphrase entry (pinentry)]]
;;;
(package! nerd-icons)
;;;
;; Reads PCRE, which `night/pcre-to-regexp' converts for the pattern lists that
;; are meant to be edited by hand, such as `night/llm-path-policy'.
(package! pcre2el)
;;;
(disable-packages!
 anaconda-mode
 ;; smartparens ;; @hang will hang if disabled [jalali:1402/02/24/06:16]
 )
;;;
