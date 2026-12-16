;;; -*- lexical-binding: t; -*-

;; (add-to-list 'auto-mode-alist '("\\.\\(zip\\)\\'" . archive-mode))
;;;
(defvar night/marker-audio "emacs-audio-file-playing")

(defun night/marker-audio-kill ()
  "Stop the audio file being played in the zsh session(s) marked with night/marker-audio.

Use this to stop the audio files being played by org-mode links."
  (interactive)
  (night/brishz "reval-true" "kill-marker" night/marker-audio))
;;;
(after! (ivy counsel)
  (setq counsel-find-file-speedup-remote nil))

(declare-function night/org-link-zopen-follow "night-org-links-open" (path arg))

(defun night/h-zopen-pdf (file &rest _args)
  "Open an existing local PDF before Emacs reads it into a buffer.
Keep programmatic visits (including Org's explicit in-Emacs override)
intact.  File pickers and Dired call `find-file' noninteractively."
  (when (and (string-suffix-p ".pdf" file t)
             (or (called-interactively-p 'any)
                 (memq this-command
                       '(dired-find-file dired-find-file-other-window
                         dired-mouse-find-file counsel-find-file
                         counsel-projectile-find-file +ivy/projectile-find-file
                         projectile-find-file))))
    (let ((path (expand-file-name file)))
      (when (and (not (file-remote-p path))
                 (file-regular-p path)
                 (file-readable-p path))
        (night/org-link-zopen-follow path nil)
        t))))

(dolist (command '(find-file find-file-other-window find-file-other-frame find-file-other-tab))
  (advice-add command :before-until #'night/h-zopen-pdf))

(add-hook 'find-file-hook #'night/file-extension-actions)
(add-hook 'window-configuration-change-hook #'night/file-extension-actions2)
;; @upstreamBug https://emacs.stackexchange.com/questions/14567/find-file-hook-but-only-if-file-is-selected

  (defun night/org-execute-startup-block ()
    "Prepend '#+NAME: startup' to a source block, and add the appriopriate ntag to the file, and that block will run automagically when the file is opened."
    (interactive)
    (let
        ((startup-block "startup"))
      (when (member startup-block (org-babel-src-block-names))
        (save-excursion (org-babel-goto-named-src-block startup-block)
                        (org-babel-execute-src-block)))))

(defvar-local night/file-extension-actions2--done nil
  "Whether `night/file-extension-actions2' has already fired for this buffer.

It runs from `window-configuration-change-hook', so without this a media
buffer that outlived its kill would replay itself on every window change.")

(defun night/file-extension-actions2 ()
  ;; Error-guarded like [agfi:night/file-extension-actions]: this runs from
  ;; `window-configuration-change-hook', where a signal would take the rest of
  ;; the hook down with it.
  (with-demoted-errors "night/file-extension-actions2: %S"
      (when (and buffer-file-name
                 (not night/file-extension-actions2--done))
        (let*
            ((bfn buffer-file-name)
             (ext (or (ignore-errors (file-name-extension bfn)) "")))
          ;; (message "file opened: %s" bfn)
          (cond
           ((and
             (member-ignore-case ext '("png" "apng" "jpg" "jpeg" "gif")))
            (setq night/file-extension-actions2--done t)
            ;; (night/yank-buffer-filename)
            (z pbadd (buffer-file-name))
            (when (not window-system)
              ;; `kill-current-buffer' is an interactive command, and Doom
              ;; advises it :before-until with
              ;; `doom--switch-to-fallback-buffer-maybe-a', which returns
              ;; non-nil without killing anything when the buffer is on show
              ;; in some other window. Programmatic code wants plain
              ;; `kill-buffer'.
              (kill-buffer (current-buffer))
              (message "buf: %s, cmd: %s" bfn this-command)
              (night/brishz "kitty-launch-icat" bfn)
            ;; @bug this can leave the original buffer somewhat impaired, e.g., colored parens are lost in elisp mode; no idea why ...
              )
            )
           ((and
             (member-ignore-case ext '("m3u" "mp3" "ogg" "m4a" "flac" "wav" "mp4" "avi" "mkv" "flv" "wma" "aac")))
            ;; Set before the kill, so a buffer that survives it still cannot
            ;; come back round and play again.
            (setq night/file-extension-actions2--done t)
            ;; (night/yank-buffer-filename)
            (kill-buffer (current-buffer))
            (night/hear bfn)
;;;;
            ))))))

(defun night/file-extension-actions ()
  ;; Error-guarded like [agfi:night/file-extension-actions2]: this runs
  ;; from `find-file-hook', where a signal aborts the remaining hooks —
  ;; so one failing branch here would silently take down org startup
  ;; (fragtog, previews, highlighting) for every file opened afterwards.
  (with-demoted-errors "night/file-extension-actions: %S"
  (let*
      ((bfn (or buffer-file-name ""))
       (ext (or (file-name-extension bfn) ""))
       (remote (s-contains? "/scp:" bfn)))
    ;; (message "file opened: %s" bfn)
    (when remote
      ;; (z bell-sc2-become-primal)
      ;; (z tts-glados1-cached "tramp, ready")
      (z bell-sonic-fx-ready)           ;; Remote SSH Load Bell
      )

    (cond
     ((member-ignore-case ext '("ol"))
      ;; Following a link runs whatever it names, so only files we wrote
      ;; may do it unasked.  See `night/trusted-file-p'.
      (cond
       ((night/trusted-file-p bfn) (night/ol-follow))
       (t (message "Not auto-following %s: outside `night/trusted-roots'"
                   (abbreviate-file-name bfn)))))

     ((member-ignore-case ext '("org"))
      (kill-local-variable 'org-link-descriptive)
      ;; [[file:~/.emacs.d.doom/.local/straight/repos/org/lisp/org.el::make-local-variable 'org-link-descriptive][newer org versions have make it a local var on all buffers, which we have undone here]]

      (when (s-contains? (ntag "inline_links") bfn)
        (make-local-variable 'buffer-invisibility-spec)

        (make-local-variable 'org-link-descriptive)

        (night/org-hide-link-display :default nil))

      (night/org-interactive-startup)

      (when (s-contains? (ntag "startup") bfn)
        ;; Runs code on open, so only under `night/trusted-roots', and never
        ;; over TRAMP.  Anyone can name a file `x..startup..org'.
        (cond
         ((night/trusted-file-p bfn) (night/org-execute-startup-block))
         (t (message "Not running the startup block of %s: outside `night/trusted-roots'"
                     (abbreviate-file-name bfn)))))

      (when (s-contains? (ntag  "org-highlighter") bfn)
        (night/org-link-highlighter-hide)
        ;; (scrollback-mode)
        (night/org-link-highlighter-hotkeys-enable)
        (org-show-all) ;; @userConfig no reason to hide stuff in a search buffer
        (org-sticky-header-mode t)
        (message "org-highlighter activated"))

      (when (night/buffer-playlistp bfn)
        ;; (night/org-playlist-hide)
        (night/org-playlist-hotkeys-enable)
        ;; (org-sticky-header-mode t)
        (message "org-playlist activated")
        )
      )

     ((member-ignore-case ext '(
                                ;; "log"
                                "ansilog"
                                "ansitxt"))
      (scrollback-mode))

     ((member-ignore-case ext '("scrollback"))
      (with-demoted-errors
          (night/so-long-strong)
        ;; (night/so-long)

        (scrollback-mode)

        (goto-char (point-max))
        (require 'hungry-delete)
        (hungry-delete-backward-impl)
        (set-buffer-modified-p nil)))))))

;;;
