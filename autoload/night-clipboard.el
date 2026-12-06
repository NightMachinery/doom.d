;;; ~/doom.d/night-clipboard.el -*- lexical-binding: t; -*-
;;;
(require 'clipetty)
(require 'subr-x) ; For string-empty-p, string-prefix-p
(load (expand-file-name "night-mobile-clipboard.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; (global-clipetty-mode 1)
(comment
 ;;[[id:19422cda-0bda-412f-96b4-5026f5563955][spudlyo/clipetty: Manipulate the system (clip)board with (e)macs from a (tty)]]
 (defun night/osc52-paste ()
   (clipetty--emit
    (concat clipetty--osc-start "?" clipetty--osc-end))))
;;;
(defvar night/last-yank-pwd nil)
(defvar night/last-yank-filename nil)
(defvar night/last-yank-ext nil)

(defvar night/lang-ext-mapping
  '(("emacs-lisp"    . "el")
    ("python"        . "py")
    ("jupyter-python" . "py")
    ("julia"         . "jl")
    ("jupyter-julia" . "jl")
    ("r"             . "r")
    ("jupyter-r"     . "r")
    ("shell"         . "sh")
    ("bash"          . "sh")
    ("javascript"    . "js")
    ("jupyter-javascript" . "js")
    ("ruby"          . "rb")
    ("jupyter-ruby"  . "rb")
    ;; Add more mappings as needed
    ))

(defun night/h-yank-save (&rest args)
  (setq night/last-yank-pwd default-directory)
  (setq night/last-yank-filename (buffer-file-name))
  (cond
   (night/last-yank-filename
    (setq night/last-yank-ext
          (file-name-extension night/last-yank-filename))
    ;; If the last extension is "org", try to find the language of the current babel block
    (when (and (string= night/last-yank-ext "org")
               (derived-mode-p 'org-mode))
      (let* ((info (org-babel-get-src-block-info t))
             (lang (car info)))
        (when lang
          (let ((lang-name (night/symbol-name lang)))
            (setq night/last-yank-ext
                  (or (cdr (assoc lang-name night/lang-ext-mapping))
                      lang-name)))))))
   (t
    ;; @hack
    (setq night/last-yank-ext "py"))))

(advice-add #'kill-new :after #'night/h-yank-save)
;;;
(defvar night/advice-kill-new-unescape-org-enabled-p 'smart
  "Control whether automatic unescape for org-mode is enabled in advice.

When nil, never unescape copied Org text.
When t, preserve legacy multiline Org unescape behavior.
When `smart', unescape only when trusted copy bounds are wholly
inside a fenced Org block body.  If bounds are unavailable, copy raw.

This variable can be bound dynamically.")
(setq night/advice-kill-new-unescape-org-enabled-p 'smart)

(defvar night/org-copy-smart--bounds nil
  "Trusted bounds for smart Org unescaping during `kill-new' advice.")

(defun night/org-copy-escaped ()
  "Copy the selected region with `night/advice-kill-new-unescape-org-enabled-p' set to nil."
  (interactive)
  (let ((night/advice-kill-new-unescape-org-enabled-p nil))
    (kill-ring-save (region-beginning) (region-end))))

(defconst night/org-copy-smart--fence-re
  "^[ \t]*#\\+\\(begin\\|end\\)\\(?:_\\([[:alnum:]-]+\\)\\|:\\)\\(?:[ \t].*\\)?[ \t]*$"
  "Regexp matching Org BEGIN/END block fence lines.")

(defun night/org-copy-smart--fence-kind ()
  "Return the normalized kind of the current Org block fence match."
  (downcase (match-string-no-properties 1)))

(defun night/org-copy-smart--fence-name ()
  "Return the normalized name of the current Org block fence match."
  (or (match-string-no-properties 2) ":"))

(defun night/org-copy-smart--block-body-bounds-at (pos)
  "Return fenced Org block body bounds around POS, using regex only."
  (save-excursion
    (save-match-data
      (let ((case-fold-search t)
            begin-name body-begin body-end)
        (goto-char pos)
        (beginning-of-line)
        (when (and (re-search-backward night/org-copy-smart--fence-re nil t)
                   (string= (night/org-copy-smart--fence-kind) "begin"))
          (setq begin-name (downcase (night/org-copy-smart--fence-name)))
          (forward-line 1)
          (setq body-begin (point))
          (goto-char pos)
          (end-of-line)
          (when (and (re-search-forward night/org-copy-smart--fence-re nil t)
                     (string= (night/org-copy-smart--fence-kind) "end")
                     (string= begin-name
                              (downcase (night/org-copy-smart--fence-name))))
            (setq body-end (match-beginning 0))))
        (when (and body-begin body-end (<= body-begin body-end))
          (cons body-begin body-end))))))

(defun night/org-copy-smart--inside-block-body-p (beg end)
  "Return non-nil when BEG..END is wholly inside one Org block body."
  (when (and (derived-mode-p 'org-mode) (< beg end))
    (let ((bounds (night/org-copy-smart--block-body-bounds-at beg)))
      (and bounds
           (>= beg (car bounds))
           (<= end (cdr bounds))))))

(defun night/org-copy-smart--unescape-p ()
  "Return non-nil when smart Org unescape should apply."
  (when-let* ((bounds night/org-copy-smart--bounds)
              (beg (car bounds))
              (end (cdr bounds)))
    (night/org-copy-smart--inside-block-body-p beg end)))

(defun night/org-copy-smart--around-copy-with-bounds (orig-fn beg end &rest args)
  "Capture trusted BEG..END bounds for smart Org unescape."
  (let ((night/org-copy-smart--bounds (cons beg end)))
    (apply orig-fn beg end args)))

(advice-remove 'kill-ring-save #'night/org-copy-smart--around-kill-ring-save)
(advice-add 'kill-ring-save :around #'night/org-copy-smart--around-copy-with-bounds)
(advice-add 'copy-region-as-kill :around #'night/org-copy-smart--around-copy-with-bounds)
(advice-add 'evil-yank :around #'night/org-copy-smart--around-copy-with-bounds)

(defun night/org-copy-smart (beg end)
  "Copy region, unescaping Org block-body text only when appropriate.

When BEG..END is wholly inside an Org block body, copy
`org-unescape-code-in-string' of the selected text.  Otherwise copy
the region exactly as it appears in the buffer."
  (interactive "r")
  (let ((night/advice-kill-new-unescape-org-enabled-p 'smart)
        (night/org-copy-smart--bounds (cons beg end)))
    (kill-ring-save beg end)
    (setq deactivate-mark t)))

(defun night/org-paste-raw ()
  "Paste with `night/advice-kill-new-unescape-org-enabled-p' set to nil. This function shouldn't be needed, as its behavior should be the default."
  (interactive)
  (let ((night/advice-kill-new-unescape-org-enabled-p nil))
    (night/insert-for-yank
     (current-kill 0))))

(defun night/org-kill-escaped ()
  "Kill the selected region with `night/advice-kill-new-unescape-org-enabled-p' set to nil."
  (interactive)
  (let ((night/advice-kill-new-unescape-org-enabled-p nil))
    (kill-region (region-beginning) (region-end))))

(defcustom night/clipboard-remote-port nil
  "TCP port on 127.0.0.1 for the old remote-clipboard route, or nil.

Mirrors `copy_port' in pbcopy-remote (~/scripts, clipboard/remote.zsh):
when this, or failing it the environment variable copy_port, is set,
kills go to that port; otherwise they go only to the forwarded unix
socket (see `night/clipboard-remote-socket').  There is no automatic TCP
fallback: once no ssh session forwards the port, any local user could
listen there and collect every kill."
  :type '(choice (const :tag "Unix socket only" nil) integer string)
  :group 'night)

(defvar night/h-clipboard-remote-warned nil
  "Non-nil once the missing-socket message has been shown.
Reset when a socket is found again, so each lapse is reported once rather
than on every kill.")

(defun night/clipboard-remote-socket ()
  "Return the clipboard socket an ssh RemoteForward provides, or nil.
${NIGHT_SOCKETS_DIR:-~/.local/state}/clipboard/remote.sock, as
`h-clipboard-remote-socket' in ~/scripts computes it."
  (let* ((dir (or (night/getenv-nonempty "NIGHT_SOCKETS_DIR")
                  (expand-file-name "~/.local/state")))
         (sock (expand-file-name "clipboard/remote.sock" dir))
         (attrs (file-attributes sock)))
    (and attrs
         (string-prefix-p "s" (file-attribute-modes attrs))
         sock)))

(defun night/clipboard-send-remote (text)
  "Send TEXT to the clipboard of the machine we came from over ssh.
The same route as pbcopy-remote: the forwarded unix socket, or TCP only
when `night/clipboard-remote-port' (or copy_port) says so.  With
neither, do nothing and say so once."
  (let* ((port (or night/clipboard-remote-port
                   (night/getenv-nonempty "copy_port")))
         (sock (and (not port) (night/clipboard-remote-socket)))
         (address (cond
                   (port (format "TCP:127.0.0.1:%s" port))
                   (sock (concat "UNIX-CONNECT:" sock)))))
    (cond
     (address
      (setq night/h-clipboard-remote-warned nil)
      (night/call-process-async
       :command (list "socat" "-" address)
       :callback (lambda (_stdout _exitcode _stderr))
       :stdin-text text))
     ((not night/h-clipboard-remote-warned)
      (setq night/h-clipboard-remote-warned t)
      (message "Remote clipboard: no forwarded remote.sock; not sending kills (set `night/clipboard-remote-port' for the TCP route)")))))

(defun night/h-kill-skip-whitespace (orig-fn string &rest args)
  "an advice around `kill-new' to skip whitespace-only kills. @warn This can break some assumptions."
  (cond
   (night/h-mobile-clipboard-import-p
    ;; A native `current-kill' import must remain verbatim and must not be
    ;; reflected back to the same remote clipboard.
    (let ((interprogram-cut-function nil)
          (kill-transform-function nil))
      (apply orig-fn string args)))
   (t
  (let* (
         (string-raw (substring-no-properties string))
         (string
          (progn
            (cond
             ((and
               (equalp major-mode 'org-mode))
              (night/erase-ansi string))
             (t string))))
         (string
          (progn
            (cond
             ((and
               (eq night/advice-kill-new-unescape-org-enabled-p t)
               (equalp major-mode 'org-mode)
               (> (length (split-string string-raw "\n" nil)) 1))
              (org-unescape-code-in-string string))
             ((and
               (eq night/advice-kill-new-unescape-org-enabled-p 'smart)
               (equalp major-mode 'org-mode)
               (night/org-copy-smart--unescape-p))
              (org-unescape-code-in-string string))
             (t string))))
         (skip-p
          (not (string-match-p "[^][ *-+_(){}\t\n\r]" ;; @note double backslashes are not needed or accepted here.
                               string-raw))
          ;; (or (equalp string-raw "")
          ;;     (string-match-p "^\\(\s\\|\n\\)+$" string-raw) ;; '^', '$' are treated per line, so this won't work
          ;;     )
          ))
    ;; (message "skip-p: %s, isSpace: %s, string-raw: %s, string-cat: %s" skip-p (zb isSpace (i string-raw)) string-raw (z reval-withstdin (i string-raw) cat -vte))
    (cond
     ((or
       ;; t ;; disable this modification entirely
       (not skip-p))
      (progn
        (let ((interprogram-cut-function
               (cond ((night/mobile-clipboard-frame-p)
                      #'night/mobile-clipboard-cut)
                     (t interprogram-cut-function))))
          (apply orig-fn string args))
        (when (and (night/ssh-p) (not (night/mobile-clipboard-frame-p)))
          ;; could have used [help:interprogram-cut-function]
          (night/clipboard-send-remote string-raw))))
     (t
      ;; (message "skipped whitespace kill: %s" string-raw)
      (message "skipped whitespace kill")
      ;; This message allows us to be sure that we have been deleting whitespace lines and not hidden (folded) text.

      ;; imitating the return value of `kill-new'
      0))))))
(advice-add 'kill-new :around #'night/h-kill-skip-whitespace)
;; @seeAlso [help:filter-buffer-substring]
;;;
(defun night/h-current-kill (orig-fun &rest args)
  (let* ((night/advice-kill-new-unescape-org-enabled-p nil)
         ;; We need to disable this advice to get the raw value from the clipboard.
         (result (apply orig-fun args)))
    (if (and (stringp result))
        (cond
         ((and
           nil
           ;; @disabled This introduced too many edge cases, unlike its copying counterpart in `kill-new'.
           (equalp major-mode 'org-mode)
           (string-match-p "\n" result))
          (org-escape-code-in-string result))
         (t result))
      result)))
(advice-add 'current-kill :around #'night/h-current-kill)

(comment
 (defun night/org-paste-escaped ()
   (interactive)
   (night/insert-for-yank
    (org-escape-code-in-string (current-kill 0)))))

(cl-defun night/org-paste-escaped (&key (smart nil))
  "Paste text from kill ring, escaping Org syntax characters.

With optional argument :SMART (default nil):
If :SMART is nil (default) or the point is at the beginning of
the line, escape the entire string normally using
`org-escape-code-in-string`.

If :SMART is t and the point is *not* at the beginning of the line,
try to avoid escaping characters that only have special meaning
at the start of an Org line (like '-', '+', '*', '#+'). This is
achieved by temporarily prepending a dummy character ('A') before
escaping and removing it afterwards. 'A' is assumed not to be
escaped itself by `org-escape-code-in-string`.

Interactively, call with a prefix argument (e.g., `C-u M-x ...`)
to enable smart mode (:SMART t). Otherwise, smart mode is disabled."
  ;; Interactive specification: :smart is nil by default (no prefix arg),
  ;; :smart is t if called with a prefix arg (current-prefix-arg is non-nil).
  (interactive (list :smart (not (null current-prefix-arg))))
  (let ((verbosity-level 0)
        (text (current-kill 0)))
    (cond
     ((string-empty-p text)
      (message "Kill ring is empty."))
     (t
      (let ((escaped-text
             (cond
              ;; Not smart mode, or at BOL: escape normally
              ((or (not smart) (bolp))
               (when (> verbosity-level 0)
                 (message "Pasting with standard escape (smart=%s, bolp=%s)." smart (bolp)))
               (org-escape-code-in-string text))
              ;; Smart mode and not at BOL: use dummy char trick
              (t
               (when (> verbosity-level 0) (message "Pasting mid-line with smart escape."))
               (let* ((dummy "A") ; Assumed not to escape itself
                      (text-with-dummy (concat dummy text))
                      (escaped-with-dummy (org-escape-code-in-string text-with-dummy)))
                 (cond
                  ;; Check if the escaped string starts with the dummy char
                  ((string-prefix-p dummy escaped-with-dummy)
                   ;; Remove the dummy prefix
                   (substring escaped-with-dummy (length dummy)))
                  ;; Fallback: Unexpected result
                  (t
                   (when (> verbosity-level 0)
                     (message "Warning: Smart escape prefix removal failed for '%s'. Pasting potentially over-escaped text."
                              escaped-with-dummy))
                   escaped-with-dummy)))))))
        (night/insert-for-yank escaped-text))))))

(defun night/org-paste-escaped-smart ()
  "Paste text from kill ring, using smart Org syntax escaping.
This is a convenience wrapper for `night/org-paste-escaped`
called with :SMART t. See that function's documentation for details
on the smart escaping behavior."
  (interactive)
  (night/org-paste-escaped :smart t))

(defun night/h-md-code-fence (text)
  "Return TEXT wrapped in a Markdown fenced code block.

TEXT's trailing whitespace is dropped, so the closing fence always
starts a line of its own; without that, a clipboard not ending in a
newline left the last content line and the fence jammed together.  The
fence itself is grown past the longest backtick run inside TEXT, as
Markdown requires, so that fenced content pastes intact."
  (let* ((text (replace-regexp-in-string "[ \t\n\r]+\\\'" "" text))
         (longest-run
          (let ((longest 0)
                (start 0))
            (while (string-match "`+" text start)
              (setq longest (max longest (- (match-end 0) (match-beginning 0)))
                    start (match-end 0)))
            longest))
         (fence (make-string (max 3 (1+ longest-run)) ?`)))
    (concat fence "\n" text "\n" fence "\n")))

(defun night/org-paste-escaped-in-md-code-block ()
  "Paste the clipboard as a Markdown fenced code block.

In an Org buffer the text is comma-escaped first, so a line starting with
`*' or `#+' is not parsed as a heading or a keyword; anywhere else it
goes in byte for byte, since a comma there would corrupt it.

A fence has to start its own line, so one is opened when point is
mid-line.  @seeAlso the Hammerspoon `pasteBlockified', on hyper+`,',
which does the same for other apps."
  (interactive)
  (let ((text (current-kill 0)))
    (cond
     ((string-empty-p text)
      (message "Kill ring is empty."))
     (t
      (night/insert-for-yank
       (concat
        (cond
         ((bolp) "")
         (t "\n"))
        (night/h-md-code-fence
         (cond
          ((derived-mode-p 'org-mode)
           (org-escape-code-in-string text))
          (t text)))))))))
;;;
(defun ns-yank-image-at-point-as-image ()
  "Yank the image at point to the X11 clipboard as image/png."
  ;; @seeAlso [agfi:pbcopy-img]
  ;;;
  (interactive)
  (let ((image (get-text-property (point) 'display)))
    (if (eq (car image) 'image)
        (let ((data (plist-get (cdr image) ':data))
              (file (plist-get (cdr image) ':file)))
          (cond (data
                 (with-temp-buffer
                   (insert data)
                   (call-shell-region
                    (point-min) (point-max)
                    "impbcopy")))
                ;; impbcopy: http://www.alecjacobson.com/weblog/?p=3816
                ;; Linux x11: https://emacs.stackexchange.com/questions/41016/how-can-i-yank-images-from-emacs?noredirect=1#comment64407_41016
                (file
                 (if (file-exists-p file)
                     (start-process
                      "_" nil "impbcopy"  (file-truename file))))
                (t
                 (message "The image seems to be malformed."))))
      (message "Point is not at an image."))))


;;;
(defun night/org-insert-and-fix-levels (text &optional level)
  "@seeAlso [agfi:org-header-indent-to-current], [help:org-yank-adjusted-subtrees], [help:org-paste-subtree]"
  (let*
      ((level
        (or level
            (org-current-level) 0)))
    (night/insert-for-yank
     (cond
      ((night/brish-p)
       (z reval-withstdin
          (identity text)
          h-org-insert-and-fix-levels (identity level)
          ;; perl -lpe (concat "s/^(?=\\*)/" (s-repeat level "*") "/g")
          ))
      (t text
         ;; @gracefulFallback
         )))))

(defun night/pbpaste ()
  "Return the latest clipboard text.

Locally clear `osx-clipboard-last-selected-text' so
`osx-clipboard-paste-function' does not suppress the current macOS clipboard as
already seen."
  (let ((osx-clipboard-last-selected-text nil))
    (current-kill 0)))

(defun night/pbcopy (&optional text)
  (interactive)
  (if text
      (kill-new text)
    (call-interactively #'evil-yank)))

(defun night/pbcopy-org2html ()
  (interactive)
  (night/pbcopy)
  (z reval-paste pbcopy-org2html))

(defun night/org-paste-yank ()
  (interactive)
  (night/org-insert-and-fix-levels
   (night/pbpaste)))

(defun night/paste-yank-html (&optional arg)
  (interactive "P")

  (night/org-insert-and-fix-levels
   (cond
    (arg
     (z eval "pbpaste-html-urlfinal | html2org"))
    (t
     (z html2org)))))

(defun night/html2md ()
  (interactive)
  (night/insert-for-yank
   (z html2md-v2)))

(defun night/insert-for-yank (text)
  (interactive)
  (night/evil-region-delete-on-visual-paste)
  (insert-for-yank text))

(defun night/insert-for-yank-and-save (text)
  (save-excursion
    (night/insert-for-yank text))
  (recenter 0)
  (save-buffer))
;;;
(after! (org evil-org) (map!
                        :map evil-org-mode-map
                        :nv "P" #'night/paste-yank-html
                        :nv "p" #'night/org-paste-yank))

(map! :leader
      "," nil)

(night/set-leader-keys ", ," #'night/org-paste-escaped)
(night/set-leader-keys ", <" #'night/org-paste-escaped-in-md-code-block)
(night/set-leader-keys ", h" #'night/paste-yank-html)
(night/set-leader-keys ", n" #'night/pns)
(night/set-leader-keys ", M" #'night/html2md)
(night/set-leader-keys ", m" #'night/paste-md2org)
(night/set-leader-keys ", o" #'night/paste-org2md)
(night/set-leader-keys ", p" #'night/paste-py-escape-triple-quotes)
(night/set-leader-keys ", c" #'night/p-titlecase)
;; (night/set-leader-keys ", s" #'night/sentence-case)
(night/set-leader-keys ", s" #'night/smart-text-paste)
(night/set-leader-keys ", ;" #'night/strip-prefixed-colons)
(night/set-leader-keys ", 3" #'night/strip-prefixed-hash-comment)
(night/set-leader-keys ", i" #'ns-yank-image-at-point-as-image)
(night/set-leader-keys "f Y" #'night/pbadd-current)
;;;
(defun night/pbadd-current ()
  (interactive)
  (z pbadd (buffer-file-name)))
;;;
(defun night/region-copy ()
  "Copy the currently selected region."
  (interactive)
  (if (use-region-p)
      (let ((text (buffer-substring-no-properties (region-beginning) (region-end))))
        (kill-ring-save (region-beginning) (region-end))
        text)
    (progn
      (message "No region selected")
      nil)))
;;;
(defvar night/h-interprogram-paste-from-file-last nil
  "The last string provided by `night/interprogram-paste-from-file'.")

(defun night/interprogram-paste-from-file ()
  "Reads the ~/.remote_clipboard file and returns its contents if it is different from the last paste."
  (when (file-exists-p "~/.remote_clipboard")
    (with-temp-buffer
      (insert-file-contents "~/.remote_clipboard")
      (let ((current-clip (buffer-string)))
        (unless (string= current-clip night/h-interprogram-paste-from-file-last)
          (setq night/h-interprogram-paste-from-file-last current-clip)
          ;; The return value of the setq form is the value of the last VAL.
          )))))

(when (night/ssh-p)
  (setq interprogram-paste-function 'night/interprogram-paste-from-file))
;;;
