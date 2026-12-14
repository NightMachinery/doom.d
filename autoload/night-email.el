;;; autoload/night-email.el -*- lexical-binding: t; -*-
;;; Mail: notmuch reads, msmtp sends, mbsync syncs. See docs/email.md.
;;
;; The account's identity (address, name, host) is private and lives outside
;; this repository. notmuch.el reads the name and addresses from the notmuch
;; config that email/bin/night-mail-render writes, and the account's folder is
;; discovered from the Maildir, so nothing here names the account.
;;;

(defconst night/notmuch-pinned-version "0.40"
  "The notmuch version that packages.el pins notmuch.el to.

notmuch.el must match the notmuch CLI. Keep this equal to the tag of
the pin in packages.el: `night/h-notmuch-version-check' compares it
against the CLI, and email/install-night-mail.zsh reads it from here.")

(defvar night/mail-email-dir (concat (getenv "DOOMDIR") "/email")
  "Directory with the night-mail scripts, templates and notmuch hooks.")

(defvar night/mail-sync-wait 600
  "Seconds `night/mail-sync' waits for a sync already running to finish.")

(defvar night/h-mail-sync-process nil
  "The running `night/mail-sync' process, if any.")

(defcustom night/notmuch-thread-order 'newest-first
  "Message order inside a thread: newest-first or the original reply tree."
  :type '(choice (const newest-first) (const threaded))
  :group 'notmuch)

(defun night/h-notmuch-order-forest (args)
  "Order the message forest in ARGS for display without changing its messages."
  (cond
   ((eq night/notmuch-thread-order 'newest-first)
    (list
     (mapcar
      (lambda (thread)
        (let (messages)
          (cl-labels ((collect (trees)
                        (dolist (tree trees)
                          (when (car tree) (push (car tree) messages))
                          (collect (cadr tree)))))
            (collect thread))
          (mapcar (lambda (message) (list message nil))
                  (cl-stable-sort (nreverse messages) #'>
                                  :key (lambda (message) (or (plist-get message :timestamp) 0))))))
      (car args))))
   (t args)))

(defun night/notmuch-toggle-thread-order ()
  "Toggle newest-first messages and the original reply tree, then refresh."
  (interactive)
  (setq night/notmuch-thread-order
        (cond ((eq night/notmuch-thread-order 'newest-first) 'threaded)
              (t 'newest-first)))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'notmuch-show-mode)
        (notmuch-show-refresh-view t))))
  (message "Mail thread order: %s" night/notmuch-thread-order))

(defun night/mail-account ()
  "Return the mail account's folder under the notmuch mail root, or nil.

An account is a top-level folder holding an INBOX, the same rule that
email/bin/night-mail-lib.bash uses. With several, the first one wins."
  (condition-case err
      (let* ((root (car (process-lines notmuch-command "config" "get" "database.mail_root")))
             (accounts (seq-filter
                        (lambda (dir) (file-directory-p (expand-file-name "INBOX" dir)))
                        (directory-files root t "\\`[^.]"))))
        (and accounts (file-name-nondirectory (car accounts))))
    (error
     (message "night/mail-account: %s" (error-message-string err))
     nil)))

(defun night/h-notmuch-version-check ()
  "Warn if the notmuch CLI is not the version notmuch.el is pinned to."
  (let ((cli (condition-case nil
                 (car (process-lines notmuch-command "--version"))
               (error nil)))
        (want (concat "notmuch " night/notmuch-pinned-version)))
    (cond
     ((equal cli want) t)
     (t
      (display-warning
       'night-email
       (format "the notmuch CLI is %S, but notmuch.el is pinned to %s; re-pin it (see docs/email.md)"
               cli night/notmuch-pinned-version))
      nil))))

(defun night/h-mail-sync-sentinel (proc _event)
  "Report how the `night/mail-sync' process PROC ended, and refresh on success."
  (when (memq (process-status proc) '(exit signal))
    (let ((status (process-exit-status proc)))
      (when (and (memq status '(0 69))
                 (fboundp 'notmuch-refresh-all-buffers))
        (notmuch-refresh-all-buffers))
      (cond
       ((zerop status)
        (message "night/mail-sync: done"))
       ((= status 69)
        (message "night/mail-sync: fetch FAILED; local mail indexed; see the buffer %S"
                 (buffer-name (process-buffer proc))))
       (t
        (message "night/mail-sync: failed with status %s; see the buffer %S"
                 status (buffer-name (process-buffer proc))))))))

(defun night/mail-sync ()
  "Sync mail in the background, then refresh every notmuch buffer.

Runs email/bin/night-mail-sync, which moves files by tag, runs mbsync,
indexes and tags. On macOS, requests a fresh run through the installed
LaunchAgent so Keychain access uses the graphical login session.
Waits up to `night/mail-sync-wait' seconds; the script's log goes to
the buffer \" *night-mail-sync*\". Fetch failure is reported even when
indexing local mail succeeds."
  (interactive)
  (cond
   ((process-live-p night/h-mail-sync-process)
    (message "night/mail-sync: a sync is already running"))
   (t
    (let ((buf (get-buffer-create " *night-mail-sync*")))
      (with-current-buffer buf (erase-buffer))
      (message "night/mail-sync: syncing ...")
      (setq night/h-mail-sync-process
            (make-process
             :name "night-mail-sync"
             :buffer buf
             :command (append
                       (list "/bin/bash"
                             (expand-file-name "bin/night-mail-sync" night/mail-email-dir))
                       (when (eq system-type 'darwin) '("--request"))
                       (list "--wait" (number-to-string night/mail-sync-wait)))
             :connection-type 'pipe
             :noquery t
             :sentinel #'night/h-mail-sync-sentinel))))))

(defun night/h-notmuch-poll-async (&rest _)
  "Run `night/mail-sync' in place of `notmuch-poll'.
`notmuch-poll' blocks Emacs for the whole sync. Advising it covers every
caller, e.g. `gR' and the hello screen's `G'."
  (night/mail-sync))

(defcustom night/mail-dismiss-notifications-on-open t
  "Dismiss Night Mail alerts for expanded messages displayed on screen in notmuch."
  :type 'boolean
  :group 'notmuch)

(defun night/h-mail-dismiss-open-notification (&rest _)
  "Acknowledge the expanded message at point without waiting for macOS."
  (when (and night/mail-dismiss-notifications-on-open
             (eq system-type 'darwin)
             (eq major-mode 'notmuch-show-mode))
    (condition-case nil
        (when (and (notmuch-show-message-visible-p)
                   (not (notmuch-show-get-prop :night-notification-dismissed)))
          (let ((id (notmuch-show-get-message-id t)))
            (when (and (stringp id) (not (string-empty-p id)))
              (make-process
               :name "night-mail-dismiss"
               :buffer nil
               :command (list (or (executable-find "python3") "/usr/bin/python3")
                              (expand-file-name "bin/night-mail-notify" night/mail-email-dir)
                              "--dismiss" (secure-hash 'sha256 (encode-coding-string id 'utf-8)))
               :connection-type 'pipe :noquery t :sentinel #'ignore)
              (notmuch-show-set-prop :night-notification-dismissed t))))
      ;; A desktop service failure must never prevent reading mail.
      (error nil))))

(defun night/h-mail-dismiss-visible-notifications (&rest _)
  "Acknowledge every expanded message displayed in this notmuch window.
Opening a thread can display several messages while point stays on the first.
Collapsed messages and messages outside the window keep their alerts."
  (when (and night/mail-dismiss-notifications-on-open
             (eq system-type 'darwin)
             (eq major-mode 'notmuch-show-mode))
    (condition-case nil
        (let ((window (get-buffer-window (current-buffer) t)))
          (when window
            (let ((end (window-end window t))
                  (more t))
              (save-excursion
                (goto-char (window-start window))
                (notmuch-show-move-to-message-top)
                (while (and more (< (point) end))
                  (night/h-mail-dismiss-open-notification)
                  (setq more (notmuch-show-goto-message-next)))))))
      (error nil))))
;;; HTML mail as Org
;; pandoc converts the HTML, email/html-to-org.lua strips layout tables,
;; images and raw HTML, and the result is fontified as in an Org buffer.

(defvar night/notmuch-html-renderer 'org
  "How notmuch shows a text/html part: `org' (via pandoc) or `shr'.
`night/notmuch-toggle-html-renderer' switches it.")

(defvar night/notmuch-html-org-max-size (* 4 1024 1024)
  "HTML parts larger than this many characters are left to shr.")

(defcustom night/mail-collapse-history t
  "Collapse quoted HTML reply history behind a button in mail views."
  :type 'boolean
  :group 'notmuch)

(defun night/h-mail-toggle-history (button)
  "Show or hide the quoted history immediately following BUTTON."
  (let* ((start (1+ (button-end button)))
         (id (button-get button 'night-mail-history-id))
         (hidden (button-get button 'night-mail-history-open))
         (inhibit-read-only t))
    (when (eq (get-text-property start 'night-mail-history-id) id)
      (let ((end (next-single-property-change start 'night-mail-history-id nil (point-max)))
            (pos start))
        (while (< pos end)
          (let* ((next (next-single-property-change pos 'invisible nil end))
                 (old (get-text-property pos 'invisible))
                 (values (cond ((listp old) (copy-sequence old)) (t (list old)))))
            (setq values (delq 'night-mail-history values))
            (when hidden (push 'night-mail-history values))
            (put-text-property pos next 'invisible values)
            (setq pos next)))
        (button-put button 'night-mail-history-open (not hidden))
        (force-window-update (current-buffer))))))

(defun night/h-mail-collapse-quote-blocks ()
  "Replace Org quote wrappers with portable, initially collapsed text buttons."
  (let ((blocks (org-element-map (org-element-parse-buffer) 'quote-block
                  (lambda (element)
                    (list (org-element-property :begin element)
                          (org-element-property :end element)
                          (org-element-property :contents-begin element)
                          (org-element-property :contents-end element))))))
    (dolist (block (reverse blocks))
      (pcase-let ((`(,start ,end ,content-start ,content-end) block))
        (when (and content-start content-end)
          (let ((history (buffer-substring content-start content-end))
                (lines (count-lines content-start content-end))
                (id (make-symbol "mail-history")))
            (delete-region start end)
            (goto-char start)
            (insert (format "Quoted history · %d lines" lines))
            (let ((button-end (point)))
              (insert "\n" history)
              (unless (bolp) (insert "\n"))
              (put-text-property (1+ button-end) (point) 'night-mail-history-id id)
              (put-text-property (1- (point)) (point) 'rear-nonsticky
                                 '(invisible night-mail-history-id))
              (make-text-button start button-end
                                'action #'night/h-mail-toggle-history 'follow-link t
                                'face 'link 'font-lock-face 'link
                                'help-echo "Show or hide quoted history"
                                'night-mail-history-id id 'night-mail-history-open t)
              (night/h-mail-toggle-history (button-at start)))))))))

(defvar-local night/mail-buffer-p nil
  "Non-nil in a buffer that holds mail outside notmuch's own modes.
The LLM policy refuses such buffers like notmuch's; see
`night/h-llm-mail-read-p'.")
(put 'night/mail-buffer-p 'permanent-local t)

(defun night/h-html-to-org (html)
  "Return HTML converted to Org text by pandoc, or nil if pandoc fails."
  (let ((pandoc (executable-find "pandoc"))
        (filter (expand-file-name "html-to-org.lua" night/mail-email-dir)))
    (when pandoc
      (with-temp-buffer
        (insert html)
        (let* ((coding-system-for-read 'utf-8)
               (coding-system-for-write 'utf-8)
               (status (call-process-region
                        (point-min) (point-max) pandoc t '(t nil) nil
                        "-f" "html" "-t" "org" "--wrap=none"
                        (concat "--lua-filter=" filter))))
          (and (eql status 0) (buffer-string)))))))

(declare-function night/h-llm-mail-read-p "night-llm-context")
(defvar browse-url-secondary-browser-function)

(defun night/h-mail-url-allowed-p (url)
  "Non-nil if URL is a web or mailto link, the only kinds mail may open."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p "\\`\\(https?\\|mailto\\):" url))
       t))

(defun night/h-mail-follow-url (url)
  "Open URL if it is a web or mailto link; show any other kind instead.
Mail is untrusted, so an `elisp:' or `shell:' link must never run."
  (cond
   ((night/h-mail-url-allowed-p url) (browse-url url))
   (t (message "Not following this link: %s" url))))

(defun night/h-mail-browse-url-guard (url &rest _)
  "`:before-while' advice on `browse-url': refuse non-web links in mail.

In a buffer showing mail (see `night/h-llm-mail-read-p'), only http,
https and mailto URLs get through.  This is what covers the shr
fallback, used for HTML over `night/notmuch-html-org-max-size' or when
pandoc fails, whose links otherwise reach `browse-url' with any scheme:
`file:', or `man:', which Emacs 29 hands to a shell.  Everywhere else
it lets every URL through."
  (cond
   ((not (night/h-llm-mail-read-p (current-buffer))) t)
   ((night/h-mail-url-allowed-p url) t)
   (t (message "Not following this link from mail: %s" url)
      nil)))

(defun night/h-mail-shr-browse-url-a (orig &rest args)
  "Around `shr-browse-url': also guard its secondary-browser path in mail.
With a prefix argument, `shr-browse-url' calls
`browse-url-secondary-browser-function' directly, bypassing `browse-url'
and so `night/h-mail-browse-url-guard'."
  (cond
   ((night/h-llm-mail-read-p (current-buffer))
    (let* ((secondary browse-url-secondary-browser-function)
           (browse-url-secondary-browser-function
            (lambda (url &rest rest)
              (when (night/h-mail-browse-url-guard url)
                (apply secondary url rest)))))
      (apply orig args)))
   (t (apply orig args))))

(defun night/h-org-fontify-for-display (org)
  "Return ORG as fontified text with its bracket links turned into buttons.

Links stay literal, `[[url][desc]]'. Each is a button that opens the
target via `night/h-mail-follow-url', and the parts that Org would hide
carry `invisible org-link', which `night/notmuch-toggle-link-display'
hides or shows. Hidden emphasis markers are deleted. Faces are also
copied to `font-lock-face', which survives if font-lock is ever turned
on in the notmuch buffer: font-lock strips `face', as hl-todo once did
there (see `night/hl-todo-exclude-modes')."
  (with-temp-buffer
    (insert org)
    (let ((org-inhibit-startup t))
      (delay-mode-hooks (org-mode)))
    ;; Set after `org-mode', not let-bound around it: it makes
    ;; `org-link-descriptive' buffer-local, which warns under a let.
    (setq-local org-link-descriptive nil
                org-hide-emphasis-markers t)
    (font-lock-ensure)
    (remove-list-of-text-properties
     (point-min) (point-max) '(keymap local-map help-echo mouse-face htmlize-link))
    ;; By regex rather than org's link properties: org leaves some links
    ;; unfontified, e.g. ones whose description spans lines.
    (goto-char (point-min))
    (while (re-search-forward org-link-bracket-re nil t)
      ;; Take everything from the match data first: `org-link-unescape'
      ;; runs `string-match', which overwrites it.
      (let* ((start (match-beginning 0))
             (end (match-end 0))
             (path-start (match-beginning 1))
             (desc-start (match-beginning 2))
             (desc-end (match-end 2))
             (url (org-link-unescape (match-string-no-properties 1))))
        ;; Org may read `_x_' in a URL as emphasis and hide the markers;
        ;; deleting those would corrupt the URL shown.
        (remove-text-properties start end '(invisible nil))
        (add-face-text-property start end 'org-link)
        (if desc-start
            (progn
              (put-text-property start desc-start 'invisible 'org-link)
              (put-text-property desc-end end 'invisible 'org-link))
          (put-text-property start path-start 'invisible 'org-link)
          (put-text-property (- end 2) end 'invisible 'org-link))
        ;; From the URL, not the brackets: link-hint hints a button and a
        ;; bare URL separately unless they start at the same place.
        (make-text-button path-start end
                          'action (lambda (_) (night/h-mail-follow-url url))
                          'follow-link t
                          'help-echo url
                          'night-mail-url url)
        (goto-char end)))
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'invisible nil (point-max))))
          (if (eq (get-text-property pos 'invisible) t)
              (delete-region pos next)
            (setq pos next)))))
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'face nil (point-max))))
          (put-text-property pos next 'font-lock-face (get-text-property pos 'face))
          (setq pos next))))
    (when night/mail-collapse-history
      (night/h-mail-collapse-quote-blocks))
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (buffer-string)))

(defun night/h-link-hint-next-mail-url (bound)
  "Return the start of the next rendered mail link before BOUND."
  (link-hint--next-property 'night-mail-url bound))

(defun night/h-link-hint-mail-url-at-point ()
  "Return the URL of the rendered mail link at point, or nil."
  (get-text-property (point) 'night-mail-url))

(after! link-hint
  ;; A rendered link's button spans `url][desc]]', and link-hint's generic
  ;; `button' type copies the whole button text. This type yields the URL
  ;; alone, and wins over `button' at the same position by coming first.
  (link-hint-define-type 'night-mail-url
    :next #'night/h-link-hint-next-mail-url
    :at-point-p #'night/h-link-hint-mail-url-at-point
    :vars '(notmuch-show-mode)
    :open #'night/h-mail-follow-url
    :copy #'kill-new)
  (add-to-list 'link-hint-types 'link-hint-night-mail-url))

(defvar night/notmuch-link-display 'literal
  "How HTML mail's links show: `literal' (`[[url][desc]]') or `descriptive'.
One setting for every message buffer; `night/notmuch-toggle-link-display'
switches it, and savehist keeps it across sessions.")

(defun night/h-notmuch-apply-link-display ()
  "Show links in the current buffer as `night/notmuch-link-display' says."
  ;; With the default spec t, any `invisible' text is hidden, `org-link'
  ;; included; a list hides only what it names.
  (when (eq buffer-invisibility-spec t)
    (setq buffer-invisibility-spec (list t)))
  (add-to-invisibility-spec 'night-mail-history)
  (if (eq night/notmuch-link-display 'descriptive)
      (add-to-invisibility-spec '(org-link))
    (remove-from-invisibility-spec '(org-link)))
  ;; The text is unchanged, so redisplay would otherwise keep the old view.
  (force-window-update (current-buffer)))

(defvar-local night/h-notmuch-echoed-url nil
  "The URL `night/h-notmuch-echo-link-url' last showed in this buffer.")

(defun night/h-notmuch-echo-link-url ()
  "Show the URL of the link at point while links are descriptive.
Only on arriving at a link, so it does not repeat on every motion, and
without logging to *Messages*."
  (let ((url (and (eq night/notmuch-link-display 'descriptive)
                  (get-text-property (point) 'night-mail-url))))
    (unless (equal url night/h-notmuch-echoed-url)
      (setq night/h-notmuch-echoed-url url)
      (when url
        (let ((message-log-max nil))
          (message "%s" url))))))

(defun night/h-notmuch-show-setup-link-echo ()
  "Echo link URLs in this message buffer; see `night/h-notmuch-echo-link-url'."
  (add-hook 'post-command-hook #'night/h-notmuch-echo-link-url nil t))

(defun night/notmuch-toggle-link-display ()
  "Toggle HTML mail's links between `[[url][desc]]' and just desc.
Applies to every message buffer, open or later. The notmuch counterpart
of `org-toggle-link-display', which is remapped to it in
`notmuch-show-mode-map'."
  (interactive)
  (setq night/notmuch-link-display
        (if (eq night/notmuch-link-display 'descriptive) 'literal 'descriptive))
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'notmuch-show-mode)
        (night/h-notmuch-apply-link-display))))
  (message "Links: %s" night/notmuch-link-display))

(defun night/h-notmuch-insert-html-as-org (msg part)
  "Insert the text/html PART of MSG as fontified Org; nil if that fails."
  (condition-case err
      (let* ((html (notmuch-get-bodypart-text msg part notmuch-show-process-crypto))
             (org (and (<= (length html) night/notmuch-html-org-max-size)
                       (night/h-html-to-org html))))
        (when org
          (night/h-notmuch-apply-link-display)
          (insert (night/h-org-fontify-for-display org))
          t))
    (error
     (message "night/notmuch: HTML to Org failed, using shr: %s" (error-message-string err))
     nil)))

(defun night/h-notmuch-show-html (orig msg part content-type nth depth button)
  "Show a text/html part as Org, falling back to ORIG (shr)."
  (or (and (eq night/notmuch-html-renderer 'org)
           (night/h-notmuch-insert-html-as-org msg part))
      (funcall orig msg part content-type nth depth button)))

(defun night/notmuch-toggle-html-renderer ()
  "Switch HTML mail between Org and shr, which can show images."
  (interactive)
  (setq night/notmuch-html-renderer
        (if (eq night/notmuch-html-renderer 'org) 'shr 'org))
  (when (derived-mode-p 'notmuch-show-mode)
    (notmuch-show-refresh-view))
  (message "HTML mail renders with %s" night/notmuch-html-renderer))

(defun night/h-notmuch-find-html-part (parts)
  "Return the first text/html part in the MIME tree PARTS, or nil."
  (seq-some
   (lambda (part)
     (let ((content (plist-get part :content)))
       (cond
        ((string-equal-ignore-case (or (plist-get part :content-type) "") "text/html") part)
        ;; A multipart's content is its child parts.
        ((and (consp content) (plist-get (car content) :content-type))
         (night/h-notmuch-find-html-part content)))))
   parts))

(defun night/notmuch-show-html-in-org ()
  "Open the HTML of the message at point as an Org buffer.
For what the inline view lacks: folding, `org-store-link', refiling
into notes. The buffer is read-only and marked as mail."
  (interactive)
  (let* ((msg (notmuch-show-get-message-properties))
         (part (night/h-notmuch-find-html-part (plist-get msg :body)))
         (org (and part
                   (night/h-html-to-org
                    (notmuch-get-bodypart-text msg part notmuch-show-process-crypto))))
         (oneline (lambda (s) (replace-regexp-in-string "[\n\r]+" " " (or s "")))))
    (cond
     ((not part) (user-error "This message has no HTML part"))
     ((not org) (user-error "pandoc could not convert this message"))
     (t
      ;; Read the headers here: they come from text properties of the show buffer.
      (let ((subject (funcall oneline (notmuch-show-get-subject)))
            (header (concat
                     (format "From: %s\nDate: %s\n"
                             (funcall oneline (notmuch-show-get-from))
                             (funcall oneline (notmuch-show-get-date)))
                     (format "[[notmuch:%s][Open in notmuch]]\n\n" (notmuch-show-get-message-id)))))
        (with-current-buffer (get-buffer-create (format "*mail-org: %s*" subject))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "#+title: %s\n" subject) header org))
          (org-mode)
          (when night/mail-collapse-history
            (org-element-map (org-element-parse-buffer) 'quote-block
              (lambda (element) (org-fold-hide-block-toggle t t element))))
          (setq night/mail-buffer-p t
                buffer-read-only t)
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (pop-to-buffer (current-buffer))))))))

;;; Search buffers
;; Background tints mark unread and flagged threads, so the per-field
;; colors (dates, authors, tags) stay readable.

(defface night/notmuch-search-unread
  '((((class color) (background light)) :weight bold :background "#ccdfff" :extend t)
    (((class color) (background dark)) :weight bold :background "#242679" :extend t)
    (t :weight bold))
  "Face for unread threads in notmuch search buffers.
The tints are Modus's subtle blue backgrounds."
  :group 'notmuch-faces)

(defface night/notmuch-search-flagged
  '((((class color) (background light)) :background "#ffcfbf" :extend t)
    (((class color) (background dark)) :background "#620f2a" :extend t))
  "Face for flagged threads in notmuch search buffers.
Its background wins over `night/notmuch-search-unread', whose bold then
marks a thread that is both. The tints are Modus's subtle red backgrounds."
  :group 'notmuch-faces)

;; A grouped search holds its results until notmuch finishes, then inserts
;; them ordered by group. notmuch's own insertion does the rest, so
;; refreshing keeps point on the same thread. Retagging a line redraws it
;; in place; it moves to its new group on the next refresh.

(defcustom night/notmuch-search-groups
  '(("unread" "flagged") ("unread") ("flagged"))
  "Tag sets that order a grouped notmuch search, from the top.
A thread goes in the first group whose tags it all carries, and threads
in none come last. Each group keeps notmuch's date order."
  :type '(repeat (repeat string))
  :group 'notmuch)

(defcustom night/notmuch-grouped-queries '("tag:inbox")
  "Queries whose search buffers are ordered by `night/notmuch-search-groups'.
`night/notmuch-search-toggle-grouping' overrides this for one buffer."
  :type '(repeat string)
  :group 'notmuch)

(defvar-local night/notmuch-search-grouped 'auto
  "Whether this search buffer is grouped: t, nil, or `auto'.
`auto' groups it when its query is in `night/notmuch-grouped-queries'.
Permanent, since every refresh re-runs `notmuch-search-mode'.")
(put 'night/notmuch-search-grouped 'permanent-local t)

(defvar-local night/h-notmuch-search-held nil
  "Results of a grouped search, newest last, held until the search ends.")

(defvar night/h-notmuch-search-releasing nil
  "Non-nil while held results are inserted, so they pass the hold.")

(defun night/h-notmuch-search-grouped-p ()
  "Non-nil if the current search buffer is grouped."
  (cond
   ((eq night/notmuch-search-grouped 'auto)
    (and (member notmuch-search-query-string night/notmuch-grouped-queries) t))
   (t night/notmuch-search-grouped)))

(defun night/h-notmuch-search-group (result)
  "Return the index in `night/notmuch-search-groups' of RESULT's group."
  (let ((tags (plist-get result :tags)))
    (or (cl-position-if (lambda (group) (cl-subsetp group tags :test #'equal))
                        night/notmuch-search-groups)
        (length night/notmuch-search-groups))))

(defun night/h-notmuch-search-hold-result (orig result)
  "Hold RESULT in a grouped search buffer; insert it with ORIG otherwise."
  (cond
   ((and (not night/h-notmuch-search-releasing) (night/h-notmuch-search-grouped-p))
    (push result night/h-notmuch-search-held))
   (t (funcall orig result))))

(defun night/h-notmuch-search-release-results (proc _event)
  "Insert the results PROC's grouped search held, ordered by group.
Runs before `notmuch-search-process-sentinel' ends the buffer."
  (let ((buffer (process-buffer proc)))
    (when (and (memq (process-status proc) '(exit signal))
               (buffer-live-p buffer))
      (with-current-buffer buffer
        (let ((results (nreverse night/h-notmuch-search-held))
              (night/h-notmuch-search-releasing t)
              (inhibit-read-only t))
          (setq night/h-notmuch-search-held nil)
          (dolist (result (cl-stable-sort results #'< :key #'night/h-notmuch-search-group))
            (notmuch-search-append-result result)))))))

(defun night/h-notmuch-search-thread-position (thread)
  "Return the start of THREAD's line in this search buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (cl-loop until (eobp)
             when (equal (plist-get (notmuch-search-get-result) :thread) thread)
             return (point)
             do (forward-line 1))))

(defun night/h-notmuch-redraw-parent-line ()
  "Redraw this thread's line in the search buffer it was opened from.
On `notmuch-after-tag-hook'. notmuch redraws a search line only for tag
changes made in the search buffer itself, so a thread read here would
otherwise still look unread there until a refresh. The line keeps its
place, and its `:orig-tags', so removed tags show as removed."
  (when (and (derived-mode-p 'notmuch-show-mode)
             (buffer-live-p notmuch-show-parent-buffer)
             (stringp notmuch-show-thread-id)
             (string-prefix-p "thread:" notmuch-show-thread-id))
    (condition-case err
        (let ((thread (string-remove-prefix "thread:" notmuch-show-thread-id))
              (fresh (car (notmuch-call-notmuch-sexp
                           "search" "--format=sexp" "--format-version=5" "--exclude=false"
                           notmuch-show-thread-id))))
          (with-current-buffer notmuch-show-parent-buffer
            (let ((pos (and fresh (derived-mode-p 'notmuch-search-mode)
                            (night/h-notmuch-search-thread-position thread))))
              (when pos
                (save-excursion
                  (notmuch-search-update-result
                   (plist-put (copy-sequence (notmuch-search-get-result pos))
                              :tags (plist-get fresh :tags))
                   pos))))))
      ;; A stale line is cosmetic; it must never get in the way of tagging.
      (error (message "night/notmuch: could not redraw the search line: %s"
                      (error-message-string err))))))

(defun night/notmuch-search-toggle-grouping ()
  "Toggle ordering this search by `night/notmuch-search-groups', then refresh.
The choice holds for this buffer across refreshes."
  (interactive)
  (setq night/notmuch-search-grouped (not (night/h-notmuch-search-grouped-p)))
  (notmuch-search-refresh-view)
  (message "Mail search grouping: %s" (if night/notmuch-search-grouped "on" "off")))

(defun night/notmuch-inbox ()
  "Open the inbox: the notmuch search for `tag:inbox'."
  (interactive)
  (notmuch-search "tag:inbox"))

(defun night/mail-open-from-notification (&rest ids)
  "Show the mail of a clicked desktop alert in a raised graphical frame.

IDS are the alert's message IDs: one opens its thread, several open a
search for them, and none (a batch too large to list) opens the unread
inbox. `email/bin/night-mail-notify --open' calls this through the GUI
server. Returns t."
  (require 'notmuch)
  (let* ((graphic (seq-filter #'display-graphic-p (cons (selected-frame) (frame-list))))
         (frame (or (seq-find (lambda (f) (eq (frame-visible-p f) t)) graphic)
                    (car graphic)
                    (make-frame))))
    (make-frame-visible frame)
    (select-frame frame)
    (if (cdr ids)
        (notmuch-search (mapconcat #'notmuch-id-to-query ids " or "))
      (if ids
          (notmuch-show (notmuch-id-to-query (car ids)))
        (notmuch-search "tag:inbox and tag:unread")))
    ;; Activates Emacs itself, so no window-manager permission is needed.
    (select-frame-set-input-focus frame)
    t))
;;;
(after! notmuch
  (setq notmuch-command (or (executable-find "notmuch") "/opt/homebrew/bin/notmuch"))
  (night/h-notmuch-version-check)

  (advice-add 'notmuch-poll :override #'night/h-notmuch-poll-async)
  (advice-add 'notmuch-show-insert-forest :filter-args #'night/h-notmuch-order-forest)
  (advice-remove 'notmuch-show-command-hook #'night/h-mail-dismiss-open-notification)
  (advice-add 'notmuch-show-command-hook :after #'night/h-mail-dismiss-visible-notifications)
  (advice-add 'notmuch-show-insert-part-text/html :around #'night/h-notmuch-show-html)
  (advice-add 'browse-url :before-while #'night/h-mail-browse-url-guard)
  (advice-add 'shr-browse-url :around #'night/h-mail-shr-browse-url-a)
  (advice-add 'notmuch-search-append-result :around #'night/h-notmuch-search-hold-result)
  (advice-add 'notmuch-search-process-sentinel :before #'night/h-notmuch-search-release-results)
  (add-hook 'notmuch-after-tag-hook #'night/h-notmuch-redraw-parent-line)
  (add-hook 'notmuch-show-mode-hook #'night/h-notmuch-show-setup-link-echo)

  ;; Of a multipart/alternative, show the HTML (rendered as Org) rather
  ;; than the plain text. multipart/related is an HTML part with its images.
  (setq notmuch-multipart/alternative-discouraged '("text/plain"))

  (setq mail-user-agent 'notmuch-user-agent)

  ;; Earlier entries win per attribute: flagged's background, unread's bold.
  (setq notmuch-search-line-faces
        '(("flagged" . night/notmuch-search-flagged)
          ("unread" . night/notmuch-search-unread)))

  ;; Tags that mean "where it is" (inbox, deleted) become folder moves on the
  ;; server at the next sync; see email/notmuch-hooks/pre-new.
  (setq notmuch-archive-tags '("-inbox" "-unread")
        notmuch-show-mark-read-tags '("-unread")
        notmuch-search-oldest-first nil
        notmuch-show-relative-dates t
        notmuch-mua-cite-function #'message-cite-original-without-signature
        notmuch-maildir-use-notmuch-insert t)

  (let ((account (night/mail-account)))
    (cond
     (account
      ;; `notmuch insert' tags and files the copy in one step; mbsync then
      ;; uploads it to the server's Sent and Drafts.
      (setq notmuch-fcc-dirs (format "%s/Sent +sent -inbox -unread" account)
            notmuch-draft-folder (format "%s/Drafts" account)))
     (t
      (display-warning
       'night-email
       "no mail account under the notmuch mail root, so sent mail will not be saved; see docs/email.md"))))

  ;; `tag:deleted' is in search.exclude_tags, but naming it in a query lifts
  ;; the exclusion, which is what the trash search relies on.
  (setq notmuch-saved-searches
        '((:name "inbox"   :query "tag:inbox"   :key "i" :sort-order newest-first)
          (:name "unread"  :query "tag:unread"  :key "u" :sort-order newest-first)
          (:name "flagged" :query "tag:flagged" :key "f" :sort-order newest-first)
          (:name "todo"    :query "tag:todo"    :key "t" :sort-order newest-first)
          (:name "waiting" :query "tag:waiting" :key "w" :sort-order newest-first)
          (:name "sent"    :query "tag:sent"    :key "s" :sort-order newest-first)
          (:name "drafts"  :query "tag:draft"   :key "d" :sort-order newest-first)
          (:name "all"     :query "*"           :key "a" :sort-order newest-first)
          (:name "trash"   :query "tag:deleted" :key "D" :sort-order newest-first)))

  ;; The `k' menu (`notmuch-tag-jump').
  (setq notmuch-tagging-keys
        `((,(kbd "a") notmuch-archive-tags "Archive")
          (,(kbd "d") ("+deleted" "-inbox") "Delete (to Trash)")
          (,(kbd "f") ("+flagged") "Flag")
          (,(kbd "F") ("-flagged") "Unflag")
          (,(kbd "r") notmuch-show-mark-read-tags "Mark read")
          (,(kbd "u") ("+unread") "Mark unread")
          (,(kbd "t") ("+todo") "Todo")
          (,(kbd "T") ("-todo") "Done")
          (,(kbd "w") ("+waiting") "Waiting")
          (,(kbd "W") ("-waiting") "No longer waiting")))

  (map! :map (notmuch-hello-mode-map notmuch-search-mode-map notmuch-tree-mode-map notmuch-show-mode-map)
        :localleader
        :desc "Compose" "c" #'notmuch-mua-new-mail
        :desc "Sync mail" "u" #'night/mail-sync
        :desc "Search (consult)" "/" #'consult-notmuch)
  ;; evil-collection binds `K' to the tag menu, but Doom keeps `K' for
  ;; `+lookup/documentation' (it is on `evil-collection-key-blacklist'),
  ;; which has nothing to look up in mail.
  (map! :map (notmuch-search-mode-map notmuch-tree-mode-map notmuch-show-mode-map)
        :nv "K" #'notmuch-tag-jump)

  (map! :map notmuch-search-mode-map
        :localleader
        :desc "Toggle unread-first grouping" "s" #'night/notmuch-search-toggle-grouping)

  (map! :map notmuch-show-mode-map
        :localleader
        :desc "HTML in an Org buffer" "o" #'night/notmuch-show-html-in-org
        :desc "Toggle HTML renderer" "h" #'night/notmuch-toggle-html-renderer
        :desc "Toggle thread order" "s" #'night/notmuch-toggle-thread-order
        :desc "Toggle link display" "l" #'night/notmuch-toggle-link-display)
  (define-key notmuch-show-mode-map [remap org-toggle-link-display]
              #'night/notmuch-toggle-link-display))

(after! (org notmuch)
  ;; `notmuch:id:' links from `org-store-link' and the "e" capture template.
  (require 'ol-notmuch))

(after! message
  ;; msmtp picks the account from the From header and reads the password from
  ;; the Keychain; see email/templates/msmtp-config.tmpl.
  (setq message-send-mail-function #'message-send-mail-with-sendmail
        sendmail-program (or (executable-find "msmtp") "/opt/homebrew/bin/msmtp")
        message-sendmail-envelope-from 'header
        message-sendmail-f-is-evil t
        message-sendmail-extra-arguments '("--read-envelope-from")
        message-kill-buffer-on-exit t)

  (map! :map message-mode-map
        :localleader
        :desc "Attach file" "a" #'mml-attach-file
        :desc "HTML from Org markup" "h" #'org-mime-htmlize
        :desc "Edit body in Org" "e" #'org-mime-edit-mail-in-org-mode))

(after! savehist
  (add-to-list 'savehist-additional-variables 'night/notmuch-link-display))

(after! org-mime
  ;; Build the HTML part with message-mode's MML, which notmuch sends as is.
  (setq org-mime-library 'mml))
;;;
(night/set-leader-keys "o m" #'night/notmuch-inbox "Mail inbox")
(night/set-leader-keys "o M" #'notmuch "Mail (notmuch hello)")
