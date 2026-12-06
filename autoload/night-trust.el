;;; autoload/night-trust.el -*- lexical-binding: t; -*-
;;
;; Which files may run code without asking.
;;
;; A *trusted root* is a directory whose content the owner wrote: notes, this
;; config, the scripts repository.  Anything else (a clone, a download, a mail
;; attachment, an agent's output) is untrusted, and opening or following it
;; must not run code on its own.  `night/trusted-file-p' is the one predicate
;; every such decision goes through: the `.ol' auto-follow and the
;; `..startup..' block in night-extension-hooks.el, and the babel and `elisp:'
;; confirmations.
;;
;; Loaded top level and free of load-time dependencies, so its load order
;; inside the autoload/ sweep does not matter.

(require 'cl-lib)

(defcustom night/trusted-roots
  '("~/notes" "~/doom.d" "~/scripts")
  "Directories whose files may run code without a prompt.

Each entry is a directory; a file is trusted when its canonical path
(see `file-truename') lies inside the canonical path of an entry.  Remote
\(TRAMP) files are never trusted, whatever their path.  Entries that are
not absolute, or are empty, are ignored rather than read relative to
`default-directory'.

Keep this to directories you write yourself.  A clone of someone else's
repository placed inside one of them becomes trusted too."
  :type '(repeat directory)
  :group 'night)

(defun night/h-trusted-root-dirs ()
  "Return `night/trusted-roots' as canonical directory names.
Each ends in a slash, so that \"~/notes\" does not also admit
\"~/notes-evil\"."
  (delete-dups
   (cl-loop for root in night/trusted-roots
            when (and (stringp root)
                      (not (string-empty-p root))
                      (file-name-absolute-p root)
                      (not (file-remote-p root)))
            collect (file-name-as-directory
                     (file-truename (expand-file-name root))))))

(defun night/trusted-file-p (file)
  "Non-nil if FILE is a local file under one of `night/trusted-roots'.

Both sides are compared as truenames, so neither a `..' component nor a
symlink inside a root can point the check somewhere else.  A remote
\(TRAMP) FILE is never trusted, and neither is a nil FILE."
  (and (stringp file)
       (not (string-empty-p file))
       (not (file-remote-p file))
       (let ((true (file-truename (expand-file-name file))))
         (and (not (file-remote-p true))
              (cl-some (lambda (root) (string-prefix-p root true))
                       (night/h-trusted-root-dirs))
              t))))

(defun night/trusted-buffer-p (&optional buffer)
  "Non-nil if BUFFER (default: the current one) visits a trusted file.

An indirect buffer is judged by its base buffer, and a buffer that
visits no file is never trusted.  See `night/trusted-file-p'."
  (let ((buffer (or buffer (current-buffer))))
    (night/trusted-file-p
     (buffer-file-name (or (buffer-base-buffer buffer) buffer)))))
;;;
(defun night/confirm-unless-trusted (prompt)
  "Return non-nil if code may run here: at once in a trusted buffer,
otherwise only if the user answers PROMPT with yes.
See `night/trusted-buffer-p'."
  (or (night/trusted-buffer-p)
      (yes-or-no-p prompt)))

(defun night/org-confirm-babel-evaluate-p (_lang _body)
  "Value for `org-confirm-babel-evaluate': ask unless the buffer is trusted.
A buffer that visits no file is not trusted, so it asks too.  Org export
evaluates in a copy that keeps the original `buffer-file-name', so an
export of a trusted file does not ask."
  (not (night/trusted-buffer-p)))

(defun night/org-link-elisp-confirm (prompt)
  "Value for `org-link-elisp-confirm-function': no prompt in a trusted
buffer, `yes-or-no-p' with PROMPT anywhere else."
  (night/confirm-unless-trusted prompt))

;; Doom sets both to nil in `+org-init-babel-h', which runs from
;; `org-load-hook' inside org.el's own load; `after!' bodies run after it.
(after! org
  (setq org-confirm-babel-evaluate #'night/org-confirm-babel-evaluate-p
        org-link-elisp-confirm-function #'night/org-link-elisp-confirm))
;;;
