;;; autoload/org/links/night-ol.el -*- lexical-binding: t; -*-
;; This file is about `.ol` files which are just "shortcut" files, not the package `ol.el`.
;;;
(after! (org)
  (add-to-list 'auto-mode-alist '("\\.\\(ol\\)\\'" . org-mode))

  (defcustom night/ol-enabled t
    "Whether to follow .ol links"
    :type '(choice (const :tag "disabled" nil)
            (const :tag "enabled" t)))

  (defcustom night/ol-refused-link-types
    '("elisp" "shell" "babel-run" "open" "open-zf" "zopen" "videofile" "file+sys")
    "Link types `night/ol-follow' never follows, even under `night/trusted-roots'.

These run code or hand a path to the OS launcher (`open:' and its
aliases launch `.app' and `.command' files), and an `.ol' file is
followed the moment it is opened, so a mistaken one would act before
you could look at it.  Open the file and follow the link by hand
instead; that path still asks where Org asks."
    :type '(repeat string)
    :group 'night)

  (defun night/h-ol-link-type (ol-link)
    "Return the type of the first link in OL-LINK, as Org parses it, or nil."
    (with-temp-buffer
      (let ((org-inhibit-startup t))
        (insert ol-link)
        (delay-mode-hooks (org-mode))
        (goto-char (point-min))
        (let ((link (org-element-link-parser)))
          (and link (org-element-property :type link))))))

  (defun night/ol-follow (&optional buffer)
    "Follow the Org link that BUFFER (default: the current one) consists of.
Refuses the types in `night/ol-refused-link-types'."
    (interactive)
    (when night/ol-enabled
      (let ((buffer
             (or buffer
                 (current-buffer))))
        (let ((ol-link (with-current-buffer buffer
                         (buffer-substring-no-properties (point-min) (point-max)))))

          (when (ignore-errors
                  (string=
                   (substring-no-properties ol-link 0 2)
                   "[[")) ;; the rigidity here will hopefully help us avoid acting on files that are only coincidentally named as org-link files.
            (let ((type (night/h-ol-link-type ol-link)))
              (cond
               ((or (null type)
                    (member-ignore-case type night/ol-refused-link-types))
                (message "night/ol-follow: not following a `%s:' link" (or type "unparsable")))
               (t
                (org-link-open-from-string ol-link)
                (kill-buffer buffer) ;; so that `find-file-hook' is run again if it is opened
                ))))))))
  )
