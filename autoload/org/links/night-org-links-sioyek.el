;;; autoload/org/links/night-org-links-sioyek.el -*- lexical-binding: t; -*-

(defun night/org-link-sioyek-follow (link arg)
  (cl-destructuring-bind (path &optional args)
      (split-string link "::")
    (cl-destructuring-bind (&optional page-number offset-x offset-y zoom-level)
        (cond
         ((length> args 0) (split-string args ":"))
         (t nil))
      (let* (
             (cmd (list
                   "open-sioyek-v2"
                   ;; "sioyek"
                   path)))
        (when page-number
          (setq cmd (append
                     cmd
                     (list "--page"
                           page-number
                           ;; (+ 1 (string-to-number page-number))
                           ;; fixed in [agfi:h-sioyek-org-pdf-link-create] instead
                           ))))
        (when offset-x
          (setq cmd (append
                     cmd
                     (list "--xloc" offset-x))))
        (when offset-y
          (setq cmd (append
                     cmd
                     (list "--yloc" offset-y))))
        (when zoom-level
          (setq cmd (append
                     cmd
                     (list "--zoom" zoom-level))))
        (night/brishz-ll
         :callback t
         :command cmd)))))

(org-link-set-parameters "sioyek-v1" :follow #'night/org-link-sioyek-follow)

;;; [[sioyek://open?path=~/x.pdf&page=3][Open]]: an app link, as agent-desk renders a
;;; deliverable's URL in org. Hands the whole URL to macOS `open', so whichever app
;;; registered the `sioyek:' scheme handles it, the same as a browser click on the desk.
(defun night/org-link-sioyek-url-follow (path _arg)
  (let ((url (concat "sioyek:" path)))
    (unless (eql 0 (call-process "/usr/bin/open" nil nil nil url))
      (user-error "open could not hand %s to an app" url))))

(org-link-set-parameters "sioyek" :follow #'night/org-link-sioyek-url-follow)
