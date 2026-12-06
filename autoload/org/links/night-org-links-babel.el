;;; night-org-links-babel.el ---                     -*- lexical-binding: t; -*-
;;;
;; https://emacs.stackexchange.com/questions/50985/can-org-mode-link-to-a-babel-block?rq=1
;;
;; [[id:03ca90e6-a445-4487-9e19-ef527bc37763][orgmode/links:=babel-run=]]
(declare-function night/confirm-unless-trusted "night-trust")

(defun night/org-link-babel-run-follow (path _arg)
  "Run the babel block PATH names, as `org-babel-ref-resolve' reads it.

`org-babel-ref-resolve' only asks through `org-confirm-babel-evaluate'
in the buffer that holds the block, which may be a trusted file even
when the link sits in an untrusted one, and the link can pass that
block arguments.  So ask here first, judged by the buffer holding the
link; see `night/confirm-unless-trusted'."
  (when (night/confirm-unless-trusted
         (format "Run the babel block `%s'? " path))
    (org-babel-ref-resolve path)))

(after! (org ol)
(org-link-set-parameters
 "babel-run"
 :follow #'night/org-link-babel-run-follow))
;;;
