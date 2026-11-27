;;; autoload/org/links/night-org-links-open.el -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function org-export-output-file-name "ox")
(declare-function org-id-find "org-id")
(declare-function org-link-set-parameters "ol")

(defun night/org-link-open-follow (path _arg)
  (let ((expanded-path (expand-file-name path)))
    (z awaysh open (identity expanded-path))))

(defun night/org-link-zopen-follow (path _arg)
  "Open PATH using zopen, preserving zsh named directories."
  (z awaysh zopen (identity path)))

(defun night/h-corresponding-pdf-candidates (file)
  "Return PDF candidates for FILE in order of preference."
  (cond
   ((string-equal-ignore-case (or (file-name-extension file) "") "pdf")
    (list file))
   (t
    (let* ((org-p (derived-mode-p 'org-mode))
           (source (cond ((and org-p (string-suffix-p ".gpg" file))
                          (file-name-sans-extension file))
                         (t file)))
           (sibling (concat (file-name-sans-extension source) ".pdf"))
           (export
            (when org-p
              (require 'ox)
              (save-restriction
                (widen)
                ;; Org's PDF exporter determines the TeX path first.
                (let ((tex (org-export-output-file-name ".tex")))
                  (expand-file-name (concat (file-name-sans-extension tex) ".pdf")))))))
      (delete-dups (delq nil (list export sibling)))))))

(defun night/open-corresponding-pdf ()
  "Open the current file's existing PDF in zopen.
For Org files, try the PDF export path before the same-named PDF next
to the source.  Otherwise try the same-named PDF, or the current PDF."
  (interactive)
  (with-current-buffer (or (buffer-base-buffer) (current-buffer))
    (let ((file buffer-file-name))
      (unless file
        (user-error "Current buffer does not visit a file"))
      (when (file-remote-p file)
        (user-error "zopen requires a local file: %s" file))
      (let* ((candidates (night/h-corresponding-pdf-candidates file))
             (pdf (cl-find-if (lambda (path)
                                (and (not (file-remote-p path))
                                     (file-regular-p path)
                                     (file-readable-p path)))
                              candidates)))
        (unless pdf
          (user-error "No readable local PDF found (tried %s)"
                      (mapconcat #'abbreviate-file-name candidates ", ")))
        (night/org-link-zopen-follow pdf nil)))))

(defun night/org-link-pdf-id-follow (path _arg)
  "Open the PDF corresponding to the Org file containing ID PATH.
Accept a stored ID link's optional ::SEARCH suffix."
  (require 'org-id)
  (let* ((id (car (split-string path "::")))
         (marker (org-id-find id 'marker)))
    (unless marker
      (user-error "Cannot find Org ID: %s" id))
    (unwind-protect
        (with-current-buffer (marker-buffer marker)
          (night/open-corresponding-pdf))
      (set-marker marker nil))))

(after! (org ol)
  (org-link-set-parameters "open" :follow #'night/org-link-open-follow)
  ;; See `open-zf' for opening with `night/path-unabbrev'.
  (org-link-set-parameters "zopen" :follow #'night/org-link-zopen-follow)
  (org-link-set-parameters "videofile" :follow #'night/org-link-zopen-follow)
  (org-link-set-parameters "pdf-id" :follow #'night/org-link-pdf-id-follow)

  (provide 'night-org-links-open))
