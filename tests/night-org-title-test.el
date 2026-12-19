;;; night-org-title-test.el --- Generated titles in Doom Emacs -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest night/org-title-version-context ()
  (with-temp-buffer
    (setq buffer-file-name "/models/Astra/6.3/gen.org")
    (should (equal (night/org-title) "Astra/6.3")))
  (dolist (version '("7" "6.03.1" "v6.3" "o3" "6.3a" "7B"))
    (dolist (name '("gen" "notes" "readme"))
      (should (equal (night/org-title (format "HOME:models/Astra/%s/%s.org" version name))
                     (concat "Astra/" version))))))

(ert-deftest night/org-title-preserves-descriptive-names ()
  (should (equal (night/org-title "Astra/6.3/spec.org") "6.3/spec"))
  (should (equal (night/org-title "Astra/6.3.org") "Astra/6.3"))
  (should (equal (night/org-title "Astra/v6.3a/gen.org") "v6.3a"))
  (should (equal (night/org-title "models/Astra6.3/gen.org") "Astra6.3"))
  (should (equal (night/org-title "models/Astra/papers/gen.org") "Astra/papers"))
  (should (equal (night/org-title "6.3/gen.org") "6.3"))
  (should (equal (night/org-title "/6.3/gen.org") "6.3")))
