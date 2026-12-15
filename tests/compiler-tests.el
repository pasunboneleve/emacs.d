;;; compiler-tests.el --- Compiler-visible lazy dependencies -*- lexical-binding: t; -*-
;;; Commentary:
;; Run in a fresh Emacs so runtime imports cannot hide missing declarations.
;;; Code:
(require 'ert)
(require 'bytecomp)
(require 'check-declare)
(defconst be/compiler-test-root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))
(add-to-list 'load-path (expand-file-name "local-packages" be/compiler-test-root))

(ert-deftest be/system-compiles-without-unresolved-functions ()
  (let* ((directory (make-temp-file "be-system-compile-" t))
         (source (expand-file-name "local-packages/be-system.el" be/compiler-test-root))
         (copy (expand-file-name "be-system.el" directory))
         (byte-compile-warnings '(unresolved callargs))
         (byte-compile-error-on-warn t))
    (unwind-protect
        (progn
          (dolist (feature '(be-install be-assets use-package-core))
            (should-not (featurep feature)))
          (copy-file source copy)
          (should (byte-compile-file copy))
          (should (file-exists-p (concat copy "c")))
          (dolist (feature '(be-install be-assets use-package-core))
            (should-not (featurep feature)))
          (should-not (check-declare-file source)))
      (delete-directory directory t))))
;;; compiler-tests.el ends here
