;;; machine-policy-tests.el --- Managed workstation policy -*- lexical-binding: t; -*-
;;; Commentary:
;; Exercise policy loading and provisioning without loading editor packages.
;;; Code:
(require 'ert)
(require 'cl-lib)
(defconst be/policy-test-root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))
(add-to-list 'load-path (expand-file-name "local-packages" be/policy-test-root))
(require 'be-system)
(defvar be/allow-private-config)

(ert-deftest be/machine-policy-precedes-provisioning ()
  (let ((directory (make-temp-file "emacs-policy-" t))
        (process-environment (copy-sequence process-environment))
        (exec-path (copy-sequence exec-path))
        (be/allow-tool-installation t)
        (be/allow-private-config t))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".config" directory))
          (with-temp-file (expand-file-name ".config/emacs-machine.el" directory)
            (insert ";;; -*- lexical-binding: t; -*-\n(setq be/allow-tool-installation nil be/allow-private-config nil)\n"))
          (setenv "HOME" directory)
          (setenv "XDG_CONFIG_HOME" "")
          (with-temp-buffer
            (insert-file-contents (expand-file-name "init.el" be/policy-test-root))
            (goto-char (point-min))
            (let (form loaded)
              (while (not (equal (setq form (read (current-buffer))) '(require 'be-system)))
                (when (and (listp form) (eq (car form) 'load))
                  (eval form t)
                  (setq loaded t)))
              (should loaded)))
          (should-not be/allow-tool-installation)
          (should-not be/allow-private-config)
          (with-temp-buffer
            (insert-file-contents (expand-file-name "init.el" be/policy-test-root))
            (goto-char (point-min))
            (let ((guards 0))
              (cl-letf (((symbol-function 'be/setup-encryption) (lambda () (ert-fail "Created private key")))
                        ((symbol-function 'be/load-optional-user-file) (lambda (&rest _) (ert-fail "Loaded private file"))))
                (condition-case nil
                    (while t
                      (let ((form (read (current-buffer))))
                        (when (and (listp form) (eq (car form) 'when)
                                   (eq (cadr form) 'be/allow-private-config))
                          (eval form t)
                          (cl-incf guards))))
                  (end-of-file nil)))
              (should (= guards 2))))
          (cl-letf (((symbol-function 'be/tool-present-p) (lambda (_) nil))
                    ((symbol-function 'be/queue-tool) (lambda (&rest _) (ert-fail "Queued installation")))
                    ((symbol-function 'be/run-installer) (lambda (&rest _) (ert-fail "Ran installation"))))
            (dolist (noninteractive '(t nil))
              (dolist (tool '("stack" "cabal" "haskell-language-server-wrapper" "uv"))
                (should-not (be/ensure-tool tool)))))
          (cl-letf (((symbol-function 'be/tool-present-p) (lambda (_) t)))
            (should (be/ensure-tool "stack"))))
      (delete-directory directory t))))

;;; machine-policy-tests.el ends here
