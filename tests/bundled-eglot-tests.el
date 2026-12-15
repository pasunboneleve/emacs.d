;;; bundled-eglot-tests.el --- Bundled LSP integration contract -*- lexical-binding: t; -*-
;;; Commentary:
;; A local protocol peer exercises Eglot without downloading a language server.
;;; Code:
(require 'ert)
(require 'eglot)
(require 'flymake)
(require 'xref)
(defvar trusted-content)
(defconst be/lsp-test-directory (file-name-directory load-file-name))

(define-derived-mode be/lsp-test-mode prog-mode "LSP-Fixture")

(ert-deftest be/bundled-eglot-lsp-contract ()
  (let* ((root (make-temp-file "bundled-eglot-" t))
         (file (expand-file-name "sample.fixture" root))
         (trusted-content (list (file-name-as-directory root)))
         (eglot-server-programs
          `((be/lsp-test-mode . ("python3" ,(expand-file-name "lsp-fixture.py" be/lsp-test-directory)))))
         (eglot-sync-connect 10)
         (eglot-autoshutdown t)
         (eglot-confirm-server-initiated-edits nil)
         (eglot-events-buffer-size 0)
         buffer server)
    (unwind-protect
        (progn
          (write-region "fixtureSymbol\n" nil file nil 'silent)
          (setq buffer (find-file-noselect file))
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (be/lsp-test-mode)
            (call-interactively #'eglot)
            (setq server (eglot-current-server))
            (should server)
            (should (bound-and-true-p eglot--managed-mode))
            (goto-char (point-min))
            (let* ((completion (eglot-completion-at-point))
                   (candidates (all-completions "fixture" (nth 2 completion))))
              (should (member "fixtureSymbol" candidates)))
            (should (xref-backend-definitions 'eglot "fixtureSymbol"))
            (let ((deadline (+ (float-time) 5)))
              (while (and (< (float-time) deadline)
                          (not (cl-find-if (lambda (diagnostic)
                                         (string-suffix-p "fixture diagnostic"
                                                          (flymake-diagnostic-text diagnostic)))
                                       (flymake-diagnostics))))
                (flymake-start)
                (accept-process-output nil 0.05)))
            (should (cl-find-if (lambda (diagnostic)
                                  (string-suffix-p "fixture diagnostic"
                                                   (flymake-diagnostic-text diagnostic)))
                                (flymake-diagnostics)))
            (should (equal (plist-get
                            (jsonrpc-request server :textDocument/hover
                                             (eglot--TextDocumentPositionParams))
                            :contents)
                           '(:kind "plaintext" :value "fixture hover")))))
      (when (and server (jsonrpc-running-p server)) (eglot-shutdown server))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory root t))))
;;; bundled-eglot-tests.el ends here
