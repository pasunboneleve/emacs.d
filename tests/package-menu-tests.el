;;; package-menu-tests.el --- GitHub recipe indexing -*- lexical-binding: t; -*-
;;; Commentary:
;; Run with Elpaca on load-path.  The cold test downloads its real recipe repo.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'gnutls)
(require 'tls)
(defconst be/menu-test-root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))
(add-to-list 'load-path (expand-file-name "local-packages" be/menu-test-root))
(require 'be-packages)
(require 'elpaca-menu-melpa)

(ert-deftest be/melpa-index-and-refresh-use-github-recipes ()
  (let* ((directory (make-temp-file "emacs-menu-test-" t))
         (elpaca-cache-directory directory)
         (elpaca-menu-melpa--index-cache nil)
         (recipes (expand-file-name "melpa/recipes" directory))
         (file (expand-file-name "be-menu-fixture" recipes))
         (recipe '(be-menu-fixture :fetcher github :repo "example/editor"
                                  :files ("lisp/*.el" "assets") :branch "stable"))
         requested updated)
    (unwind-protect
        (progn
          (make-directory recipes t)
          (with-temp-file file (prin1 recipe (current-buffer)))
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (lambda (url &rest _) (push url requested) (error "Network unavailable")))
                    ((symbol-function 'elpaca-menu-melpa--update)
                     (lambda ()
                       (setq updated t)
                       (with-temp-file file
                         (prin1 (cons (car recipe) (plist-put (copy-tree (cdr recipe)) :branch "next"))
                                (current-buffer))))))
            (let ((candidate (elpaca-menu-melpa 'index 'be-menu-fixture)))
              (should (equal (plist-get candidate :recipe)
                             (append '(:package "be-menu-fixture") (cdr recipe)))))
            (let* ((candidate (elpaca-menu-melpa 'update 'be-menu-fixture))
                   (resolved (plist-get candidate :recipe)))
              (should updated)
              (should (equal (plist-get resolved :branch) "next"))
              (should (equal (plist-get resolved :files) '("lisp/*.el" "assets"))))
            (should-not requested)))
      (delete-directory directory t))))

(ert-deftest be/melpa-cold-github-index-with-blocked-archive ()
  (let* ((directory (make-temp-file "emacs-menu-github-" t))
         (elpaca-cache-directory directory)
         (elpaca-menu-melpa--index-cache nil)
         (retrieve (symbol-function 'url-retrieve-synchronously))
         (verification (list gnutls-verify-error tls-checktrust (getenv "GIT_SSL_NO_VERIFY")))
         blocked)
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (url &rest arguments)
                     (when (string-match-p "\\`https?://\\(?:stable\\.\\)?melpa\\.org[/:]" url)
                       (push url blocked)
                       (error "MELPA archive blocked: %s" url))
                     (apply retrieve url arguments))))
          (dolist (request '(index update))
            (let* ((candidate (elpaca-menu-melpa request 'magit))
                   (recipe (plist-get candidate :recipe)))
              (should (eq (plist-get recipe :fetcher) 'github))
              (should (equal (plist-get recipe :repo) "magit/magit"))))
          (should (file-exists-p (expand-file-name "melpa/.git" directory)))
          (should-not blocked)
          (should (equal verification
                         (list gnutls-verify-error tls-checktrust (getenv "GIT_SSL_NO_VERIFY")))))
      (delete-directory directory t))))

;;; package-menu-tests.el ends here
