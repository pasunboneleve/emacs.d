;;; be-packages.el --- Package sources and compatibility -*- lexical-binding: t; -*-
;;; Commentary:
;; Keep source policy and supported-Emacs release exceptions together.
;;; Code:
(require 'cl-lib)

(defconst be/bundled-eglot-libraries
  '(eglot project xref eldoc flymake jsonrpc external-completion refactor track-changes)
  "Libraries owned by the installed Emacs, never by Elpaca.")

(defun be/check-bundled-dependencies (package dependencies)
  "Reject PACKAGE when DEPENDENCIES need newer bundled Eglot libraries."
  (dolist (dependency dependencies)
    (let ((name (car dependency)) (minimum (cadr dependency)))
      (when (and (memq name be/bundled-eglot-libraries)
                 (progn (require 'package)
                        (not (package-built-in-p name (version-to-list minimum)))))
        (error "%s requires %s %s; Emacs %s bundles %s. Use a compatible package release or upgrade Emacs"
               package name minimum emacs-version
               (or (let ((version (cdr (assq name package--builtin-versions))))
                     (and version (package-version-join version)))
                   "no version"))))))

(defun be/check-elpaca-bundled-dependencies (package)
  "Validate bundled dependency requirements before Elpaca builds PACKAGE."
  (be/check-bundled-dependencies
   (elpaca<-id package) (elpaca--dependencies package)))

(defun be/use-bundled-eglot ()
  "Keep Eglot's library family bundled and enforce consumer requirements."
  (dolist (library be/bundled-eglot-libraries)
    (cl-pushnew library elpaca-ignored-dependencies))
  ;; Elpaca skips missing ignored dependencies; reject those explicitly as well.
  (advice-add 'elpaca-queue-dependencies :before
              #'be/check-elpaca-bundled-dependencies))

(defun be/assert-bundled-eglot ()
  "Fail if a required Eglot library is shadowed by an external installation."
  (dolist (library '(eglot project xref eldoc flymake jsonrpc))
    (require library)
    (let ((file (car (cl-find-if
                       (lambda (entry) (member (cons 'provide library) (cdr entry)))
                       load-history)))
          (directory (expand-file-name "../lisp/" data-directory)))
      (unless (and file (file-in-directory-p file directory))
        (error "%s is shadowed by %s; restart with bundled libraries" library file)))))


(with-eval-after-load 'elpaca-menu-melpa
  ;; GitHub supplies recipes; archive metadata only adds descriptions and dates.
  (advice-add 'elpaca-menu-melpa--metadata :override #'ignore))

(defun be/package-compatibility (recipe)
  "Return Emacs-version-specific overrides for Elpaca RECIPE."
  (let* ((package (format "%s" (plist-get recipe :package)))
         (repo (plist-get recipe :repo)))
    (cond
     ((memq (intern package) be/bundled-eglot-libraries)
      (error "%s is bundled with Emacs; remove its external package declaration" package))
     ((and (< emacs-major-version 30) (equal package "consult-eglot"))
      ;; Version 0.5 needs Eglot 1.16; Emacs 29 bundles Eglot 1.12.
      '(:tag "v0.4.0"))
     ((equal package "delight")
      '(:repo "https://github.com/emacsmirror/delight" :depth 1))
     ((and (< emacs-major-version 30) (equal package "casual"))
      ;; Casual 2.17 requires Emacs 30.1; 2.14 satisfies Anju on Emacs 29.
      '(:tag "2.14.0"))
     ((and (version< emacs-version "29.4") (equal package "consult-gh"))
      ;; Consult-gh 2.5+ needs 29.4; Ubuntu 24.04 supplies 29.3.
      '(:tag "v2.0"))
     ((member (if (consp repo) (car repo) repo)
              '("https://github.com/emacs-mirror/emacs" "emacs-mirror/emacs"))
      ;; GNU ELPA core recipes otherwise clone the whole Emacs tree per package.
      ;; These mirrors contain the separately released ELPA package sources.
      (list :repo (concat "https://github.com/emacs-straight/" package)
            :branch "master" :depth 1 :files '(:defaults)
            :main (concat package ".el"))))))

(provide 'be-packages)
;;; be-packages.el ends here
