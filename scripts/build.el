;;; build.el --- Build and check seml-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;; Batch entry points for the Makefile.

;;; Code:

(require 'checkdoc)
(require 'package)

(setq package-user-dir
      (expand-file-name (concat ".elpa/" emacs-version)))
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(package-initialize)

(defun seml-build-install ()
  "Install the dependencies needed to lint and test the package."
  (let* ((package (with-temp-buffer
                    (insert-file-contents "seml-mode.el")
                    (package-buffer-info)))
         (dependencies (append '((package-lint (0)) (htmlize (1 59))
                                 (impatient-mode (1 1)) (simple-httpd (1 5 0)))
                               (package-desc-reqs package))))
    (unless (seq-every-p (lambda (dependency)
                          (apply #'package-installed-p dependency))
                        dependencies)
      (when (equal (getenv "SEML_OFFLINE") "1")
        (error "Missing cached test packages in %s: %s"
               package-user-dir
               (mapconcat (lambda (dependency) (symbol-name (car dependency)))
                          (seq-remove (lambda (dependency)
                                        (apply #'package-installed-p dependency))
                                      dependencies)
                          ", ")))
      (package-refresh-contents)
      (dolist (dependency dependencies)
        (unless (apply #'package-installed-p dependency)
          (package-install (car dependency)))))))

(defun seml-build-lint ()
  "Run package-lint and checkdoc on seml-mode."
  (require 'package-lint)
  (let ((package-lint-main-file "seml-mode.el"))
    (with-current-buffer (find-file-noselect package-lint-main-file)
      (let* ((package-diagnostics (package-lint-buffer))
             (checkdoc-diagnostic-buffer " *seml-checkdoc*")
             (checkdoc-generate-compile-warnings-flag t))
        (checkdoc-current-buffer t)
        (let ((doc-diagnostics
               (with-current-buffer checkdoc-diagnostic-buffer
                 (count-matches "^.+:[0-9]+:" (point-min) (point-max)))))
          (dolist (diagnostic package-diagnostics)
            (princ (format "%S\n" diagnostic)))
          (unless (zerop doc-diagnostics)
            (princ (with-current-buffer checkdoc-diagnostic-buffer
                     (buffer-string))))
          (when (or package-diagnostics (> doc-diagnostics 0))
            (kill-emacs 1)))))))

;;; build.el ends here
