;;; seml-mode.el --- Edit S-expression markup  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: lisp html
;; Version: 1.7.0
;; URL: https://github.com/conao3/seml-mode.el
;; Package-Requires: ((emacs "27.1") (impatient-mode "1.1") (htmlize "1.59") (web-mode "17.3.20"))

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Below 2 files represent the same structure.
;; I call the S expression representation of the markup language
;; (especially with HTML) SEML and this package provides
;; the major mode and utility for that file.

;; SEML is *short* and *easy to understand* for Lisp hacker.

;; #+begin_src seml
;;   '(html ((lang . "en"))
;;     (head nil
;;       (meta ((charset . "utf-8")))
;;       (title nil "sample page")
;;       (link ((rel . "stylesheet") (href . "sample1.css"))))
;;     (body nil
;;       (h1 nil "sample")
;;       (p nil "text sample")))
;; #+end_src

;; #+begin_src html
;;   <!DOCTYPE html>
;;   <html lang="en">
;;     <head>
;;       <meta charset="utf-8"/>
;;       <title>sample page</title>
;;       <link rel="stylesheet" href="sample1.css"/>
;;     </head>
;;     <body>
;;       <h1>sample</h1>
;;       <p>
;;         text sample
;;       </p>
;;     </body>
;;   </html>
;; #+end_src

;; More information at [[https://github.com/conao3/seml-mode.el][github]]

;; Sample configuration with [[https://github.com/conao3/leaf.el][leaf.el]]

;;   (leaf seml-mode :ensure t)


;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'url-util)
(require 'elisp-mode)                  ; seml-mode is a derivative of elisp-mode
(require 'htmlize)                     ; Embed code with each fontlock
(require 'web-mode)                    ; well-indent html by web-mode
(require 'impatient-mode)              ; live-refresh feature

(defgroup seml nil
  "Major mode for editing SEML (S-Expression Markup Language) file."
  :group 'lisp
  :prefix "seml-")

(defcustom seml-import-dir (locate-user-emacs-file "seml")
  "`seml-import' search directory."
  :type 'string
  :group 'seml)

(defconst seml-mode-syntax-table lisp-mode-syntax-table
  "Syntax table of seml.")

(defconst seml-mode-keywords
  '(html
    head title base link meta style
    script noscript
    body section nav article aside hgroup header footer address
    h1 h2 h3 h4 h5 h6
    p hr pre blockquote backquote ol ul li
    dl dt dd figure figcaption div main
    a em strong small s cite q dfn addr time code var
    samp kbd sub sup i b mark ruby rt rp bdo rpbdo span br wbr
    ins del
    img iframe embed object param
    video audio source canvas map area
    table caption colgroup col tbody thead tfoot tr td th
    form fieldset legend label input button select
    datalist optgroup option textarea keygen output progress meter
    details summary command menu dialog template slot search track picture

    ;; libxml-parse keywords
    comment top))

(defconst seml-mode-keywords-regexp
  (regexp-opt (mapcar #'symbol-name seml-mode-keywords) 'symbols)
  "Regexp matching a complete SEML tag symbol.")

(defconst seml-html-single-tags
  '(area base br col embed hr img input link meta param source track wbr)
  "HTML tags that have no end tag.")


;;; functions

(defsubst seml-pairp (var)
  "Return t if VAR is pair."
  (and (listp var) (atom (cdr var))))

(defmacro with-seml-elisp (&rest body)
  "Provide environment of eval BODY in seml.  Use ,@(with-seml-elisp (sexp))."
  (declare (indent 0) (debug t))
  `(progn ,@body nil))

(require 'lisp-mode)                     ; define seml indent function from lisp's
(defvar calculate-lisp-indent-last-sexp) ; lisp-mode: L888
(defun seml-indent-function (indent-point state)
  "Indent calculation function for seml.
at INDENT-POINT on STATE.  see original function `lisp-indent-function'."
  (let ((normal-indent (current-column)))
    (goto-char (1+ (elt state 1)))
    (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t)
    (if (and (elt state 2)
             (not (looking-at "\\sw\\|\\s_")))
        ;; car of form doesn't seem to be a symbol
        (progn
          (if (not (> (save-excursion (forward-line 1) (point))
                      calculate-lisp-indent-last-sexp))
              (progn (goto-char calculate-lisp-indent-last-sexp)
                     (beginning-of-line)
                     (parse-partial-sexp (point)
                                         calculate-lisp-indent-last-sexp 0 t)))
          ;; Indent under the list or under the first sexp on the same
          ;; line as calculate-lisp-indent-last-sexp.  Note that first
          ;; thing on that line has to be complete sexp since we are
          ;; inside the innermost containing sexp.
          (backward-prefix-chars)
          (current-column))
      (let ((function (buffer-substring (point)
                                        (progn (forward-sexp 1) (point))))
            method)
        (setq method (or (function-get (intern-soft function)
                                       'lisp-indent-function)
                         (get (intern-soft function) 'lisp-indent-hook)))
        (cond ((or (eq method 'defun)
                   (and (null method)
                        (> (length function) 3)
                        (string-match "\\`def" function)))
               (lisp-indent-defform state indent-point))
              ((memq (intern-soft function) seml-mode-keywords)
               (lisp-indent-specform 1 state
                                     indent-point normal-indent))
              ((integerp method)
               (lisp-indent-specform method state
                                     indent-point normal-indent))
              (method
               (funcall method indent-point state)))))))

;;;###autoload
(defun seml-to-string (sexp)
  "Return formated string from seml SEXP."
  (with-temp-buffer
    (insert (prin1-to-string sexp))
    (goto-char (point-min))
    (save-excursion
      (condition-case nil
          (while (not (eobp))
            (if (equal (following-char) ?\")
                (forward-sexp)
              (forward-char)
              (forward-sexp)
              (forward-sexp))
            (skip-chars-forward ") ")
            (delete-horizontal-space t)
            (insert "\n"))
        (scan-error nil)))
    (seml-mode)
    (indent-sexp)
    (buffer-substring-no-properties (point-min) (point-max))))

;;;###autoload
(defun seml-pp (sexp &optional stream return-p)
  "Output pretty-printed representation of seml SEXP.
Output to STREAM, or value of `standard-output'
When RETURN-P is non-nil, return `pp' string.

This function is seml version of `pp'."
  (let ((ppstr (seml-to-string sexp)))
    (princ ppstr (or stream standard-output))
    (if return-p ppstr nil)))

;;;###autoload
(defun seml-xpath (xpath sexp &optional without-top)
  "Get element at XPATH like specification from seml SEXP.
When WITHOUT-TOP is nonnil, return SEML sexp without top tag.
XPATH is a list of tag symbols, such as (top html body pre)."
  (declare (indent 1))
  (let ((fn) (result) (current))
    (setq fn (lambda (dom)
               (cond
                ((and (listp dom) (not (seml-pairp dom))
                      (eq (car xpath) (car dom)))
                 (setq current (pop xpath))
                 (if xpath
                     (mapc fn dom)
                   (push (if without-top (cddr dom) dom) result)
                   (push current xpath)))
                ((and (listp dom) (not (seml-pairp dom)))
                 (mapc fn dom))
                (t nil))))
    (mapc fn `(,sexp))
    (nreverse result)))

;;;###autoload
(defun seml-xpath-single (xpath sexp &optional without-top)
  "Get one element at XPATH like specifiction from seml SEXP.
Supported XPATH more information, see `seml-xpath'.

When WITHOUT-TOP is non-nil, remove root tag."
  (declare (indent 1))
  (car (seml-xpath xpath sexp without-top)))

;;;###autoload
(defun seml-xpath-without-top (xpath sexp)
  "Call `seml-xpath' with without-top option (and call with XPATH SEXP)."
  (declare (indent 1))
  (seml-xpath xpath sexp t))

;;;###autoload
(defun seml-xpath-single-without-top (xpath sexp)
  "Call `seml-xpath-single' with without-top option (and call with XPATH SEXP)."
  (declare (indent 1))
  (seml-xpath-single xpath sexp t))

;;;###autoload
(defun seml-htmlize (majormode codestr &optional noindentp formatfn)
  "Return seml sexp formated CODESTR by Emacs fontlock on MAJORMODE.
optional:
  - NOINDENTP is non-nil, do not indent the entire buffer.
  - FORMATFN is function, executed before indent."
  (let ((source-buf (generate-new-buffer " *seml*"))
        (htmlize-buf) (result))
    (unwind-protect
        (progn
          (with-current-buffer source-buf
            (insert codestr)
            (funcall majormode)
            (when formatfn
              (funcall formatfn))
            (unless noindentp
              (condition-case nil
                  (indent-region (point-min) (point-max))
                (scan-error nil)))
            (font-lock-ensure))
          (setq htmlize-buf (htmlize-buffer source-buf))
          (setq result (seml-encode-buffer-from-html htmlize-buf)))
      (kill-buffer source-buf)
      (when htmlize-buf
        (kill-buffer htmlize-buf)))
    (car (seml-xpath '(pre) result))))

;;;###autoload
(defun seml-import (path)
  "Import external seml file at `seml-import-dir'/PATH."
  (eval
   (with-temp-buffer
     (insert-file-contents (expand-file-name path seml-import-dir))
     (read (current-buffer)))))

;;;###autoload
(defun seml-expand-url (path baseurl)
  "Return expanded url base at BASEURL to PATH."
  (expand-file-name path baseurl))


;;; encode

(defun seml--inline-element-p (node)
  "Return non-nil if NODE is an inline HTML element."
  (and (consp node)
       (symbolp (car node))
       (or (memq (car node)
                 '(a abbr area audio b bdi bdo br button canvas cite code data
                   datalist del dfn em embed i iframe img input ins kbd label
                   map mark math meter noscript object output picture progress
                   q rp rt ruby s samp select slot small span strong sub sup svg
                   textarea time u var video wbr))
           (string-match-p "-" (symbol-name (car node))))))

;;;###autoload
(defun seml-encode-region-from-html (start end)
  "Return SEML sexp encoded from region from START to END."
  (interactive "r")
  (cl-labels
      ((convert (node preserve-whitespace)
         (let* ((tag (car node))
                (children (cddr node))
                (preserve-whitespace
                 (or preserve-whitespace (memq tag '(pre textarea))))
                (keep-text (or preserve-whitespace
                               (seq-some #'seml--inline-element-p children))))
           `(,tag ,(cadr node)
                  ,@(cl-loop for child in children
                             if (consp child)
                             collect (convert child preserve-whitespace)
                             else when (or keep-text (not (stringp child))
                                           (string-match-p "[[:graph:]]" child))
                             collect child)))))
    (let ((dom (libxml-parse-html-region start end)))
      (when dom
        (convert dom nil)))))

;;;###autoload
(defun seml-encode-string-from-html (str)
  "Return SEML sexp encoded from HTML STR."
  (with-temp-buffer
    (insert str)
    (seml-encode-region-from-html (point-min) (point-max))))

;;;###autoload
(defun seml-encode-buffer-from-html (&optional buf)
  "Return SEML sexp encoded from HTML BUF.
If omit BUF, use `current-buffer'."
  (with-current-buffer (or buf (current-buffer))
    (seml-encode-region-from-html (point-min) (point-max))))

;;;###autoload
(defun seml-encode-file-from-html (filepath)
  "Return SEML sexp encoded from html file located in FILEPATH."
  (with-temp-buffer
    (insert-file-contents filepath)
    (seml-encode-buffer-from-html)))


;;; decode

;;;###autoload
(defun seml-encode-region-from-seml (start end &optional doctype)
  "Return HTML string from buffer region at START to END.
If gives DOCTYPE, concat DOCTYPE at head."
  (let ((seml-import-dir (if buffer-file-name
                             (file-name-directory buffer-file-name)
                           seml-import-dir)))
    (seml-encode-string-from-seml
     (buffer-substring-no-properties start end) doctype)))

(defun seml--escape-html (text &optional attribute)
  "Escape HTML in TEXT, including quotes when ATTRIBUTE is non-nil."
  (replace-regexp-in-string
   (if attribute "[&<>\"]" "[&<>]")
   (lambda (character)
     (cdr (assoc character '(("&" . "&amp;") ("<" . "&lt;")
                             (">" . "&gt;") ("\"" . "&quot;")))))
   text t t))

;;;###autoload
(defun seml-encode-sexp-from-seml (sexp &optional doctype)
  "Return HTML decoded from seml SEXP.
If gives DOCTYPE, concat DOCTYPE at head."
  (cl-labels
      ((attribute (pair)
         (when pair
           (format " %s=\"%s\"" (car pair)
                   (seml--escape-html (format "%s" (cdr pair)) t))))
       (expand-attribute (value)
         (if (not (stringp value))
             (list value)
           (let ((parts (split-string value "\\.")) id)
             (when (string-prefix-p "#" (car parts))
               (setq id (substring (pop parts) 1)))
             (when (equal (car parts) "")
               (pop parts))
             (append (when id (list (cons 'id id)))
                     (when parts
                       (list (cons 'class (mapconcat #'identity parts " "))))))))
       (render (node preserve-whitespace raw-text)
         (if (atom node)
             (if (and (stringp node) (not raw-text))
                 (seml--escape-html node)
               node)
           (let* ((tag (car node))
                  (attrs (cadr node))
                  (children (cddr node))
                  (inline-children
                   (seq-some #'seml--inline-element-p children))
                  (open (format "<%s%s>" tag
                                (mapconcat #'attribute
                                           (mapcan #'expand-attribute attrs) ""))))
             (cond
              ((eq tag 'top)
               (mapconcat (lambda (child) (render child nil nil))
                          children (if inline-children "" "\n")))
              ((eq tag 'comment)
               (format "<!--%s-->" (mapconcat #'identity children "\n")))
              ((memq tag seml-html-single-tags) open)
              (t
               (let* ((raw-text (memq tag '(script style)))
                      (preserve-whitespace (or preserve-whitespace raw-text
                                               (memq tag '(pre textarea))))
                      (multiline (and (cdr children)
                                      (not preserve-whitespace)
                                      (not inline-children)
                                      (not (seq-some #'stringp children))))
                      (separator (if multiline "\n" ""))
                      (content
                       (concat (mapconcat (lambda (child)
                                            (render child preserve-whitespace raw-text))
                                          children separator)
                               separator (format "</%s>" tag))))
                 (concat open separator
                         (if (eq tag 'textarea)
                             (propertize content 'seml--textarea t)
                           content)))))))))
    (with-temp-buffer
      (when doctype (insert doctype "\n"))
      (insert (render sexp nil nil))
      (web-mode)
      (let ((web-mode-markup-indent-offset 2)
            (indent-html-line indent-line-function))
        (let ((indent-line-function
               (lambda ()
                 (unless (get-text-property (line-beginning-position)
                                            'seml--textarea)
                   (funcall indent-html-line)))))
          (indent-region (point-min) (point-max))))
      (buffer-substring-no-properties (point-min) (point-max)))))

;;;###autoload
(defun seml-encode-string-from-seml (str &optional doctype)
  "Return HTML string decode from seml STR.
If gives DOCTYPE, concat DOCTYPE at head."
  (seml-encode-sexp-from-seml (eval (read str)) doctype))

;;;###autoload
(defun seml-encode-buffer-from-seml (&optional buf doctype)
  "Return HTML string decode from BUF.
If gives DOCTYPE, concat DOCTYPE at head."
  (with-current-buffer (or buf (current-buffer))
    (seml-encode-region-from-seml (point-min) (point-max) doctype)))

;;;###autoload
(defun seml-encode-file-from-seml (filepath &optional doctype)
  "Return HTML string decoded from seml file located in FILEPATH.
If gives DOCTYPE, concat DOCTYPE at head."
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name filepath))
    (insert-file-contents buffer-file-name)
    (seml-encode-buffer-from-seml nil doctype)))


;;; replace

;;;###autoload
(defun seml-replace-region-from-html (beg end)
  "Replace the HTML between BEG and END with a SEML expression."
  (interactive "r")
  (let ((content (seml-to-string (seml-encode-region-from-html beg end))))
    (atomic-change-group
      (delete-region beg end)
      (goto-char beg)
      (insert "'" content))))

;;;###autoload
(defun seml-replace-region-from-seml (beg end)
  "Replace the SEML expression between BEG and END with HTML."
  (interactive "r")
  (let ((content (seml-encode-region-from-seml beg end "<!DOCTYPE html>")))
    (atomic-change-group
      (delete-region beg end)
      (goto-char beg)
      (insert content))))


;;; Httpd integration

(defvar seml--preview-count 0)
(defvar seml--preview-server nil)

(defun seml--preview-acquire ()
  "Start the preview server and register a user."
  (unless (process-live-p (get-process "httpd"))
    (httpd-start)
    (setq seml--preview-server (get-process "httpd")))
  (cl-incf seml--preview-count))

(defun seml--preview-release ()
  "Unregister a user and stop the preview server when unused."
  (cl-decf seml--preview-count)
  (when (zerop seml--preview-count)
    (when (and seml--preview-server
               (eq seml--preview-server (get-process "httpd")))
      (httpd-stop))
    (setq seml--preview-server nil)))

(defvar-local seml--httpd-servlet nil)

(defun seml--httpd-disable ()
  "Remove the servlet for the current buffer."
  (when seml--httpd-servlet
    (fmakunbound seml--httpd-servlet)
    (setq seml--httpd-servlet nil)
    (remove-hook 'kill-buffer-hook #'seml--httpd-disable t)
    (remove-hook 'change-major-mode-hook #'seml--httpd-disable t)
    (seml--preview-release)))

(define-minor-mode seml-httpd-serve-mode
  "Serve rendered SEML over HTTP using `simple-httpd'."
  :group 'seml
  :lighter " seml-httpd"
  (if seml-httpd-serve-mode
      (unless seml--httpd-servlet
        (condition-case err
            (let* ((buffer (current-buffer))
                   (path (if (equal (buffer-name) "index.seml")
                             "seml-mode"
                           (concat "seml-mode/" (buffer-name))))
                   (servlet (intern (concat "httpd/" path))))
              (when (fboundp servlet)
                (user-error "Preview already registered for %s" path))
              (seml--preview-acquire)
              (fset servlet
                    (lambda (proc &rest _request)
                      (with-temp-buffer
                        (insert (seml-encode-buffer-from-seml buffer))
                        (httpd-send-header proc "text/html; charset=utf-8" 200))))
              (setq seml--httpd-servlet servlet)
              (add-hook 'kill-buffer-hook #'seml--httpd-disable nil t)
              (add-hook 'change-major-mode-hook #'seml--httpd-disable nil t)
              (message "Serving http://localhost:%s/%s" httpd-port
                       (url-encode-url path)))
          (error
           (setq seml-httpd-serve-mode nil)
           (signal (car err) (cdr err)))))
    (seml--httpd-disable)))


;;; Impatient-mode integration

(defvar-local seml-impatient-before-enabled nil)
(defvar-local seml-impatient-before-user-filter nil)
(defvar-local seml--impatient-active nil)

(defun seml--impatient-render (buffer)
  "Print HTML rendered from BUFFER for `impatient-mode'."
  (princ
   (condition-case err
       (seml-encode-buffer-from-seml buffer)
     (error
      (seml-encode-sexp-from-seml
       `(html nil
              (body nil
                    (h1 nil ,(format "Parse error: %s" (error-message-string err)))
                    (pre nil ,(with-output-to-string (backtrace))))))))))

(defun seml--impatient-disable ()
  "Restore `impatient-mode' settings for the current buffer."
  (when seml--impatient-active
    (setq seml--impatient-active nil)
    (remove-hook 'kill-buffer-hook #'seml--impatient-disable t)
    (remove-hook 'change-major-mode-hook #'seml--impatient-disable t)
    (unless seml-impatient-before-enabled
      (impatient-mode -1))
    (setq-local imp-user-filter seml-impatient-before-user-filter)
    (seml--preview-release)))

(define-minor-mode seml-impatient-mode
  "Serve rendered SEML live over HTTP using `impatient-mode'."
  :group 'seml
  :lighter " seml-imp"
  (if seml-impatient-mode
      (unless seml--impatient-active
        (condition-case err
            (seml--preview-acquire)
          (error
           (setq seml-impatient-mode nil)
           (signal (car err) (cdr err))))
        (setq seml-impatient-before-enabled impatient-mode
              seml-impatient-before-user-filter imp-user-filter
              seml--impatient-active t)
        (unless impatient-mode
          (impatient-mode 1))
        (setq-local imp-user-filter #'seml--impatient-render)
        (add-hook 'kill-buffer-hook #'seml--impatient-disable nil t)
        (add-hook 'change-major-mode-hook #'seml--impatient-disable nil t)
        (message "Serving http://localhost:%s/imp/live/%s/" httpd-port
                 (url-hexify-string (buffer-name))))
    (seml--impatient-disable)))


;;; Main

;;;###autoload
(define-derived-mode seml-mode emacs-lisp-mode "SEML"
  "Major mode for editing SEML (S-Expression Markup Language) file."

  (set-syntax-table seml-mode-syntax-table)

  (set (make-local-variable 'lisp-indent-function) #'seml-indent-function))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.seml\\'" . seml-mode))
;;;###autoload
(add-to-list 'interpreter-mode-alist '("seml" . seml-mode))

(font-lock-add-keywords
 'seml-mode
 `((,(concat "([[:blank:]]*\\(" seml-mode-keywords-regexp "\\)")
    (1 font-lock-keyword-face))))

(provide 'seml-mode)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; seml-mode.el ends here
