;;; seml-mode.el --- Edit S-expression markup  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: lisp html
;; Version: 1.7.0
;; URL: https://github.com/conao3/seml-mode.el
;; Package-Requires: ((emacs "27.1"))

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
(declare-function htmlize-buffer "ext:htmlize" (&optional buffer interactive))
(declare-function httpd-start "ext:simple-httpd" ())
(declare-function httpd-stop "ext:simple-httpd" ())
(declare-function httpd-send-header "ext:simple-httpd" (proc mime status &rest header-keys))
(declare-function impatient-mode "ext:impatient-mode" (&optional arg))

(defvar httpd-port)
(defvar impatient-mode)
(defvar imp-user-filter)

(defgroup seml nil
  "Major mode for editing SEML (S-Expression Markup Language) file."
  :group 'lisp
  :prefix "seml-")

(defcustom seml-import-dir (locate-user-emacs-file "seml")
  "`seml-import' search directory."
  :type 'string
  :group 'seml)

(defcustom seml-html-preserve-whitespace nil
  "Whether conversion preserves whitespace between block elements.
When non-nil, keep it on import and do not add indentation on output.
Text within mixed content and whitespace-sensitive elements is always kept."
  :type 'boolean
  :group 'seml)

(defconst seml-mode-syntax-table emacs-lisp-mode-syntax-table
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

(defconst seml--raw-text-tags '(script style)
  "HTML elements whose text is emitted without escaping.")

(defconst seml--whitespace-sensitive-tags
  (append seml--raw-text-tags '(pre textarea title))
  "HTML elements whose text should not be reformatted.")

;; Prefer keeping whitespace in unfamiliar elements, including custom tags.
(defconst seml--layout-tags
  '(address article aside base blockquote body caption col colgroup dd details
    dialog div dl dt fieldset figcaption figure footer form h1 h2 h3 h4 h5 h6
    head header hgroup hr html legend li link main menu meta nav ol option
    optgroup p param pre script search section source style summary table tbody
    td tfoot th thead title tr track ul)
  "HTML elements eligible for automatic structural indentation.")

(defun seml--require-optional (feature)
  "Load optional FEATURE or signal an error with installation guidance."
  (unless (require feature nil t)
    (user-error "Install the %s package to use this SEML feature" feature)))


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
    (insert (let ((print-length nil)
                  (print-level nil))
              (prin1-to-string sexp)))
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
  (let ((result))
    (cl-labels
        ((walk (dom path)
           (when (and (listp dom) (not (seml-pairp dom)))
             (let* ((match (eq (car path) (car dom)))
                    (rest (if match (cdr path) path)))
               (if (and match (null rest))
                   (push (if without-top (cddr dom) dom) result)
                 (dolist (child dom)
                   (walk child rest)))))))
      (walk sexp xpath))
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
  (seml--require-optional 'htmlize)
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

(defun seml--html-tag (tag)
  "Return the symbol for a known HTML TAG, ignoring case."
  (intern-soft (downcase (format "%s" tag))))

(defun seml--layout-node-p (node)
  "Return non-nil if NODE permits whitespace for structural indentation."
  (and (consp node)
       (or (eq (car node) 'comment)
           (memq (seml--html-tag (car node)) seml--layout-tags))))

(defun seml--html-space-p (node)
  "Return non-nil if NODE is a string containing only HTML whitespace."
  ;; In particular, a non-breaking or ideographic space is text.
  (and (stringp node)
       (string-match-p "\\`[ \t\n\r\f]*\\'" node)))

;;;###autoload
(defun seml-encode-region-from-html (start end)
  "Return a SEML expression for the HTML between START and END."
  (interactive "r")
  (unless (fboundp 'libxml-parse-html-region)
    (user-error "HTML import requires Emacs built with libxml support"))
  (cl-labels
      ((convert (node preserve-whitespace)
         (let* ((tag (car node))
                (children (cddr node))
                (preserve-whitespace
                 (or preserve-whitespace
                     (memq tag seml--whitespace-sensitive-tags)))
                (strip-indent
                 (and (not preserve-whitespace)
                      (seq-some (lambda (child)
                                  (and (seml--layout-node-p child)
                                       (not (eq (car child) 'comment))))
                                children)
                      (seq-every-p (lambda (child)
                                     (or (seml--layout-node-p child)
                                         (seml--html-space-p child)))
                                   children))))
           (cons tag
                 (cons (cadr node)
                       (cl-loop for child in children
                                unless (and strip-indent (seml--html-space-p child))
                                collect (if (consp child)
                                            (convert child preserve-whitespace)
                                          child)))))))
    (let ((dom (libxml-parse-html-region start end)))
      (when dom
        (convert dom seml-html-preserve-whitespace)))))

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

(defun seml--render-attributes (attrs)
  "Insert the SEML attribute list ATTRS as HTML.
Merge all class values into one attribute when a shorthand gives a class."
  (let ((pairs) (merge))
    (dolist (attribute attrs)
      (cond
       ((null attribute))
       ((consp attribute) (push attribute pairs))
       ((stringp attribute)
        (let ((parts (split-string attribute "\\." t)))
          (when (and (string-prefix-p "#" attribute) parts)
            (push (cons 'id (substring (pop parts) 1)) pairs))
          (when parts
            (setq merge t)
            (push (cons 'class (mapconcat #'identity parts " ")) pairs))))
       (t (error "Invalid SEML attribute: %S" attribute))))
    (setq pairs (nreverse pairs))
    (when merge
      (let* ((class-p (lambda (pair)
                        (equal (downcase (format "%s" (car pair))) "class")))
             (classes (seq-filter class-p pairs)))
        (when (cdr classes)
          (setq pairs
                (cl-loop for pair in pairs
                         if (eq pair (car classes))
                         collect (cons (car pair)
                                       (mapconcat (lambda (class)
                                                    (format "%s" (cdr class)))
                                                  classes " "))
                         else unless (funcall class-p pair)
                         collect pair)))))
    (dolist (pair pairs)
      (insert (format " %s=\"%s\"" (car pair)
                      (seml--escape-html (format "%s" (cdr pair)) t))))))

(defun seml--render-children (children depth separator preserve raw)
  "Render CHILDREN at DEPTH, joined by SEPARATOR.
If PRESERVE is non-nil, do not add indentation.  If RAW is
non-nil, do not escape text nodes."
  (when children
    (seml--render-node (car children) depth preserve raw)
    (dolist (child (cdr children))
      (insert separator)
      (seml--render-node child depth preserve raw))))

(defun seml--render-node (node depth preserve raw)
  "Render NODE at indentation DEPTH into the current buffer.
If PRESERVE is non-nil, do not add indentation.  If RAW is
non-nil, do not escape a text node."
  (cond
   ((null node))
   ((stringp node) (insert (if raw node (seml--escape-html node))))
   ((eq (car node) 'comment)
    (insert "<!--" (mapconcat #'identity (cddr node) "\n") "-->"))
   (t
    (let* ((tag (car node))
           (kind (seml--html-tag tag))
           (children (remq nil (cddr node)))
           (preserve (or preserve (memq kind seml--whitespace-sensitive-tags)))
           (layout (and (not preserve)
                        (seq-every-p #'seml--layout-node-p children))))
      (if (eq tag 'top)
          (seml--render-children children depth
                                 (if layout (concat "\n" (make-string depth ?\s)) "")
                                 preserve raw)
        (insert (format "<%s" tag))
        (seml--render-attributes (cadr node))
        (insert ">")
        (unless (memq kind seml-html-single-tags)
          (let ((raw (memq kind seml--raw-text-tags)))
            (if (and layout (cdr children))
                (let* ((child-depth (+ depth 2))
                       (separator (concat "\n" (make-string child-depth ?\s))))
                  (insert separator)
                  (seml--render-children children child-depth separator nil raw)
                  (insert "\n" (make-string depth ?\s)))
              (seml--render-children children depth "" preserve raw)))
          (insert (format "</%s>" tag))))))))

;;;###autoload
(defun seml-encode-sexp-from-seml (sexp &optional doctype)
  "Render SEML SEXP as HTML, optionally preceded by DOCTYPE.
Escape ordinary text and attribute values, but leave script, style
and comment text literal.  Do not reindent text or mixed content."
  (with-temp-buffer
    (when doctype (insert doctype "\n"))
    (seml--render-node sexp 0 seml-html-preserve-whitespace nil)
    (buffer-substring-no-properties (point-min) (point-max))))

;;;###autoload
(defun seml-encode-string-from-seml (str &optional doctype)
  "Render the first Lisp expression in SEML STR as HTML.
If DOCTYPE is non-nil, put it on its own line before the output.
This evaluates the expression; only use it with trusted input."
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
    ;; Killing a modified file-visiting buffer asks for confirmation.
    (set-buffer-modified-p nil)
    (seml-encode-buffer-from-seml nil doctype)))


;;; replace

;;;###autoload
(defun seml-replace-region-from-html (beg end)
  "Replace the HTML between BEG and END with a SEML expression."
  (interactive "r")
  (let ((content (seml-to-string
                  (or (seml-encode-region-from-html beg end)
                      (user-error "No HTML content in region")))))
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

(defvar-local seml--render-buffer nil
  "Buffer displaying the HTML rendered from the current SEML buffer.")

;;;###autoload
(defun seml-render-buffer (&optional doctype)
  "Render this SEML buffer to a separate, read-only HTML buffer.
With a prefix argument, prepend the HTML5 DOCTYPE.  Only render
trusted templates: this command evaluates Lisp.  Interactively,
display the output buffer; return it in any case."
  (interactive "P")
  (let ((html (seml-encode-buffer-from-seml
               nil (when doctype "<!DOCTYPE html>"))))
    (unless (buffer-live-p seml--render-buffer)
      (setq seml--render-buffer
            (generate-new-buffer (format "*SEML HTML: %s*" (buffer-name))))
      (with-current-buffer seml--render-buffer
        (html-mode)))
    (with-current-buffer seml--render-buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert html))
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (setq buffer-read-only t))
    (when (called-interactively-p 'any)
      (display-buffer seml--render-buffer))
    seml--render-buffer))


;;; Httpd integration

(defvar seml--preview-count 0)
(defvar seml--preview-server nil)

(defun seml--preview-acquire ()
  "Start the preview server and register a user."
  (seml--require-optional 'simple-httpd)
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
  "Serve rendered SEML over HTTP using `simple-httpd'.
Only enable this mode for trusted templates: rendering evaluates Lisp."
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
                       (url-hexify-string
                        path (cons ?/ url-unreserved-chars))))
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
  "Serve rendered SEML live over HTTP using `impatient-mode'.
Only enable this mode for trusted templates: rendering evaluates Lisp."
  :group 'seml
  :lighter " seml-imp"
  (if seml-impatient-mode
      (unless seml--impatient-active
        (condition-case err
            (progn
              (seml--require-optional 'impatient-mode)
              (seml--preview-acquire))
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
