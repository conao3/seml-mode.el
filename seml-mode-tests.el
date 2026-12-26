;;; seml-mode-tests.el --- Test definition for seml-mode  -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/seml-mode.el

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definition for seml-mode.


;;; Code:

(load "cort-test")
(require 'seml-mode)
(require 'ert)
(require 'impatient-mode)

(defmacro seml-expansion (given expect)
  `(:equal ,given ,expect))

(defmacro seml-str-expansion (given expect)
  `(:string= ,given ,(eval expect)))

(defvar seml-sample-str1 "
<!DOCTYPE html>
<html lang=\"en\">
  <head>
    <meta charset=\"utf-8\">
    <title>sample page</title>
    <link rel=\"stylesheet\" href=\"sample1.css\">
  </head>
  <body>
    <h1>sample</h1>
    <p>text sample</p>
  </body>
</html>")


(defvar seml-sample-str1-decode
  "<!DOCTYPE html>
<html lang=\"en\">
  <head>
    <meta charset=\"utf-8\">
    <title>sample page</title>
    <link rel=\"stylesheet\" href=\"sample1.css\">
  </head>
  <body>
    <h1>sample</h1>
    <p>text sample</p>
  </body>
</html>")

(defvar seml-sample-sexp1
  '(html ((lang . "en"))
         (head nil
               (meta ((charset . "utf-8")))
               (title nil "sample page")
               (link ((rel . "stylesheet") (href . "sample1.css"))))
         (body nil
               (h1 nil "sample")
               (p nil "text sample"))))

(defvar seml-sample-dir
  (expand-file-name "sample/"
                    (file-name-directory
                     (or load-file-name (buffer-file-name)))))


;;; test definition

;;; encode html
(cort-deftest seml-test:/simple-encode-region
  (seml-expansion
   (with-temp-buffer
     (insert seml-sample-str1)
     (seml-encode-region-from-html (point-min) (point-max)))
   seml-sample-sexp1))

(cort-deftest seml-test:/simple-encode
  (seml-expansion
   (seml-encode-string-from-html seml-sample-str1)
   seml-sample-sexp1))

(cort-deftest seml-test:/simple-encode-buffer
  (seml-expansion
   (let ((buf (get-buffer-create (format "*seml-%s*" (gensym)))))
     (with-current-buffer buf
       (insert seml-sample-str1))
     (seml-encode-buffer-from-html buf))
   seml-sample-sexp1))

(cort-deftest seml-test:/simple-encode-current-buffer
  (seml-expansion
   (let ((buf (get-buffer-create (format "*seml-%s*" (gensym)))))
     (with-current-buffer buf
       (insert seml-sample-str1)
       (seml-encode-buffer-from-html)))
   seml-sample-sexp1))

(cort-deftest seml-test:/simple-encode-file
  (seml-expansion
   (seml-encode-file-from-html
    (expand-file-name "test-1.html" seml-sample-dir))
   seml-sample-sexp1))

;;; decode seml
(cort-deftest seml-test:/simple-decode-region
  (seml-str-expansion
   (let ((buf (get-buffer-create (format "*seml-%s*" (gensym)))))
     (with-current-buffer buf
       (insert (prin1-to-string `',seml-sample-sexp1))
       (seml-encode-region-from-seml (point-min) (point-max) "<!DOCTYPE html>")))
   seml-sample-str1-decode))

(cort-deftest seml-test:/simple-decode-sexp
  (seml-str-expansion
   (seml-encode-sexp-from-seml seml-sample-sexp1 "<!DOCTYPE html>")
   seml-sample-str1-decode))

(cort-deftest seml-test:/simple-decode-string
  (seml-str-expansion
   (seml-encode-string-from-seml
    (prin1-to-string `',seml-sample-sexp1) "<!DOCTYPE html>")
   seml-sample-str1-decode))

(cort-deftest seml-test:/simple-decode-current-buffer
  (seml-str-expansion
   (let ((buf (get-buffer-create (format "*seml-%s*" (gensym)))))
     (with-current-buffer buf
       (insert (prin1-to-string `',seml-sample-sexp1))
       (seml-encode-buffer-from-seml nil "<!DOCTYPE html>")))
     seml-sample-str1-decode))

(cort-deftest seml-test:/simple-decode-file
  (seml-str-expansion
   (seml-encode-file-from-seml
    (expand-file-name "test-1.seml" seml-sample-dir) "<!DOCTYPE html>")
   seml-sample-str1-decode))

(cort-deftest seml-test:/simple-comment
  (seml-str-expansion
   (seml-encode-sexp-from-seml '(comment nil " Created by htmlize-1.55 in css mode. "))
   "<!-- Created by htmlize-1.55 in css mode. -->"))

(cort-deftest seml-test:/simple-top
  (seml-str-expansion
   (seml-encode-sexp-from-seml '(top nil
                                     (comment nil " Created by htmlize-1.55 in css mode. ")
                                     (comment nil " Created by htmlize-1.55 in css mode. ")))
   "<!-- Created by htmlize-1.55 in css mode. -->
<!-- Created by htmlize-1.55 in css mode. -->"))

;;; other functions
(cort-deftest seml-test:/simple-format
  (seml-str-expansion
   (seml-to-string
    '(html ((lang . "en"))
           (head nil
                 (meta ((charset . "utf-8")))
                 (title nil
                        "sample page")
                 (link ((rel . "stylesheet") (href . "sample1.css"))))
           (body nil
                 (h1 nil
                     "sample")
                 (p nil
                    "sample"
                    "text sample"))))
   "(html ((lang . \"en\"))
  (head nil
    (meta ((charset . \"utf-8\")))
    (title nil
      \"sample page\")
    (link ((rel . \"stylesheet\") (href . \"sample1.css\"))))
  (body nil
    (h1 nil
      \"sample\")
    (p nil
      \"sample\"
      \"text sample\")))
"))

(cort-deftest seml-test:/simple-pre
  (seml-str-expansion
   (seml-encode-sexp-from-seml
    '(pre nil
          "\n("
          (span ((class . "keyword")) "leaf")
          " real-auto-save\n  "
          (span ((class . "builtin")) ":ensure")
          " t\n  "
          (span ((class . "builtin")) ":custom")
          " ((real-auto-save-interval . 0.3))\n  "
          (span ((class . "builtin")) ":commands")
          " real-auto-save-mode\n  "
          (span ((class . "builtin")) ":hook")
          " (find-file-hook . real-auto-save-mode))\n"))
   "<pre>
(<span class=\"keyword\">leaf</span> real-auto-save
  <span class=\"builtin\">:ensure</span> t
  <span class=\"builtin\">:custom</span> ((real-auto-save-interval . 0.3))
  <span class=\"builtin\">:commands</span> real-auto-save-mode
  <span class=\"builtin\">:hook</span> (find-file-hook . real-auto-save-mode))
</pre>"))

(cort-deftest seml-test:/simple-xpath
  (:equal
   (seml-xpath '(html head link)
               '(html ((lang . "en"))
                      (head nil
                            (meta ((charset . "utf-8")))
                            (title nil
                                   "sample page")
                            (link ((rel . "stylesheet") (href . "sample1.css")))
                            (link ((rel . "stylesheet") (href . "sample2.css"))))
                      (body nil
                            (h1 nil
                                "sample")
                            (p nil
                               "sample"
                               "text sample"))))
   '((link
      ((rel . "stylesheet")
       (href . "sample1.css")))
     (link
      ((rel . "stylesheet")
       (href . "sample2.css"))))))

(cort-deftest seml-test:/simple-xpath-without-top
  (:equal
   (seml-xpath '(html body h2)
     '(html ((lang . "en"))
            (head nil
                  (meta ((charset . "utf-8")))
                  (title nil
                         "sample page")
                  (link ((rel . "stylesheet") (href . "sample1.css")))
                  (link ((rel . "stylesheet") (href . "sample2.css"))))
            (body nil
                  (h2 nil "sample-1")
                  (h2 nil "sample-2")
                  (h2 nil "sample-3")
                  (p nil
                     "sample"
                     "text sample")))
     t)
   '(("sample-1")
     ("sample-2")
     ("sample-3"))))

(cort-deftest seml-test:/simple-xpath-without-top
  (:equal
   (seml-xpath-without-top '(html body h2)
     '(html ((lang . "en"))
            (head nil
                  (meta ((charset . "utf-8")))
                  (title nil
                         "sample page")
                  (link ((rel . "stylesheet") (href . "sample1.css")))
                  (link ((rel . "stylesheet") (href . "sample2.css"))))
            (body nil
                  (h2 nil "sample-1")
                  (h2 nil "sample-2")
                  (h2 nil "sample-3")
                  (p nil
                     "sample"
                     "text sample"))))
   '(("sample-1")
     ("sample-2")
     ("sample-3"))))

(cort-deftest seml-test:/simple-xpath-single
  (:equal
   (seml-xpath-single '(html body)
     '(html ((lang . "en"))
            (head nil
                  (meta ((charset . "utf-8")))
                  (title nil
                         "sample page")
                  (link ((rel . "stylesheet") (href . "sample1.css")))
                  (link ((rel . "stylesheet") (href . "sample2.css"))))
            (body nil
                  (h2 nil "sample-1")
                  (h2 nil "sample-2")
                  (h2 nil "sample-3")
                  (p nil
                     "sample"
                     "text sample"))))
   '(body nil
          (h2 nil "sample-1")
          (h2 nil "sample-2")
          (h2 nil "sample-3")
          (p nil
             "sample"
             "text sample"))))

(cort-deftest seml-mode:/simple-htmlize
  (:equal (seml-htmlize 'emacs-lisp-mode "(require 'seml)")
          '(pre nil "
("
                (span ((class . "keyword")) "require")" '"
                (span ((class . "constant")) "seml") ")")))

(cort-deftest seml-mode:/simple-with-elisp
  (:equal (with-seml-elisp
            emacs-version)
          nil))

(cort-deftest seml-mode:/simple-pre-do-not-reduce-space
  (:string= (seml-encode-sexp-from-seml
             (seml-htmlize
              'emacs-lisp-mode
              "(string :tag \"Sun\")"))
            "<pre>
(string <span class=\"builtin\">:tag</span> <span class=\"string\">\"Sun\"</span>)</pre>"))

(cort-deftest seml-mode:/simple-expand
  (:string= (seml-expand-url "mail" "/leaf-browser/group/applications")
            "/leaf-browser/group/applications/mail"))
(cort-deftest seml-mode:/simple-expand
  (:string= (seml-expand-url "mail" "/leaf-browser/group/applications/")
            "/leaf-browser/group/applications/mail"))
(cort-deftest seml-mode:/simple-expand
  (:string= (seml-expand-url "../mail" "/leaf-browser/group/applications/")
            "/leaf-browser/group/mail"))
(cort-deftest seml-mode:/simple-expand
  (:string= (seml-expand-url "../mail" "/leaf-browser/group/applications//")
            "/leaf-browser/group/mail"))

(cort-deftest seml-mode:/simple-format
  (:string= (seml-to-string
             (seml-htmlize
              'emacs-lisp-mode
              "(debug.seml footer.seml main.seml)"
              nil
              (lambda ()
                (save-excursion
                  (goto-char (point-min))
                  (forward-char)
                  (ignore-errors
                    (while t
                      (forward-sexp)
                      (insert "\n")))))))
            "(pre nil
  \"
(debug.seml
 footer.seml
 main.seml
 )\")
"))

(cort-deftest seml-mode:/simple-jade
  (:string= (seml-encode-sexp-from-seml '(h1 ("#header.class1.class2") "sample"))
            "<h1 id=\"header\" class=\"class1 class2\">sample</h1>"))

(cort-deftest seml-mode:/simple-jade2
  (:string= (seml-encode-sexp-from-seml '(h1 ("#header.class1") "sample"))
            "<h1 id=\"header\" class=\"class1\">sample</h1>"))

(cort-deftest seml-mode:/simple-jade3
  (:string= (seml-encode-sexp-from-seml '(h1 ("class1") "sample"))
            "<h1 class=\"class1\">sample</h1>"))

(cort-deftest seml-mode:/simple-ul
  (:string= (seml-encode-sexp-from-seml
             `(ul nil
                  ,@(mapcar (lambda (x)
                             `(li nil ,(format "item-%s" x)))
                           (number-sequence 1 5))))
            "<ul>
  <li>item-1</li>
  <li>item-2</li>
  <li>item-3</li>
  <li>item-4</li>
  <li>item-5</li>
</ul>"))

(cort-deftest seml-mode:simple-ignore-nil
  (:string= (seml-encode-sexp-from-seml '(h1 ("#d" nil (class . "class")) "s"))
           "<h1 id=\"d\" class=\"class\">s</h1>"))

(cort-deftest seml-mode:simple-ignore-beginning-dot
  (:string= (seml-encode-sexp-from-seml '(h1 (".class") "s"))
           "<h1 class=\"class\">s</h1>"))

(cort-deftest seml-mode:/shorthand-merges-class-pair
  (:string= (seml-encode-sexp-from-seml '(p ("#a.b" (class . "c")) "x"))
            "<p id=\"a\" class=\"b c\">x</p>"))

(cort-deftest seml-test:/xpath-stays-under-parent
  (:equal
   (seml-xpath '(ul li b) '(ul nil (li nil (b nil "1")) (b nil "2")))
   '((b nil "1"))))

(ert-deftest seml-mode-uses-emacs-lisp-syntax ()
  (with-temp-buffer
    (insert "(p nil (rx (| \"a\" \"b\")))")
    (seml-mode)
    (check-parens)))

(ert-deftest seml-to-string-ignores-print-limits ()
  (let* ((form '(ul nil (li nil "1") (li nil "2") (li nil "3")))
         (print-length 3)
         (print-level 1))
    (should (equal (read (seml-to-string form)) form))))

(ert-deftest seml-replace-region-keeps-html-without-content ()
  (with-temp-buffer
    (insert "<!-- x -->")
    (cl-letf (((symbol-function 'libxml-parse-html-region) #'ignore))
      (should-error (seml-replace-region-from-html (point-min) (point-max))
                    :type 'user-error))
    (should (equal (buffer-string) "<!-- x -->"))))

(ert-deftest seml-mode-repeat-setup ()
  (with-temp-buffer
    (setq buffer-file-name "sample.seml")
    (insert "'(body nil\n(p nil \"Hello\")\n"
            " (area-highlight nil)\n( option nil \"Blue\"))")
    (set-auto-mode)
    (should (eq major-mode 'seml-mode))
    (dotimes (_ 2)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string)
                     "'(body nil\n   (p nil \"Hello\")\n   (area-highlight nil)\n   ( option nil \"Blue\"))"))
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "body")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'font-lock-keyword-face))
      (search-forward "area-highlight")
      (should-not (get-text-property (match-beginning 0) 'face))
      (search-forward "option")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'font-lock-keyword-face))
      (seml-mode))))

(ert-deftest seml-encoding-html-content ()
  (let* ((source "<p title='&quot; &amp;'>See <em>this</em> &amp; &lt;x&gt;.</p>")
         (dom (seml-encode-string-from-html source))
         (html (seml-encode-sexp-from-seml dom)))
    (should (string-match-p
             (regexp-quote
              "<p title=\"&quot; &amp;\">See <em>this</em> &amp; &lt;x&gt;.</p>")
             html))
    (should (equal (seml-encode-string-from-html html) dom)))
  (should (equal (seml-encode-sexp-from-seml '(select nil
                                               (option ((value . "b")) "Blue")))
                 "<select><option value=\"b\">Blue</option></select>"))
  (should (equal (seml-encode-sexp-from-seml '(video nil
                                               (source ((src . "clip.mp4")))
                                               (track ((src . "subs.vtt")))))
                 "<video>\n  <source src=\"clip.mp4\">\n  <track src=\"subs.vtt\">\n</video>"))
  (should (string-match-p (regexp-quote "x < 3 && x > 0")
                          (seml-encode-sexp-from-seml
                           '(script nil "let ok = x < 3 && x > 0;")))))

(ert-deftest seml-html-inline-whitespace ()
  (dolist (source '("<p><em>A</em><strong>B</strong></p>"
                   "<p><em>A</em> <strong>B</strong></p>"
                   "<p><span>A</span><br><span>B</span></p>"
                   "<p><x-label>A</x-label><x-label>B</x-label></p>"))
    (let* ((dom (seml-encode-string-from-html source))
           (html (seml-encode-sexp-from-seml dom)))
      (should (string-match-p (regexp-quote source) html))
      (should (equal (seml-encode-string-from-html html) dom)))))

(defun seml-tests-libxml-keeps-blank-text-p (html tag)
  "Return non-nil if libxml keeps the blank text of TAG in HTML.
Some versions, such as 2.9.14, drop it before SEML can see it."
  (with-temp-buffer
    (insert html)
    (let ((dom (libxml-parse-html-region (point-min) (point-max))))
      (cddr (seml-xpath-single (list tag) dom)))))

(ert-deftest seml-html-textarea-whitespace ()
  (dolist (source (append
                   (seq-filter
                    (lambda (html)
                      (seml-tests-libxml-keeps-blank-text-p html 'textarea))
                    '("<textarea>  </textarea>"
                      "<textarea>  \n  </textarea>"))
                   '("<textarea>&lt;tag&gt;&amp;  \n  next</textarea>")))
    (let* ((dom (seml-encode-string-from-html source))
           (html (seml-encode-sexp-from-seml dom)))
      (should (string-match-p (regexp-quote source) html)))
    (with-temp-buffer
      (insert source)
      (seml-replace-region-from-html (point-min) (point-max))
      (seml-replace-region-from-seml (point-min) (point-max))
      (should (string-match-p (regexp-quote source) (buffer-string))))))

(ert-deftest seml-replace-region-commands ()
  (with-temp-buffer
    (insert "prefix\n<p>Example</p>\nsuffix")
    (goto-char (point-min))
    (forward-line 1)
    (let ((beg (point))
          (end (line-end-position)))
      (push-mark end t t)
      (let ((transient-mark-mode t))
        (call-interactively #'seml-replace-region-from-html))
      (should (eq (char-after beg) ?'))
      (seml-replace-region-from-seml beg (point))
      (should (string-prefix-p "prefix\n<!DOCTYPE html>" (buffer-string)))
      (should (string-match-p "<p>Example</p>" (buffer-string)))
      (should (string-suffix-p "\nsuffix" (buffer-string)))))
  (with-temp-buffer
    (insert "(")
    (should-error (seml-replace-region-from-seml (point-min) (point-max)))
    (should (equal (buffer-string) "("))))

(ert-deftest seml-file-converters-clean-up-and-resolve-imports ()
  (let* ((directory (make-temp-file "seml-test-" t))
         (html-file (expand-file-name "page.html" directory))
         (seml-file (expand-file-name "page.seml" directory))
         (part-file (expand-file-name "part.seml" directory)))
    (unwind-protect
        (progn
          (with-temp-file html-file (insert "<p>Example</p>"))
          (with-temp-file seml-file (insert "(seml-import \"part.seml\")"))
          (with-temp-file part-file (insert "'(p nil \"Example\")"))
          (let ((buffers (buffer-list)))
            (should (seml-encode-file-from-html html-file))
            (should (equal (seml-encode-file-from-seml seml-file) "<p>Example</p>"))
            (should-error (seml-encode-file-from-seml
                           (expand-file-name "missing.seml" directory)))
            (should (equal (buffer-list) buffers)))
          (with-temp-buffer
            (setq buffer-file-name seml-file)
            (insert-file-contents seml-file)
            (seml-replace-region-from-seml (point-min) (point-max))
            (should (string-match-p "<p>Example</p>" (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest seml-file-converter-leaves-no-modified-file-buffer ()
  ;; Batch Emacs never asks before killing a buffer, so check the state
  ;; that makes interactive Emacs ask.
  (let ((file (make-temp-file "seml-test-" nil ".seml"
                              "`(p nil ,(format \"%S\" (buffer-modified-p)))")))
    (unwind-protect
        (should (equal (seml-encode-file-from-seml file) "<p>nil</p>"))
      (delete-file file))))

(ert-deftest seml-html-indents-base-and-param ()
  (dolist (html '("<head>\n  <base href=\"/\">\n  <title>T</title>\n</head>"
                  "<object>\n  <param name=\"a\">\n  <param name=\"b\">\n</object>"))
    (let* ((tag (if (string-prefix-p "<head>" html) 'head 'object))
           (dom (seml-xpath-single (list tag) (seml-encode-string-from-html html))))
      (should-not (seq-some #'stringp (cddr dom)))
      (should (equal (seml-encode-sexp-from-seml dom) html)))))

(ert-deftest seml-preview-repeat-and-cleanup ()
  (let ((httpd-port 0)
        (direct (generate-new-buffer "seml preview.seml"))
        (live (generate-new-buffer "seml live.seml")))
    ;; A pipe exercises process ownership and teardown without listening on TCP.
    (cl-letf (((symbol-function 'httpd-start)
               (lambda () (make-pipe-process :name "httpd" :noquery t)))
              ((symbol-function 'httpd-stop)
               (lambda () (delete-process "httpd"))))
      (unwind-protect
          (progn
            (with-current-buffer direct
              (insert "'(p nil \"Example\")")
              (seml-mode)
              (seml-httpd-serve-mode 1)
              (seml-httpd-serve-mode 1)
              (let (output)
                (cl-letf (((symbol-function 'httpd-send-header)
                           (lambda (_proc _mime _status)
                             (setq output (buffer-string)))))
                  (funcall (httpd-get-servlet "/seml-mode/seml preview.seml") nil))
                (should (equal output "<p>Example</p>"))))
            (with-current-buffer live
              (insert "'(p nil \"Live\")")
              (seml-mode)
              (impatient-mode 1)
              (setq-local imp-user-filter #'ignore)
              (seml-impatient-mode 1)
              (seml-impatient-mode 1)
              (should (equal (with-output-to-string
                               (funcall imp-user-filter (current-buffer)))
                             "<p>Live</p>")))
            (kill-buffer direct)
            (should (process-live-p (get-process "httpd")))
            (should-not (fboundp 'httpd/seml-mode/seml\ preview.seml))
            (with-current-buffer live
              (seml-impatient-mode -1)
              (should impatient-mode)
              (should (eq imp-user-filter #'ignore)))
            (should-not (process-live-p (get-process "httpd"))))
        (when (buffer-live-p direct) (kill-buffer direct))
        (when (buffer-live-p live) (kill-buffer live))))))

(ert-deftest seml-html-preserves-literal-text ()
  (let* ((source (concat "<html><head><title> \n  </title>"
                         "<style>\n  p > a { color: red; }\n</style></head>"
                         "<body><!--one\n  two & 三-->"
                         "<script>\n  if (a < b && c > d) {}\n</script>"
                         "<pre>  first\n    second &amp; third\n  </pre>"
                         "<p>first\n  <em>second</em>\n three</p>"
                         "<div>&nbsp;</div><div>　</div></body></html>"))
         (dom (seml-encode-string-from-html source))
         (html (seml-encode-sexp-from-seml dom)))
    (when (seml-tests-libxml-keeps-blank-text-p source 'title)
      (should (string-match-p (regexp-quote "<title> \n  </title>") html)))
    (dolist (part '("<style>\n  p > a { color: red; }\n</style>"
                    "<!--one\n  two & 三-->"
                    "<script>\n  if (a < b && c > d) {}\n</script>"
                    "<pre>  first\n    second &amp; third\n  </pre>"
                    "<p>first\n  <em>second</em>\n three</p>"
                    "<div> </div>" "<div>　</div>"))
      (should (string-match-p (regexp-quote part) html)))
    (should (equal (seml-encode-string-from-html html) dom))))

(ert-deftest seml-html-keeps-text-in-top-and-treats-void-tags-case-insensitively ()
  (should (equal (seml-encode-sexp-from-seml
                  '(div nil (unknown nil "A") " " (unknown nil "B")))
                 "<div><unknown>A</unknown> <unknown>B</unknown></div>"))
  (should (equal (seml-encode-sexp-from-seml
                  '(top nil "こんにちは "
                        (comment nil "exact\n  comment")
                        (BR nil)
                        (p ((title . "é\n   \"<&>")) "A & B")
                        "　"))
                 (concat "こんにちは <!--exact\n  comment--><BR>"
                         "<p title=\"é\n   &quot;&lt;&amp;&gt;\">A &amp; B</p>　")))
  (let* ((source "<select><option selected>日本語</option></select><input disabled>")
         (dom (seml-encode-string-from-html source)))
    (should (equal (cadr (seml-xpath-single '(input) dom))
                   '((disabled . "disabled"))))
    (should (equal (seml-encode-string-from-html
                    (seml-encode-sexp-from-seml dom))
                   dom))))

(ert-deftest seml-html-preserve-whitespace-option ()
  (let ((source "<html><body>\n <div>A</div>\t<div>B</div>\n</body></html>")
        (form '(div nil (p nil "A") (p nil "B"))))
    (should (equal (seml-xpath-single '(body) (seml-encode-string-from-html source))
                   '(body nil (div nil "A") (div nil "B"))))
    (should (equal (seml-encode-sexp-from-seml form)
                   "<div>\n  <p>A</p>\n  <p>B</p>\n</div>"))
    (let ((seml-html-preserve-whitespace t))
      (should (equal (seml-xpath-single '(body) (seml-encode-string-from-html source))
                     '(body nil "\n " (div nil "A") "\t" (div nil "B") "\n")))
      (should (equal (seml-encode-sexp-from-seml (seml-encode-string-from-html source))
                     source))
      (should (equal (seml-encode-sexp-from-seml form)
                     "<div><p>A</p><p>B</p></div>")))))

(ert-deftest seml-render-buffer-does-not-replace-source ()
  (with-temp-buffer
    (seml-mode)
    (let ((source "'(p nil \"日本語 & friends\")")
          (displayed nil)
          (output nil))
      (unwind-protect
          (progn
            (insert source)
            (let ((current-prefix-arg '(4)))
              (cl-letf (((symbol-function 'display-buffer)
                         (lambda (buffer &rest _) (setq displayed buffer))))
                (setq output (call-interactively #'seml-render-buffer))))
            (should (eq displayed output))
            (should (equal (buffer-string) source))
            (with-current-buffer output
              (should (eq major-mode 'html-mode))
              (should buffer-read-only)
              (should-not (buffer-modified-p))
              (should (equal (buffer-string) "<!DOCTYPE html>\n<p>日本語 &amp; friends</p>")))
            (erase-buffer)
            (insert "'(p nil \"Updated\")")
            (should (eq (seml-render-buffer) output))
            (erase-buffer)
            (insert "(")
            (should-error (seml-render-buffer))
            (with-current-buffer output
              (should (equal (buffer-string) "<p>Updated</p>"))))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest seml-optional-integrations-report-missing-packages ()
  (with-temp-buffer
    (seml-mode)
    (let ((require-feature (symbol-function 'require)))
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest args)
                   (unless (memq feature '(htmlize simple-httpd impatient-mode))
                     (apply require-feature feature args)))))
        (should-error (seml-htmlize 'emacs-lisp-mode "hello") :type 'user-error)
        (should-error (seml-httpd-serve-mode 1) :type 'user-error)
        (should-error (seml-impatient-mode 1) :type 'user-error)
        (should-not seml-httpd-serve-mode)
        (should-not seml-impatient-mode)
        (should (equal (seml-encode-sexp-from-seml '(p nil "Works offline"))
                       "<p>Works offline</p>"))))))
