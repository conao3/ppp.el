;;; ppp-tests.el --- Test definitions for ppp  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/ppp.el

;; This program is free software: you can redistribute it and/or modify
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

;; Test definitions for `ppp'.


;;; Code:

(require 'cort)
(require 'ert)
(require 'ppp)

(defmacro cort-deftest-with-equal (name form)
  "Return `cort-deftest' compare by `equal' for NAME, FORM.

Example:
  (p (cort-deftest-with-equal leaf/disabled
       '((asdf asdf-fn)
         (uiop uiop-fn))))
   => (cort-deftest leaf/disabled
        '((:equal 'asdf asdf-fn)
          (:equal 'uiop uiop-fn)))"
  (declare (indent 1))
  `(cort-deftest ,name
     ',(mapcar (lambda (elm)
                 `(:equal ,(cadr elm) ,(car elm)))
               (cadr form))))


;;; test definitions

(setq-default indent-tabs-mode nil)
(setq ppp-tail-newline nil)

(cort-deftest-with-equal ppp/ppp-sexp--simple
  '(
    ((ppp-sexp-to-string
      '(a b c))
     "\
(a b c)")

    ((ppp-sexp-to-string
      '(a
        (some-function a b)
        c))
     "\
(a
 (some-function a b)
 c)")

    ((ppp-sexp-to-string
      'closure)                       ; issue#38
     "\
closure")

    ((ppp-sexp-to-string
      'leaf)                       ; issue#79
     "\
leaf")))

(cort-deftest-with-equal ppp/ppp-sexp--indent
  '(
    ((ppp-sexp-to-string
      '(a
        (some-function
         (some-function a b)
         (some-function a b))
        c))
     "\
(a
 (some-function
  (some-function a b)
  (some-function a b))
 c)")

    ((ppp-sexp-to-string
      '(a
        (when (some-function a b)
          (some-function a b))
        c))
     "\
(a
 (when (some-function a b)
   (some-function a b))
 c)")

    ((ppp-sexp-to-string
      '(while (and
               (or
                (null limit)
                (< count limit))
               (setq tem (file-symlink-p newname)))
         (setq tem (substring tem 3))))
     "\
(while (and
        (or
         (null limit)
         (< count limit))
        (setq tem (file-symlink-p newname)))
  (setq tem (substring tem 3)))")

    ((ppp-sexp-to-string
      '(if (functionp indent)
           indent
         (symbol-function indent)))
     "\
(if (functionp indent)
    indent
  (symbol-function indent))")

    ((ppp-sexp-to-string
      '(save-match-data
         (if (and
              (null limit)
              (= count 100))
             (error "Apparent cycle of symbolic links for %s" filename))))
     "\
(save-match-data
  (if (and
       (null limit)
       (= count 100))
      (error \"Apparent cycle of symbolic links for %s\" filename)))")))

(cort-deftest-with-equal ppp/ppp-sexp--let
  '(
    ((ppp-sexp-to-string
      '(let ((name (copy-sequence filename))
             (start 0))
         (list name start)))
     "\
(let ((name (copy-sequence filename))
      (start 0))
  (list name start))")

    ((ppp-sexp-to-string
      '(let ((name (copy-sequence filename))
             (start (when (some-function a b)
                      (some-function a b))))
         (list name start)))
     "\
(let ((name (copy-sequence filename))
      (start (when (some-function a b)
               (some-function a b))))
  (list name start))")

    ((ppp-sexp-to-string
      '(let* (backupname
              targets
              (old-versions (and targets
                                 (booleanp delete-old-versions)
                                 targets))
              old-versions
              modes)
         setmodes))
     "(let* (backupname
       targets
       (old-versions (and targets
                          (booleanp delete-old-versions)
                          targets))
       old-versions
       modes)
  setmodes)")))

(cort-deftest-with-equal ppp/ppp-sexp--setq
  '(
    ((ppp-sexp-to-string
      '(setq tem (substring tem 3)
             newname (expand-file-name newname)
             newname (file-chase-links
                      (directory-file-name
                       (file-name-directory newname)))
             newname (file-name-directory newname)))
     "\
(setq tem (substring tem 3)
      newname (expand-file-name newname)
      newname (file-chase-links
               (directory-file-name
                (file-name-directory newname)))
      newname (file-name-directory newname))")))

(cort-deftest-with-equal ppp/ppp-list
  '(
    ((ppp-list-to-string
      '((0 . (unwind-protect progn))
        (1 . (lambda if condition-case not null))
        (2 . (closure defcustom))
        (3 . (macro))
        (ppp--add-newline-for-let . (let let*))
        (ppp--add-newline-for-setq . (setq setf))))
     "\
((0 unwind-protect progn)
 (1 lambda if condition-case not null)
 (2 closure defcustom)
 (3 macro)
 (ppp--add-newline-for-let let let*)
 (ppp--add-newline-for-setq setq setf))")

    ((ppp-list-to-string
      '((0 . (unwind-protect progn))
        (1 . ((lambda) if condition-case not null))
        (2 . (closure defcustom))
        (3 . (macro))
        (ppp--add-newline-for-let . (let let*))
        (ppp--add-newline-for-setq . (setq setf))))
     "\
((0 unwind-protect progn)
 (1
  (lambda)
  if condition-case
  not null)
 (2 closure defcustom)
 (3 macro)
 (ppp--add-newline-for-let let let*)
 (ppp--add-newline-for-setq setq setf))")))

(cort-deftest-with-equal ppp/ppp-plist
  '(
    ((ppp-plist-to-string
      '(:last-capture "org-capture-last-stored"
                      :last-refile "org-refile-last-stored"
                      :last-capture-marker "org-capture-last-stored-marker"))
     "\
(:last-capture \"org-capture-last-stored\"
 :last-refile \"org-refile-last-stored\"
 :last-capture-marker \"org-capture-last-stored-marker\")")))

(cort-deftest-with-equal ppp/ppp-leaf
  '(
    ((ppp-sexp-to-string
      '(leaf leaf
         :load-path "~/.emacs.d/elpa-archive/leaf.el/"
         :require t
         :config
         (leaf-init)
         (when (some-function a b)
           (some-function a b))
         (some-function
          (some-function a b)
          (some-function a b))))
     "\
(leaf leaf
  :load-path \"~/.emacs.d/elpa-archive/leaf.el/\"
  :require t
  :config
  (leaf-init)
  (when (some-function a b)
    (some-function a b))
  (some-function
   (some-function a b)
   (some-function a b)))")

    ((ppp-sexp-to-string
      '(leaf color-moccur
         :bind (("M-s O" . moccur)
                (:isearch-mode-map
                 ("M-o" . isearch-moccur)
                 ("M-O" . isearch-moccur-all)))))
     "\
(leaf color-moccur
  :bind ((\"M-s O\" . moccur)
         (:isearch-mode-map
          (\"M-o\" . isearch-moccur)
          (\"M-O\" . isearch-moccur-all))))")

    ((ppp-sexp-to-string
      '(progn
         (leaf color-moccur
           :bind (("M-s O" . moccur)
                  (:isearch-mode-map
                   ("M-o" . isearch-moccur)
                   ("M-O" . isearch-moccur-all))))
         (leaf color-moccur
           :bind (("M-s O" . moccur)
                  (:isearch-mode-map
                   ("M-o" . isearch-moccur)
                   ("M-O" . isearch-moccur-all))))))
     "\
(progn
  (leaf color-moccur
    :bind ((\"M-s O\" . moccur)
           (:isearch-mode-map
            (\"M-o\" . isearch-moccur)
            (\"M-O\" . isearch-moccur-all))))

  (leaf color-moccur
    :bind ((\"M-s O\" . moccur)
           (:isearch-mode-map
            (\"M-o\" . isearch-moccur)
            (\"M-O\" . isearch-moccur-all)))))")

    ((ppp-sexp-to-string
      '(leaf leaf-manager
         :config
         (leaf color-moccur
           :bind (("M-s O" . moccur)
                  (:isearch-mode-map
                   ("M-o" . isearch-moccur)
                   ("M-O" . isearch-moccur-all))))
         (leaf color-moccur
           :bind (("M-s O" . moccur)
                  (:isearch-mode-map
                   ("M-o" . isearch-moccur)
                   ("M-O" . isearch-moccur-all))))))
     "\
(leaf leaf-manager
  :config
  (leaf color-moccur
    :bind ((\"M-s O\" . moccur)
           (:isearch-mode-map
            (\"M-o\" . isearch-moccur)
            (\"M-O\" . isearch-moccur-all))))

  (leaf color-moccur
    :bind ((\"M-s O\" . moccur)
           (:isearch-mode-map
            (\"M-o\" . isearch-moccur)
            (\"M-O\" . isearch-moccur-all)))))")))

(cort-deftest-with-equal ppp/ppp-leaf-final-newline
  '(
    ((let ((ppp-tail-newline t))
       (ppp-sexp-to-string
        '(leaf leaf
           :load-path "~/.emacs.d/elpa-archive/leaf.el/"
           :require t
           :config
           (leaf-init)
           (when (some-function a b)
             (some-function a b))
           (some-function
            (some-function a b)
            (some-function a b)))))
     "\
(leaf leaf
  :load-path \"~/.emacs.d/elpa-archive/leaf.el/\"
  :require t
  :config
  (leaf-init)
  (when (some-function a b)
    (some-function a b))
  (some-function
   (some-function a b)
   (some-function a b)))
")))

(ert-deftest ppp-round-trips-lisp-data ()
  (let ((form '(nil (左 . 右) "こんにちは\n世界" literal\ name)))
    (dolist (printer '(ppp-sexp-to-string ppp-list-to-string))
      (dolist (ppp-escape-newlines '(t nil))
        (should (equal (read (funcall printer form)) form)))))
  (let* ((symbol (make-symbol "名前 with spaces"))
         (result (read (ppp-sexp-to-string (list symbol symbol)))))
    (should (equal (symbol-name (car result)) (symbol-name symbol)))
    (should-not (intern-soft (symbol-name symbol)))
    (should (eq (car result) (cadr result)))))

(ert-deftest ppp-round-trips-circular-conses ()
  (dolist (printer '(ppp-sexp-to-string ppp-list-to-string
                     ppp-plist-to-string ppp-alist-to-string))
    (let* ((form (read "#1=((key . value) . #1#)"))
           (result (read (funcall printer form))))
      (should (equal (car result) '(key . value)))
      (should (eq result (cdr result)))))
  (let* ((form (read "#1=(:self #1#)"))
         (result (read (ppp-plist-to-string form))))
    (should (eq result (plist-get result :self)))))

(ert-deftest ppp-plist-and-alist-keep-list-values ()
  (let* ((value (read "#1=(日本語 . #1#)"))
         (plist (list :a value :b value))
         (alist (list (cons 'a value) (cons :b value))))
    (dolist (string (list (ppp-plist-to-string plist)
                          (ppp-alist-to-string alist)))
      (let* ((result (read string))
             (first (plist-get result :a)))
        (should (eq (car first) '日本語))
        (should (eq first (cdr first)))
        (should (eq first (plist-get result :b))))))
  (should (equal (read (ppp-plist-to-string '(:k . 値))) '(:k . 値)))
  (should (equal (read (ppp-alist-to-string '((k . v) . tail)))
                 '((k . v) . tail)))
  (should (equal (read (ppp-alist-to-string '((k . v) bare)))
                 '((k . v) bare))))

(ert-deftest ppp-printers-honor-final-newline ()
  (dolist (ppp-tail-newline '(t nil))
    (dolist (printer '(ppp-sexp ppp-list ppp-plist ppp-alist))
      (let ((text (with-output-to-string (should-not (funcall printer nil)))))
        (should (equal text
                       (concat (if (memq printer '(ppp-sexp ppp-list)) "nil" "()")
                               (when ppp-tail-newline "\n"))))))))

(ert-deftest ppp-buffer-indents-and-is-idempotent ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(foo) (if t 1 2)\n"
            "(progn (progn 1) (when t 2))\n"
            "(leaf x :config (foo) (bar))")
    (let ((ppp-tail-newline t))
      (ppp-buffer)
      (let ((text (buffer-string)))
        (should (string-prefix-p "(foo)\n(if t\n    1 2)\n" text))
        (ppp-buffer)
        (should (equal text (buffer-string)))))))

(ert-deftest ppp-buffer-indents-lisp-in-a-plain-buffer ()
  (with-temp-buffer
    (insert "(foo) (if t 1 2)")
    (ppp-buffer)
    (should (equal (buffer-string) "(foo)\n(if t\n    1 2)"))))

(ert-deftest ppp-buffer-owns-its-debug-overlays ()
  (let ((ppp-debug t)
        (first (generate-new-buffer " *PPP overlay test*")))
    (unwind-protect
        (with-current-buffer first
          (emacs-lisp-mode)
          (insert "(when ready (message \"こんにちは\"))")
          (ppp-buffer)
          (let ((overlays ppp-debug-ovs))
            (should (= (length overlays) 5))
            (should (cl-every (lambda (ov) (eq (overlay-buffer ov) first))
                              overlays))
            (should (equal (overlay-get (car overlays) 'face)
                           '(:foreground "black" :background "SeaGreen3")))
            (with-temp-buffer
              (emacs-lisp-mode)
              (insert "(foo)")
              (ppp-buffer)
              (should (cl-every (lambda (ov) (eq (overlay-buffer ov)
                                                (current-buffer)))
                                ppp-debug-ovs)))
            (should (cl-every (lambda (ov) (eq (overlay-buffer ov) first))
                              overlays))
            (save-restriction
              (narrow-to-region (point-max) (point-max))
              (let ((ppp-debug nil)) (ppp-buffer)))
            (should-not ppp-debug-ovs)
            (should-not (cl-some #'overlay-buffer overlays))))
      (kill-buffer first))))

(defmacro ppp-test-inner ()
  "Return a Lisp value for expansion tests."
  '(quote (左 . 右)))

(defmacro ppp-test-outer ()
  "Return a form containing a nested macro call."
  '(list (ppp-test-inner) "こんにちは"))

(ert-deftest ppp-macroexpand-prints-one-or-all-levels ()
  (should (equal (read (with-output-to-string (ppp-macroexpand (ppp-test-outer))))
                 '(list (ppp-test-inner) "こんにちは")))
  (should (equal (read (with-output-to-string (ppp-macroexpand-all
                                              (ppp-test-outer))))
                 '(list '(左 . 右) "こんにちは"))))

(ert-deftest ppp-macroexpand-commands-reuse-fontified-output ()
  (let ((form '(ppp-test-outer))
        (name "*PPP Macro Expansion*"))
    (unwind-protect
        (progn
          (should (commandp 'ppp-macroexpand-expression))
          (should (commandp 'ppp-macroexpand-all-expression))
          (save-window-excursion
            (ppp-macroexpand-expression form)
            (with-current-buffer name
              (should (equal (read (buffer-string)) (macroexpand-1 form))))
            (ppp-macroexpand-all-expression form)
            (with-current-buffer name
              (should (equal (read (buffer-string)) (macroexpand-all form)))
              (should (eq major-mode 'emacs-lisp-mode))
              (should buffer-read-only)
              (should (= (point) (point-min)))
              (font-lock-ensure)
              (search-forward "こんにちは")
              (should (eq (get-text-property (1- (point)) 'face)
                          'font-lock-string-face)))))
      (when (get-buffer name) (kill-buffer name)))))

(ert-deftest ppp-debug-looks-up-configuration-at-runtime ()
  (let* ((package 'sample)
         (level :debug)
         (name " *PPP log test*")
         (ppp-minimum-warning-level-alist '((t . :warning)))
         (evaluations 0)
         (log (lambda ()
                (ppp-debug :level level :buffer name :break t
                  package "%s" (progn (cl-incf evaluations) "こんにちは")))))
    (unwind-protect
        (progn
          (should-not (funcall log))
          (should-not (get-buffer name))
          (should (= evaluations 0))
          (let ((ppp-minimum-warning-level-alist '((sample . :debug)
                                                    (t . :warning))))
            (should (funcall log)))
          (should (= evaluations 1))
          (with-current-buffer name
            (should (eq major-mode 'emacs-lisp-mode))
            (should buffer-read-only)
            (should (= (point) (point-max)))
            (should (string-prefix-p "\f\n" (buffer-string)))
            (should (string-suffix-p "\nこんにちは\n" (buffer-string)))))
      (when (get-buffer name) (kill-buffer name)))))

(ert-deftest ppp-debug-preserves-other-buffer-and-log-points ()
  (let ((name " *PPP hidden log test*"))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "origin")
            (goto-char 2)
            (ppp-debug :buffer name :level :warning 'sample "First")
            (should (= (window-point) 2))
            (with-current-buffer name (goto-char (point-min)))
            (ppp-debug :buffer name :level :warning 'sample "Second")
            (with-current-buffer name
              (should (= (point) (point-min)))
              (should (string-suffix-p "\nSecond\n" (buffer-string))))))
      (when (get-buffer name) (kill-buffer name)))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; ppp-tests.el ends here
