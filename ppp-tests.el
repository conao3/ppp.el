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

(ert-deftest ppp-indent-spec-golden-output ()
  (let ((ppp-tail-newline nil))
    (dolist (fixture
             `(((unwind-protect (work) (clean))
                "(unwind-protect\n    (work)\n  (clean))")
               ((progn (work) (clean)) "(progn\n  (work)\n  (clean))")
               ((lambda (x) (body x)) "(lambda (x)\n  (body x))")
               ((if ready yes no) "(if ready\n    yes no)")
               ((if ready (yes) (no) (also))
                "(if ready\n    (yes)\n  (no)\n  (also))")
               ((condition-case err (work) (error (clean)))
                "(condition-case err\n    (work)\n  (error\n   (clean)))")
               ((not ready) "(not ready)")
               ((null result) "(null result)")
               ((car items) "(car items)")
               ((cdr items) "(cdr items)")
               ((1+ count) "(1+ count)")
               ((1- count) "(1- count)")
               ((goto-char begin) "(goto-char begin)")
               ((goto-line n) "(goto-line n)")
               ;; Some Emacs versions give closure a built-in indentation rule.
               ((closure env (x) (body x))
                ,(if (get 'closure 'lisp-indent-function)
                     "(closure env (x)\n  (body x))"
                   "(closure env (x)\n         (body x))"))
               ((defcustom sample 0 "Docs." :type 'integer)
                "(defcustom sample 0\n  \"Docs.\" :type 'integer)")
               ((macro closure env (x) (body x))
                "(macro closure env (x)\n       (body x))")
               ((let ((x 1) (y 2)) (body x y))
                "(let ((x 1)\n      (y 2))\n  (body x y))")
               ((let* ((x) y (z 2)) (body x y z))
                "(let* ((x)\n       y\n       (z 2))\n  (body x y z))")
               ((setq x 1 y (body)) "(setq x 1\n      y (body))")
               ((setf x 1 y (body)) "(setf x 1\n      y (body))")
               ((leaf demo :config (setup) :ensure t)
                "(leaf demo\n  :config\n  (setup)\n  :ensure t)")
               ((use-package demo :config (setup) :ensure t)
                "(use-package demo\n  :config\n  (setup)\n  :ensure t)")))
      (should (equal (ppp-sexp-to-string (car fixture)) (cadr fixture))))))

(ert-deftest ppp-keeps-conditional-comments-and-closing-delimiters ()
  (let ((ppp-tail-newline nil))
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(if ready ; keep this with the test\n    (yes)\n  (no))")
      (let ((original (buffer-string)))
        (ppp-buffer)
        (should (equal (buffer-string) original))))
    (should (equal (ppp-sexp-to-string '(if ready yes)) "(if ready\n    yes)"))
    (should (equal (ppp-sexp-to-string '(if ready)) "(if ready)"))
    (should (equal (ppp-sexp-to-string [if ready]) "[if ready]"))
    (should (equal (ppp-sexp-to-string '(leaf demo :config))
                   "(leaf demo\n  :config)"))))

(ert-deftest ppp-keeps-line-breaking-and-emacs-indentation-separate ()
  (let ((ppp-tail-newline nil))
    (cl-letf (((symbol-plist 'ppp-test-indent) nil))
      (put 'ppp-test-indent 'lisp-indent-function
           (lambda (_indent-point _state) 4))
      (should (equal (ppp-sexp-to-string '(ppp-test-indent (first) (second)))
                     "(ppp-test-indent\n    (first)\n    (second))"))
      (put 'ppp-test-indent 'lisp-indent-function 0)
      (let ((ppp-indent-spec '((nil ppp-test-indent) (1 ppp-test-indent))))
        (should (equal (ppp-sexp-to-string '(ppp-test-indent first second))
                       "(ppp-test-indent first second)")))
      (let* ((calls 0)
             (ppp-indent-spec
              `((,(lambda () (cl-incf calls) (ppp--ensure-line-break))
                 ppp-test-indent))))
        (should (equal (ppp-sexp-to-string '(ppp-test-indent first second))
                       "(ppp-test-indent\n  first second)"))
        (should (= calls 1))))))

(ert-deftest ppp-package-indentation-is-local-and-respects-lisp-methods ()
  (let ((ppp-tail-newline nil))
    (cl-letf (((symbol-plist 'leaf) nil)
              ((symbol-plist 'use-package) nil))
      (should (equal (ppp-sexp-to-string '(leaf demo :init (setup)))
                     "(leaf demo\n  :init\n  (setup))"))
      (should (equal (ppp-sexp-to-string '(use-package demo :init (setup)))
                     "(use-package demo\n  :init\n  (setup))"))
      (should-not (symbol-plist 'leaf))
      (should-not (symbol-plist 'use-package))
      (let ((method (lambda (_indent-point _state) 5)))
        (put 'leaf 'lisp-indent-function method)
        (should (equal (ppp-sexp-to-string '(leaf demo :init (setup)))
                       "(leaf demo\n     :init\n     (setup))"))
        (should (eq (get 'leaf 'lisp-indent-function) method))))))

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

(ert-deftest ppp-round-trips-escaped-boundary-whitespace ()
  (dolist (name '("x " " x" "x\t" "x\n" "x\\ " "x\\" " " "x  "))
    (let ((symbol (intern name)))
      (dolist (ppp-tail-newline '(t nil))
        (dolist (form (list symbol
                            (list symbol '(1))
                            (list 'if symbol '(1) symbol)
                            (list 'let (list (list symbol 1)) symbol)
                            (list 'setq symbol '(1) symbol symbol)
                            (list 'leaf symbol :config (list symbol) :after symbol
                                  :ensure t)))
          (should (equal (read (ppp-sexp-to-string form)) form))
          (should (equal (read (ppp-list-to-string form)) form)))
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert (prin1-to-string (list symbol '(1))))
          (ppp-pp-buffer)
          (goto-char (point-min))
          (should (equal (read (current-buffer)) (list symbol '(1)))))))))

(ert-deftest ppp-buffer-trims-after-comment-backslash ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(foo ;; path\\\n (bar)) ;; end\\ \n")
    (let ((ppp-tail-newline nil)) (ppp-buffer))
    (should (equal (buffer-string) "(foo ;; path\\\n (bar))\n;; end\\"))))

(ert-deftest ppp-sexp-to-string-creates-debug-overlays-once ()
  (let* ((ppp-debug t)
         (calls 0)
         (make (symbol-function 'ppp--debug-ov-make)))
    (cl-letf (((symbol-function 'ppp--debug-ov-make)
               (lambda () (cl-incf calls) (funcall make))))
      (ppp-sexp-to-string '(foo)))
    (should (= calls 1))))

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

(ert-deftest ppp-buffer-leaves-point-before-the-formatted-form ()
  (dolist (ppp-tail-newline '(t nil))
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(foo (bar) (baz))")
      (ppp-buffer)
      (should (= (point) (point-min)))
      (should (equal (read (current-buffer)) '(foo (bar) (baz)))))))

(ert-deftest ppp-formatting-emits-no-messages ()
  (let ((messages (lambda ()
                    (with-current-buffer (get-buffer-create "*Messages*")
                      (buffer-string)))))
    (let ((before (funcall messages)))
      (ppp-sexp-to-string '(foo (bar) (baz)))
      (should (equal (funcall messages) before))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(foo (bar) (baz))")
        (ppp-buffer))
      (should (equal (funcall messages) before)))))

(ert-deftest ppp-region-formats-only-the-selection ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(outside  left)\n(if ready (yes) (no))\n(outside  right)")
    (goto-char (point-min))
    (forward-line)
    (let ((start (point))
          (transient-mark-mode t)
          (ppp-tail-newline nil))
      (push-mark (line-end-position) t t)
      (call-interactively #'ppp-region)
      (should (= (point) start))
      (should (equal (buffer-string)
                     (concat "(outside  left)\n"
                             "(if ready\n    (yes)\n  (no))\n"
                             "(outside  right)")))
      (let ((text (buffer-string)))
        (should-error (ppp-region start (+ start 4)) :type 'user-error)
        (should (equal (buffer-string) text))))))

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
              (should (= (length ppp-debug-ovs) (length ppp-debug-palette)))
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

(ert-deftest ppp-debug-enabled-p-agrees-with-compiled-logging ()
  (let ((name " *PPP compiled log test*")
        (log (byte-compile
              '(lambda (level-name buffer-name format-value)
                 (ppp-debug :level (funcall level-name) :buffer buffer-name
                   'sample "%s" (funcall format-value)))))
        (level :debug)
        (level-calls 0)
        (value-calls 0)
        (ppp-minimum-warning-level-alist '((sample . :warning)
                                          (t . :error))))
    (unwind-protect
        (let ((level-name (lambda () (cl-incf level-calls) level))
              (format-value (lambda () (cl-incf value-calls) "details")))
          (should-not (ppp-debug-enabled-p 'sample))
          (should (ppp-debug-enabled-p 'sample :warning))
          (should-not (ppp-debug-enabled-p 'another :warning))
          (should-not (funcall log level-name name format-value))
          (should-not (get-buffer name))
          (should (= level-calls 1))
          (should (= value-calls 0))
          (setq level :warning)
          (should (funcall log level-name name format-value))
          (should (= level-calls 2))
          (should (= value-calls 1))
          (should-error (ppp-debug-enabled-p 'sample :invalid))
          (setq level :invalid)
          (should-error (funcall log level-name name format-value))
          (should (= level-calls 3))
          (should (= value-calls 1)))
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
