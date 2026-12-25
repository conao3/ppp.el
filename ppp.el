;;; ppp.el --- Extended pretty printer for Emacs Lisp  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 2.2.4
;; Keywords: tools
;; Package-Requires: ((emacs "25.1"))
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

;; Use `ppp-sexp' to print an object, or `ppp-sexp-to-string' to
;; return the formatted text.  In an Emacs Lisp buffer, use
;; M-x ppp-buffer to format the buffer.  Use
;; M-x ppp-macroexpand-expression or M-x ppp-macroexpand-all-expression
;; to display a macro expansion in a separate buffer.


;;; Code:

(require 'warnings)
(require 'macroexp)
(require 'thingatpt)
(require 'cl-lib)


(defgroup ppp nil
  "Extended pretty printer for Emacs Lisp."
  :prefix "ppp-"
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/ppp.el"))

(defcustom ppp-indent-spec
  '((0 . (unwind-protect progn))
    (1 . (lambda if condition-case not null car cdr 1+ 1-
           goto-char goto-line))
    (2 . (closure defcustom))
    (3 . (macro))
    (ppp--add-newline-for-let . (let let*))
    (ppp--add-newline-for-setq . (setq setf))
    (ppp--add-newline-for-leaf . (leaf use-package)))
  "Special indent specification.
Element at the top of the list takes precedence.

Format:
  FORMAT  := (SPEC*)
  SPEC    := (LEVEL . SYMBOLS)
  LEVEL   := <nonnegative integer> | <function> | nil
  SYMBOLS := (<symbol>*)

An integer places a line break after that many arguments.  A
function is called with no arguments and point after the operator.
An explicit nil disables special line breaks for those symbols.
If a symbol has no entry, PPP also honors nonnegative integers
in its indentation property (the symbol `lisp-indent-function').
Emacs handles final indentation separately."
  :group 'ppp
  :type 'sexp)

(defcustom ppp-add-newline-after-op-list
  (list
   'leaf 'use-package
   'progn 'prog1 'prog2 'defun 'defcustom 'cl-defun
   'eval-when-compile 'eval-and-compile 'cl-eval-when
   'eval-after-load 'with-eval-after-load)
  "Add newline after those op sexp list."
  :group 'ppp
  :type 'sexp)

(defcustom ppp-escape-newlines t
  "Value of `print-escape-newlines' used by ppp-* functions."
  :type 'boolean
  :group 'ppp)

(defcustom ppp-debug-buffer-template "*PPP Debug buffer - %s*"
  "Buffer name template for debug messages."
  :group 'ppp
  :type 'string)

(defcustom ppp-minimum-warning-level-alist '((t . :warning))
  "Minimum warning level for debug messages.
The key is package symbol.
The value should be either :debug, :warning, :error, or :emergency.
The value its key is t, is default minimum-warning-level value."
  :group 'ppp
  :type 'sexp)

;; If you want to change those internal variables, please use `let'.
(defvar ppp-optional-newline t
  "Whether to add a newline after forms in `ppp-add-newline-after-op-list'.")
(defvar ppp-tail-newline t
  "Whether to include a final newline in pretty-printed output.")
(defvar ppp-indent t
  "Whether to indent pretty-printed output.")


;;; Debug

(defvar ppp-debug nil
  "If non-nil, show debug overlay.")

(defvar-local ppp-debug-ovs nil
  "Debug overlay.")

(defvar ppp-debug-palette '("SeaGreen3" "khaki3" "brown3" "aquamarine3" "plum3")
  "Debug overlay palette.")

(defun ppp--debug-ov-make ()
  "Reset debug overlays in the current buffer."
  (mapc #'delete-overlay ppp-debug-ovs)
  (setq ppp-debug-ovs nil)
  (when ppp-debug
    (setq ppp-debug-ovs
          (cl-loop for color in ppp-debug-palette
                   for priority downfrom 10
                   collect
                   (let ((ov (make-overlay (point) (point))))
                     (overlay-put ov 'ppp-debug-overlay t)
                     (overlay-put ov 'priority priority)
                     (overlay-put ov 'face
                                  `(:foreground "black" :background ,color))
                     ov)))
    (ppp--debug-ov-move)))

(defun ppp--debug-ov-move (&optional index)
  "Move debug overlay INDEX to point.
Return t so this can be used in a scan sequence."
  (when ppp-debug
    (let ((ov (nth (or index 0) ppp-debug-ovs)))
      (when ov
        (move-overlay ov (point) (min (1+ (point)) (point-max))))))
  t)


;;; wrapper functions

(defun ppp--forward-sexp (&optional arg)
  "Move forward across one balanced expression (sexp).
With ARG, do it that many times.  See `forward-sexp'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'forward-sexp `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--backward-sexp (&optional arg)
  "Move backward across one balanced expression (sexp).
With ARG, do it that many times.  See `backward-sexp'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'backward-sexp `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--forward-list (&optional arg)
  "Move forward across one balanced group of parentheses.
With ARG, do it that many times.  See `forward-list'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'forward-list `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--backward-list (&optional arg)
  "Move backward across one balanced group of parentheses.
With ARG, do it that many times.  See `backward-list'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'backward-list `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--down-list (&optional arg)
  "Move forward down one level of parentheses.
With ARG, do this that many times.  See `down-list'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'down-list `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--backward-up-list (&optional arg)
  "Move backward out of one level of parentheses.
With ARG, do this that many times.  See `backward-up-list'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'backward-up-list `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--up-list (&optional arg)
  "Move forward out of one level of parentheses.
With ARG, do this that many times.  See `up-list'."
  (let ((prev (point)))
    (condition-case _
        (progn
          (apply #'up-list `(,arg))
          (not (equal prev (point))))
      (scan-error nil))))

(defun ppp--insert (&rest args)
  "Insert ARGS.  See `insert'."
  (prog1 t
    (apply #'insert args)))


;;; Small utility

(defun ppp--get-indent (op)
  "Get the PPP line-breaking rule for OP."
  (let ((entry (cl-find-if (lambda (item) (memq op (cdr item)))
                           ppp-indent-spec)))
    (if entry
        (car entry)
      (let ((method (and (symbolp op) (get op 'lisp-indent-function))))
        ;; An Emacs indentation function takes two arguments, not zero.
        (and (integerp method) method)))))

;; This option exists on newer Emacs releases.
(defvar lisp-indent-local-overrides)

(defun ppp--lisp-indent-function (indent-point state)
  "Indent at INDENT-POINT in STATE with PPP's default declaration style."
  (let ((op (save-excursion
              (goto-char (nth 1 state))
              (when (eq (char-after) ?\()
                (forward-char)
                (skip-syntax-forward " ")
                (cond ((looking-at-p "leaf\\_>") 'leaf)
                      ((looking-at-p "use-package\\_>") 'use-package))))))
    (if (and op (nth 2 state)
             (not (or (get op 'lisp-indent-function)
                      (get op 'lisp-indent-hook)
                      (assq op (bound-and-true-p lisp-indent-local-overrides)))))
        (lisp-indent-defform state indent-point)
      (lisp-indent-function indent-point state))))

(defmacro ppp--with-lisp-indent (&rest body)
  "Run BODY with PPP's fallback indentation for package declarations."
  (declare (indent 0) (debug t))
  `(let ((lisp-indent-function
          (if (eq lisp-indent-function #'lisp-indent-function)
              #'ppp--lisp-indent-function
            lisp-indent-function)))
     ,@body))

(defun ppp--skip-spaces-forward ()
  "Skip spaces forward."
  (prog1 t
    (skip-chars-forward " \t\n")))

(defun ppp--skip-spaces-backward ()
  "Skip spaces backward."
  (prog1 t
    (skip-chars-backward " \t\n")))


;;; ppp-sexp

(defun ppp--add-newline-this-sexp ()
  "Add newline this pointed sexp."
  (ppp--skip-spaces-forward) (ppp--debug-ov-move 4)
  (save-restriction
    (save-excursion
      (let ((beg (point))
            (end (progn (and (ppp--forward-sexp) (point))))
            (ppp-optional-newline nil)
            (ppp-tail-newline nil)
            (ppp-indent nil))
        (when (and beg end (< beg end))
          (narrow-to-region beg end)
          (ppp--format-buffer)
          t)))))

(defun ppp--ensure-line-break ()
  "Insert a newline before the next form, keeping inline comments intact."
  (unless (save-excursion
            (skip-chars-forward " \t")
            (or (eobp) (looking-at-p "\\s)\\|[;\n]")))
    (insert "\n")))

(defun ppp--add-newline-after-sexp (nsexp)
  "Add newline after NSEXP.
Return t if scan succeeded and return nil if scan failed."
  (and
   (let ((res (= 0 nsexp)))               ; make RES t when NSEXP is 0
     (dotimes (_ nsexp res)
       (ppp--add-newline-this-sexp)
       (setq res (and (ppp--forward-sexp) (ppp--debug-ov-move 4)))))
   (progn
     (ppp--ensure-line-break)
     t)))

(defun ppp--add-newline-per-sexp (nsexp)
  "Add newline per NSEXP."
  (while (ppp--add-newline-after-sexp nsexp)))

(defun ppp--add-newline-for-let ()
  "Add newline for `let'."
  (and
   (ppp--down-list) (ppp--debug-ov-move 4)
   (progn (save-excursion (ppp--add-newline-per-sexp 1)) t)
   (while (and
           (ppp--down-list) (ppp--debug-ov-move 4)
           (ppp--forward-sexp) (ppp--debug-ov-move 4)
           (prog1 t
             (let ((start (point)))
               (ppp--skip-spaces-forward)
               (unless (eq (char-after) ?\;)
                 (delete-region start (point))
                 (unless (looking-at-p "\\s)") (insert " ")))))
           (ppp--up-list) (ppp--debug-ov-move 4)))))

(defun ppp--add-newline-for-leaf ()
  "Add newline for `leaf', `use-package'."
  (and
   (and
    (ppp--forward-sexp) (ppp--debug-ov-move)
    (ppp--skip-spaces-forward) (ppp--debug-ov-move))
   (let (key)
     (while (let ((sexp (unless (or (eobp) (looking-at-p "\\s)"))
                          (sexp-at-point))))
              (and
               (cond
                ((keywordp sexp)
                 (setq key sexp)
                 (and
                  (prog1 t
                    (delete-region
                     (point)
                     (progn (ppp--skip-spaces-backward) (point))))
                  (ppp--insert "\n") (ppp--debug-ov-move)
                  (ppp--forward-sexp) (ppp--debug-ov-move)
                  (prog1 t
                    (when (memq sexp '(:preface :init :config :mode-hook))
                      (ppp--ensure-line-break) (ppp--debug-ov-move)))))
                (t
                 (cl-case key
                   ((:preface :init :config :mode-hook)
                    (and
                     (ppp--add-newline-after-sexp 1) (ppp--debug-ov-move)))
                   (otherwise
                    (and
                     (ppp--add-newline-this-sexp) (ppp--debug-ov-move)
                     (ppp--forward-sexp) (ppp--debug-ov-move))))))
               (ppp--skip-spaces-forward) (ppp--debug-ov-move)))))))

(defun ppp--add-newline-for-setq ()
  "Add line breaks between variable and value pairs."
  (while (ppp--add-newline-after-sexp 2)))

(defmacro with-ppp--working-buffer (form &rest body)
  "Insert FORM, execute BODY, return `buffer-string'."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (lisp-mode-variables nil)
     (set-syntax-table emacs-lisp-mode-syntax-table)
     (let ((print-escape-newlines ppp-escape-newlines)
           (print-length nil)
           (print-level nil)
           (print-circle t)
           (print-gensym t)
           (print-quoted t))
       (insert (prin1-to-string ,form)))
     (goto-char (point-min))
     (ppp--debug-ov-make)
     (ppp--with-lisp-indent
       (save-excursion ,@body))
     (buffer-substring-no-properties (point-min) (point-max))))

;;;###autoload
(defun ppp-buffer ()
  "Pretty-print Lisp forms in the accessible part of the current buffer.
The variables `ppp-tail-newline' and `ppp-indent' control the final
newline and indentation, respectively."
  (interactive)
  (atomic-change-group
    (goto-char (point-min))
    (ppp--debug-ov-make)
    (ppp--with-lisp-indent
      (ppp--format-buffer))))

;;;###autoload
(defun ppp-region (start end)
  "Pretty-print complete Lisp forms between START and END.
When called interactively, format the active region.  Text outside
the region is unchanged.  Honor `ppp-tail-newline' and `ppp-indent'."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (user-error "No active region")))
  (unless (= start end)
    (save-excursion
      (save-restriction
        (narrow-to-region start end)
        (with-syntax-table emacs-lisp-mode-syntax-table
          (check-parens)
          (ppp-buffer))))))

(defun ppp--format-buffer ()
  "Pretty-print the accessible buffer using the existing debug overlays."
  (goto-char (point-min))
  (let ((ptr -1))
    (while (not (eobp))
      (let* ((op (sexp-at-point))
             (indent (ppp--get-indent op)))
        (cond
         ((and (functionp indent) (not (= ptr (point))))
          (and
           (ppp--forward-sexp) (ppp--debug-ov-move)
           (funcall indent))
          (setq ptr (point)))
         ((and (natnump indent) (not (= ptr (point))))
          (and
           (ppp--forward-sexp) (ppp--debug-ov-move)
           (ppp--add-newline-after-sexp indent))
          (setq ptr (point)))
         ((and (ppp--down-list) (ppp--debug-ov-move))
          (save-excursion
            (backward-char 1) (ppp--debug-ov-move 1)
            (skip-chars-backward "'`#^") (ppp--debug-ov-move 1)
            (when (and (not (bobp)) (memq (char-before) '(?\s ?\t ?\n)))
              (delete-region
               (point)
               (progn (ppp--skip-spaces-backward) (point)))
              (ppp--insert "\n") (ppp--debug-ov-move 1))))
         ((and (ppp--up-list) (ppp--debug-ov-move))
          (skip-syntax-forward ")") (ppp--debug-ov-move)
          (delete-region
           (point)
           (progn (ppp--skip-spaces-forward) (point)))
          (ppp--insert "\n") (ppp--debug-ov-move))
         (t (goto-char (point-max)) (ppp--debug-ov-move))))))
  (goto-char (point-max))
  (delete-region (point) (progn (ppp--skip-spaces-backward) (point)))
  (when ppp-tail-newline (goto-char (point-max)) (ppp--insert "\n"))
  (when ppp-optional-newline (goto-char (point-min)) (ppp-add-newline-after-op))
  (when ppp-indent
    (let ((indent-line-function #'lisp-indent-line)
          (indent-region-function (and (eq indent-line-function #'lisp-indent-line)
                                       indent-region-function))
          ;; Hide the progress messages of `indent-region'.
          (inhibit-message t)
          (message-log-max nil))
      (indent-region (point-min) (point-max)))
    (goto-char (point-min))))

(defun ppp-pp-buffer ()
  "Prettify the current buffer with printed representation of a Lisp object.
`pp-buffer' with debug marker."
  (goto-char (point-min))
  (ppp--debug-ov-make)
  (while (not (eobp))
    ;; (message "%06d" (- (point-max) (point)))
    (cond
     ((and (ppp--down-list) (ppp--debug-ov-move))
      (save-excursion
        (backward-char 1) (ppp--debug-ov-move 1)
        (skip-chars-backward "'`#^") (ppp--debug-ov-move 1)
        (when (and (not (bobp)) (memq (char-before) '(?\s ?\t ?\n)))
          (delete-region
           (point)
           (progn (ppp--skip-spaces-backward) (point)))
          (insert "\n") (ppp--debug-ov-move 1))))
     ((and (ppp--up-list) (ppp--debug-ov-move))
      (skip-syntax-forward ")") (ppp--debug-ov-move)
      (delete-region
       (point)
       (progn (ppp--skip-spaces-forward) (point)))
      (insert ?\n) (ppp--debug-ov-move))
     (t (goto-char (point-max)) (ppp--debug-ov-move))))
  (goto-char (point-min)) (ppp--debug-ov-move)
  (ppp--with-lisp-indent
    (indent-sexp)))

(defun ppp-add-newline-after-op ()
  "Add newline after `ppp-add-newline-after-op-list' sexp."
  (while (not (eobp))
    (cond
     ((and (ppp--down-list) (ppp--debug-ov-move))
      (when (memq (sexp-at-point) ppp-add-newline-after-op-list)
        (save-excursion
          (and (ppp--up-list)
               (not (eq ?\) (char-after)))
               (< (skip-chars-forward "\n") 2)
               (not (eobp))
               (ppp--insert "\n")))))
     ((and (ppp--up-list) (ppp--debug-ov-move))
      (skip-syntax-forward ")") (ppp--debug-ov-move))
     (t (goto-char (point-max)) (ppp--debug-ov-move)))))


;;; String functions

;;;###autoload
(defun ppp-sexp-to-string (form)
  "Output the pretty-printed representation of FORM suitable for objects.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-sexp' to get more info."
  (with-ppp--working-buffer form
    (ppp-buffer)))

;;;###autoload
(defmacro ppp-macroexpand-to-string (form)
  "Output the pretty-printed representation of FORM suitable for macro.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-macroexpand' to get more info."
  `(ppp-sexp-to-string (macroexpand-1 ',form)))

;;;###autoload
(defmacro ppp-macroexpand-all-to-string (form)
  "Output the pretty-printed representation of FORM suitable for macro.
Unlike `ppp-macroexpand', use `macroexpand-all' instead of `macroexpand-1'.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-macroexpand-all' to get more info."
  `(ppp-sexp-to-string (macroexpand-all ',form)))

;;;###autoload
(defun ppp-list-to-string (form)
  "Output the pretty-printed representation of FORM suitable for list.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-list' to get more info."
  (with-ppp--working-buffer form
    (save-excursion
      (and (ppp--down-list) (ppp--add-newline-per-sexp 1)))
    (indent-sexp)
    (when ppp-tail-newline
      (goto-char (point-max)) (ppp--insert "\n"))))

;;;###autoload
(defun ppp-plist-to-string (form)
  "Format FORM with one property and value per line.
The variable `ppp-tail-newline' controls the final newline.
Use ordinary Lisp formatting if FORM is dotted or circular."
  (cond
   ((null form)
    (if ppp-tail-newline "()\n" "()"))
   ((not (ppp--proper-list-p form))
    (ppp-sexp-to-string form))
   (t
    (with-ppp--working-buffer form
      ;; Keep reader labels on the original list and use a temporary
      ;; operator to align property names as arguments.
      (when (looking-at "\\(?:#[0-9]+=\\)?(")
        (save-excursion
          (goto-char (match-end 0))
          (insert "ppp-dummy\n")
          (ppp--add-newline-per-sexp 2))
        (indent-sexp)
        (delete-region
         (progn (ppp--down-list) (point))
         (progn (ppp--forward-sexp) (ppp--skip-spaces-forward) (point))))
      (when ppp-tail-newline (goto-char (point-max)) (insert "\n"))))))

(defun ppp--proper-list-p (object)
  "Return non-nil if OBJECT is a proper list."
  (condition-case nil
      (cl-list-length object)
    (wrong-type-argument nil)))

;;;###autoload
(defun ppp-alist-to-string (form)
  "Output the pretty-printed representation of FORM suitable for alist.
The variable `ppp-tail-newline' controls the final newline.
Preserve FORM as Lisp data if it cannot be converted to a plist."
  (if (and (ppp--proper-list-p form)
           (cl-every #'listp form))
      (ppp-plist-to-string (ppp-alist-to-plist form))
    (ppp-sexp-to-string form)))

;;;###autoload
(defun ppp-symbol-function-to-string (symbol)
  "Output the pretty-printed representation of SYMBOL `symbol-function'.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-symbol-function' to get more info."
  (ppp-sexp-to-string (symbol-function symbol)))

;;;###autoload
(defun ppp-symbol-value-to-string (symbol)
  "Output the pretty-printed representation of SYMBOL `symbol-value'.
The variable `ppp-tail-newline' controls the final newline.
See `ppp-symbol-value' to get more info."
  (ppp-sexp-to-string (symbol-value symbol)))


;;; Princ functions

;;;###autoload
(defun ppp-sexp (form)
  "Output the pretty-printed representation of FORM suitable for objects.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-sexp-to-string form))))

;;;###autoload
(defmacro ppp-macroexpand (form)
  "Output the pretty-printed representation of FORM suitable for macro.
The variable `ppp-tail-newline' controls the final newline."
  `(prog1 nil
     (princ (ppp-macroexpand-to-string ,form))))

;;;###autoload
(defmacro ppp-macroexpand-all (form)
  "Output the pretty-printed representation of FORM suitable for macro.
The variable `ppp-tail-newline' controls the final newline.
Unlike `ppp-macroexpand', use `macroexpand-all' instead of `macroexpand-1'."
  `(prog1 nil
     (princ (ppp-macroexpand-all-to-string ,form))))

;;;###autoload
(defun ppp-list (form)
  "Output the pretty-printed representation of FORM suitable for list.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-list-to-string form))))

;;;###autoload
(defun ppp-plist (form)
  "Output the pretty-printed representation of FORM suitable for plist.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-plist-to-string form))))

;;;###autoload
(defun ppp-alist (form)
  "Output the pretty-printed representation of FORM suitable for alist.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-alist-to-string form))))

;;;###autoload
(defun ppp-symbol-function (symbol)
  "Output `symbol-function' for SYMBOL.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-symbol-function-to-string symbol))))

;;;###autoload
(defun ppp-symbol-value (symbol)
  "Output `symbol-value' for SYMBOL.
The variable `ppp-tail-newline' controls the final newline."
  (prog1 nil
    (princ (ppp-symbol-value-to-string symbol))))

;;;###autoload
(defun ppp-alist-to-plist (alist &optional _notailnewline)
  "Convert ALIST to a plist."
  (cl-mapcan
   (lambda (elm)
     (let ((keyname (prin1-to-string (car elm))))
       (list (intern
              (concat (unless (string-prefix-p ":" keyname) ":") keyname))
             (cdr elm))))
   alist))

(defun ppp--read-macro-form ()
  "Read a Lisp form, offering the active region or form at point."
  (read-from-minibuffer
   "Macro form: "
   (if (use-region-p)
       (buffer-substring-no-properties (region-beginning) (region-end))
     (thing-at-point 'sexp t))
   read-expression-map t 'read-expression-history))

(defun ppp--display-expansion (expansion)
  "Display EXPANSION as formatted and fontified Emacs Lisp."
  (let ((text (ppp-sexp-to-string expansion))
        (buffer (get-buffer-create "*PPP Macro Expansion*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text))
      (unless (derived-mode-p 'emacs-lisp-mode) (emacs-lisp-mode))
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (read-only-mode 1))
    (display-buffer buffer)))

;;;###autoload
(defun ppp-macroexpand-expression (form)
  "Expand a macro call in FORM once and display the result."
  (interactive (list (ppp--read-macro-form)))
  (ppp--display-expansion (macroexpand-1 form)))

;;;###autoload
(defun ppp-macroexpand-all-expression (form)
  "Expand macros throughout FORM and display the result."
  (interactive (list (ppp--read-macro-form)))
  (ppp--display-expansion (macroexpand-all form)))

;;;###autoload
(defun ppp-debug-enabled-p (package &optional level)
  "Return non-nil if PACKAGE logs messages at LEVEL.
LEVEL defaults to :debug.  Consult the current value of
`ppp-minimum-warning-level-alist', just as `ppp-debug' does."
  (let ((level (or level :debug))
        (minimum (alist-get package ppp-minimum-warning-level-alist
                            (alist-get t ppp-minimum-warning-level-alist))))
    (unless (assq level warning-levels)
      (error "Unknown PPP debug level: %S" level))
    (<= (warning-numeric-level minimum) (warning-numeric-level level))))

(defun ppp--log (package options format-message)
  "Log a message for PACKAGE using OPTIONS.
Call FORMAT-MESSAGE to produce the message if its level is enabled."
  (let ((level (or (plist-get options :level) :debug)))
    (when (ppp-debug-enabled-p package level)
      (let ((message-text (funcall format-message))
            (buffer (get-buffer-create
                     (or (plist-get options :buffer)
                         (format ppp-debug-buffer-template package)))))
        (with-current-buffer buffer
          (unless (derived-mode-p 'emacs-lisp-mode) (emacs-lisp-mode))
          (read-only-mode 1)
          (let ((inhibit-read-only t)
                (at-end (= (point) (point-max)))
                (following-windows
                 (cl-remove-if-not
                  (lambda (window) (= (window-point window) (point-max)))
                  (get-buffer-window-list buffer nil t))))
            (save-excursion
              (goto-char (point-max))
              (when (plist-get options :break) (insert "\f\n"))
              (insert (format (cadr (assq level warning-levels))
                              (format warning-type-format package))
                      "\n" message-text)
              (unless (bolp) (insert "\n")))
            (when at-end (goto-char (point-max)))
            (dolist (window following-windows)
              (set-window-point window (point-max)))))
        (when (plist-get options :popup) (display-buffer buffer))
        t))))

;;;###autoload
(defmacro ppp-debug (&rest args)
  "Log a message using ARGS of the form (OPTIONS... PACKAGE FORMAT &rest VALUES).
FORMAT and VALUES are passed to `format' when logging is enabled.

The optional keyword arguments precede PACKAGE.
:level is evaluated at runtime and defaults to :debug.
:buffer sets the log buffer and defaults to `ppp-debug-buffer-template'.
:popup requests that the log buffer be displayed.
:break inserts a page break before the message.
The option `ppp-minimum-warning-level-alist' controls which levels log.

\(fn &key level buffer popup break PACKAGE FORMAT &rest VALUES)"
  (declare (indent defun))
  (let (options)
    (while (keywordp (car args))
      (let ((option (pop args)))
        (unless (memq option '(:level :buffer :popup :break))
          (error "Unknown PPP debug option: %S" option))
        (unless args (error "Missing value for PPP debug option: %S" option))
        (push option options)
        (push (pop args) options)))
    (unless (cdr args) (error "PPP debug requires a package and a format"))
    `(ppp--log ,(car args) (list ,@(nreverse options))
               (lambda () (format ,@(cdr args))))))

(provide 'ppp)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; ppp.el ends here
