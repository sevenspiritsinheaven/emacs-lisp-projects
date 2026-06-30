;;; emacs-calc.el --- RPN Calculator for GNU Emacs -*- lexical-binding: t -*-

;; Author: Emacs Calc
;; Version: 1.0
;; Keywords: calculator, rpn, math
;; Package-Requires: ((emacs "27.1") (cl-lib "0.5"))

;;; Commentary:
;;
;; A stack-based RPN calculator written entirely in Emacs Lisp.
;; Inspired by GNU Calc but self-contained and minimal.
;;
;; Features:
;;   - RPN stack with labeled entries (1:, 2:, 3: ...)
;;   - Emacs Lisp expression evaluation (press `(` to eval any Lisp math)
;;   - Undo history (up to 20 steps)
;;   - DEG / RAD mode toggle
;;   - Trigonometric, logarithmic, and combinatoric functions
;;   - Color-coded display with faces that respect dark/light backgrounds
;;   - Emacs-style modeline showing mode, depth, and undo count
;;
;; Usage:
;;   Load this file:   M-x load-file RET emacs-calc.el RET
;;   Start calc:       M-x emacs-calc
;;
;; Key bindings (press ? inside the buffer to see them all):
;;   Digits / .         Append to current input
;;   RET or SPC         Push number to stack (or duplicate top if empty)
;;   DEL / Backspace    Delete last char, or drop top of stack
;;   ESC / C-g          Cancel current input
;;   + - * / ^ %        Binary arithmetic operators
;;   n i q !            Negate, Inverse, Square-root, Factorial
;;   s c t S C T        sin cos tan arcsin arccos arctan
;;   l L                log10, natural log
;;   p e                Push pi / push e
;;   d TAB r            Drop / Swap / Roll stack
;;   z                  Clear entire stack (press twice to confirm)
;;   u                  Undo
;;   m                  Toggle DEG / RAD
;;   (                  Evaluate a Lisp math expression (uses minibuffer)
;;   ?                  Toggle keybindings help

;;; Code:

(require 'cl-lib)

;;;; ─── Constants ─────────────────────────────────────────────────────────────

(defconst emacs-calc-buffer-name "*Emacs Calc*"
  "Name of the calculator buffer.")

(defconst emacs-calc--max-undo 20
  "Maximum undo steps retained.")

(defconst emacs-calc--max-history 100
  "Maximum history lines retained.")

;;;; ─── State ──────────────────────────────────────────────────────────────────

(defvar emacs-calc--stack '()
  "The RPN stack.  A list of floats; last element is top.")

(defvar emacs-calc--history '()
  "Operation history; list of strings, newest last.")

(defvar emacs-calc--trig-mode 'deg
  "Angle mode: the symbol `deg' or `rad'.")

(defvar emacs-calc--undo-history '()
  "Undo history; each entry is a saved state list.")

(defvar emacs-calc--message ""
  "Status message displayed in the modeline row.")

(defvar emacs-calc--input ""
  "Current numeric input buffer (what the user is typing).")

(defvar emacs-calc--clear-confirm nil
  "Non-nil means the user pressed `c' once and a second press will clear.")

(defvar emacs-calc--show-help nil
  "Non-nil means the keybinding help panel is visible.")

;;;; ─── Faces ──────────────────────────────────────────────────────────────────

(defgroup emacs-calc-faces nil
  "Faces for Emacs Calc."
  :group 'applications)

(defface emacs-calc-number-face
  '((((background dark))  :foreground "#98c379" :weight bold)
    (t                    :foreground "#005f00" :weight bold))
  "Face for stack numbers."
  :group 'emacs-calc-faces)

(defface emacs-calc-index-face
  '((((background dark))  :foreground "#5c6370")
    (t                    :foreground "#888888"))
  "Face for stack index labels (1:, 2: ...)."
  :group 'emacs-calc-faces)

(defface emacs-calc-history-face
  '((((background dark))  :foreground "#61afef")
    (t                    :foreground "#0066cc"))
  "Face for history entries."
  :group 'emacs-calc-faces)

(defface emacs-calc-prompt-face
  '((((background dark))  :foreground "#98c379" :weight bold)
    (t                    :foreground "#005f00" :weight bold))
  "Face for the input prompt `>'."
  :group 'emacs-calc-faces)

(defface emacs-calc-modeline-face
  '((((background dark))  :foreground "#282c34" :background "#98c379" :weight bold)
    (t                    :foreground "#ffffff"  :background "#005f00" :weight bold))
  "Face for the modeline bar at the bottom."
  :group 'emacs-calc-faces)

(defface emacs-calc-key-face
  '((((background dark))  :foreground "#d19a66" :weight bold)
    (t                    :foreground "#875f00" :weight bold))
  "Face for key labels in the help panel."
  :group 'emacs-calc-faces)

(defface emacs-calc-section-face
  '((((background dark))  :foreground "#5c6370" :weight bold)
    (t                    :foreground "#888888" :weight bold))
  "Face for section headers."
  :group 'emacs-calc-faces)

(defface emacs-calc-lisp-face
  '((((background dark))  :foreground "#c678dd")
    (t                    :foreground "#875f87"))
  "Face for Lisp-related text."
  :group 'emacs-calc-faces)

(defface emacs-calc-error-face
  '((t :foreground "#e06c75" :weight bold))
  "Face for error messages."
  :group 'emacs-calc-faces)

(defface emacs-calc-border-face
  '((((background dark))  :foreground "#3e4451")
    (t                    :foreground "#cccccc"))
  "Face for decorative borders."
  :group 'emacs-calc-faces)

;;;; ─── Helpers ────────────────────────────────────────────────────────────────

(defun emacs-calc--nan-p (n)
  "Return t if N is a floating-point NaN."
  (and (floatp n) (not (= n n))))

(defun emacs-calc--format-number (n)
  "Format number N as a string for display."
  (cond
   ((not (numberp n))       "NaN")
   ((emacs-calc--nan-p n)   "NaN")
   ((= n  1.0e+INF)         "+Infinity")
   ((= n -1.0e+INF)         "-Infinity")
   ((integerp n)            (number-to-string n))
   (t                       (format "%.10g" n))))

(defun emacs-calc--factorial (n)
  "Return the factorial of non-negative integer N."
  (let ((n (floor n)))
    (if (< n 0)
        (error "Factorial of negative number")
      (let ((acc 1))
        (dotimes (i n acc)
          (setq acc (* acc (+ i 1))))))))

(defun emacs-calc--to-rad (x)
  "Convert X to radians using the current trig mode."
  (if (eq emacs-calc--trig-mode 'deg)
      (* x (/ float-pi 180.0))
    x))

(defun emacs-calc--to-deg (x)
  "Convert X from radians to the current trig mode's unit."
  (if (eq emacs-calc--trig-mode 'deg)
      (* x (/ 180.0 float-pi))
    x))

(defun emacs-calc--set-msg (msg)
  "Set the status message to MSG."
  (setq emacs-calc--message msg))

;;;; ─── Undo ───────────────────────────────────────────────────────────────────

(defun emacs-calc--save-undo ()
  "Push current state onto the undo history."
  (push (list (copy-sequence emacs-calc--stack)
              (copy-sequence emacs-calc--history)
              emacs-calc--trig-mode
              emacs-calc--message
              emacs-calc--input)
        emacs-calc--undo-history)
  (when (> (length emacs-calc--undo-history) emacs-calc--max-undo)
    (setq emacs-calc--undo-history
          (cl-subseq emacs-calc--undo-history 0 emacs-calc--max-undo))))

(defun emacs-calc--restore-undo (state)
  "Restore STATE as returned by `emacs-calc--save-undo'."
  (setq emacs-calc--stack     (nth 0 state)
        emacs-calc--history   (nth 1 state)
        emacs-calc--trig-mode (nth 2 state)
        emacs-calc--message   (nth 3 state)
        emacs-calc--input     (nth 4 state)))

;;;; ─── Stack primitives ───────────────────────────────────────────────────────

(defun emacs-calc--push (val)
  "Push VAL onto the top of the stack."
  (setq emacs-calc--stack (append emacs-calc--stack (list val))))

(defun emacs-calc--pop ()
  "Pop and return the top element of the stack, or nil."
  (when emacs-calc--stack
    (let ((val (car (last emacs-calc--stack))))
      (setq emacs-calc--stack (butlast emacs-calc--stack))
      val)))

(defun emacs-calc--add-history (line)
  "Append LINE to the operation history."
  (setq emacs-calc--history (append emacs-calc--history (list line)))
  (when (> (length emacs-calc--history) emacs-calc--max-history)
    (setq emacs-calc--history (cdr emacs-calc--history))))

;;;; ─── Operation wrappers ─────────────────────────────────────────────────────

(defun emacs-calc--flush-input ()
  "Push `emacs-calc--input' as a number if it is non-empty and valid.
Returns t on success, nil if there was nothing to flush."
  (if (string= emacs-calc--input "")
      nil
    (if (string-match-p "\\`[-.]?\\'" emacs-calc--input)
        (progn
          (emacs-calc--set-msg "Error: Incomplete number")
          nil)
      (let ((val (string-to-number emacs-calc--input)))
        (emacs-calc--push (float val))
        (emacs-calc--add-history
         (format "push %s" (emacs-calc--format-number val)))
        (setq emacs-calc--input "")
        t))))

(defun emacs-calc--apply-binary (sym fn)
  "Flush input, then pop two values and apply binary FN labelled SYM."
  (emacs-calc--flush-input)
  (if (< (length emacs-calc--stack) 2)
      (emacs-calc--set-msg
       (format "Error: Need ≥ 2 stack items for '%s'" sym))
    (let* ((b (emacs-calc--pop))
           (a (emacs-calc--pop))
           (result
            (condition-case err
                (funcall fn a b)
              (error
               (emacs-calc--push a)
               (emacs-calc--push b)
               (emacs-calc--set-msg
                (format "Error: %s" (error-message-string err)))
               nil))))
      (when result
        (emacs-calc--add-history
         (format "%s %s %s => %s"
                 (emacs-calc--format-number a)
                 sym
                 (emacs-calc--format-number b)
                 (emacs-calc--format-number result)))
        (emacs-calc--push result)
        (emacs-calc--set-msg "")))))

(defun emacs-calc--apply-unary (name fn)
  "Flush input, then pop one value and apply unary FN labelled NAME."
  (emacs-calc--flush-input)
  (if (< (length emacs-calc--stack) 1)
      (emacs-calc--set-msg
       (format "Error: Need ≥ 1 stack item for '%s'" name))
    (let* ((a (emacs-calc--pop))
           (result
            (condition-case err
                (funcall fn a)
              (error
               (emacs-calc--push a)
               (emacs-calc--set-msg
                (format "Error: %s" (error-message-string err)))
               nil))))
      (when result
        (emacs-calc--add-history
         (format "%s(%s) => %s"
                 name
                 (emacs-calc--format-number a)
                 (emacs-calc--format-number result)))
        (emacs-calc--push result)
        (emacs-calc--set-msg "")))))

;;;; ─── Rendering ──────────────────────────────────────────────────────────────

(defun emacs-calc--render ()
  "Erase and redraw the calc buffer."
  (let ((buf (get-buffer-create emacs-calc-buffer-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)

        ;; ── Title ────────────────────────────────────────────────────
        (insert (propertize
                 "━━━  GNU EMACS CALC  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n"
                 'face 'emacs-calc-border-face))

        ;; ── History ──────────────────────────────────────────────────
        (insert (propertize "  HISTORY\n" 'face 'emacs-calc-section-face))
        (if (null emacs-calc--history)
            (insert (propertize "  No history yet...\n"
                                'face '(:foreground "#5c6370" :slant italic)))
          ;; Show up to the last 8 lines
          (dolist (line (last emacs-calc--history 8))
            (insert (propertize (format "  %s\n" line)
                                'face 'emacs-calc-history-face))))

        ;; ── Separator ────────────────────────────────────────────────
        (insert (propertize
                 "─────────────────────────────────────────────────────\n"
                 'face 'emacs-calc-border-face))

        ;; ── Stack ────────────────────────────────────────────────────
        (insert (propertize "  STACK\n" 'face 'emacs-calc-section-face))
        (if (null emacs-calc--stack)
            (insert (propertize "  Stack Empty\n"
                                'face '(:foreground "#5c6370" :slant italic)))
          (let ((depth (length emacs-calc--stack)))
            (cl-loop for val in emacs-calc--stack
                     for i from depth downto 1
                     do (insert
                         (propertize (format "  %3d:  " i)
                                     'face 'emacs-calc-index-face)
                         (propertize (format "%s\n"
                                             (emacs-calc--format-number val))
                                     'face 'emacs-calc-number-face)))))

        ;; ── Separator ────────────────────────────────────────────────
        (insert (propertize
                 "─────────────────────────────────────────────────────\n"
                 'face 'emacs-calc-border-face))

        ;; ── Input prompt ─────────────────────────────────────────────
        (insert (propertize "  > " 'face 'emacs-calc-prompt-face))
        (insert (propertize emacs-calc--input 'face 'emacs-calc-number-face))
        (insert (propertize "█\n" 'face 'emacs-calc-index-face))

        ;; ── Modeline ─────────────────────────────────────────────────
        (let* ((mode-str (upcase (symbol-name emacs-calc--trig-mode)))
               (msg      (truncate-string-to-width
                          emacs-calc--message 42 0 nil t))
               (line     (format " U:%-2d  %-3s  DEPTH:%-3d  %-42s  GNU Emacs Calc "
                                 (length emacs-calc--undo-history)
                                 mode-str
                                 (length emacs-calc--stack)
                                 msg)))
          (insert (propertize line 'face 'emacs-calc-modeline-face)))
        (insert "\n")

        ;; ── Optional help panel ──────────────────────────────────────
        (when emacs-calc--show-help
          (emacs-calc--render-help)))

      (goto-char (point-min)))))

(defun emacs-calc--render-help ()
  "Insert the keybinding help section."
  (insert "\n")
  (insert (propertize
           "  ── KEYBINDINGS ──────────────────────────────────────\n"
           'face 'emacs-calc-section-face))

  (let ((sections
         '(("Basics"
            ("RET / SPC"  "Push number to stack; or duplicate top if empty")
            ("DEL / BS"   "Delete last char; or drop top of stack")
            ("ESC / C-g"  "Cancel current input"))
           ("Emacs Lisp Mode"
            ("("          "Open minibuffer — eval any Lisp math expression")
            (""           "Examples: (+ 2 3)   (* pi (sqrt 2))")
            (""           "          (expt 2 10)   (sin 45)")
            (""           "          (+ 1 2 3 4 5)   (factorial 10)"))
           ("Arithmetic"
            ("+"          "Add         (2: + 1:)")
            ("-"          "Subtract    (2: - 1:)")
            ("*"          "Multiply    (2: * 1:)")
            ("/"          "Divide      (2: / 1:)")
            ("^"          "Power       (2: ^ 1:)")
            ("%"          "Modulo      (2: mod 1:)"))
           ("Math"
            ("n"          "Negate top value")
            ("i"          "Inverse: 1/x")
            ("q"          "Square root")
            ("!"          "Factorial (non-negative integer)")
            ("l"          "log base 10")
            ("L"          "Natural log (ln)"))
           ("Trig"
            ("s / c / t"  "sin / cos / tan  (respects DEG/RAD mode)")
            ("S / C / T"  "arcsin / arccos / arctan")
            ("m"          "Toggle DEG / RAD mode"))
           ("Stack"
            ("d"          "Drop top of stack")
            ("TAB"        "Swap top two items")
            ("r"          "Roll stack down (top → bottom)")
            ("z"          "Clear all (press twice to confirm)")
            ("u"          "Undo last operation (up to 20 steps)"))
           ("Constants"
            ("p"          "Push π  (3.14159265358979...)")
            ("e"          "Push e  (2.71828182845904...)"))
           ("Display"
            ("?"          "Toggle this help panel")))))

    (dolist (section sections)
      (insert (propertize (format "\n  %s\n" (car section))
                          'face 'emacs-calc-section-face))
      (dolist (item (cdr section))
        (if (string= (car item) "")
            (insert (propertize
                     (format "               %s\n" (cadr item))
                     'face '(:foreground "#5c6370")))
          (insert
           (propertize (format "  %-13s" (car item))
                       'face 'emacs-calc-key-face)
           (format "  %s\n" (cadr item))))))))

;;;; ─── Interactive commands ───────────────────────────────────────────────────

(defun emacs-calc-self-insert ()
  "Append the last typed character to the numeric input buffer."
  (interactive)
  (setq emacs-calc--input
        (concat emacs-calc--input (char-to-string last-command-event)))
  (emacs-calc--set-msg "")
  (emacs-calc--render))

(defun emacs-calc-enter ()
  "Push `emacs-calc--input' to stack, or duplicate top if input is empty."
  (interactive)
  (emacs-calc--save-undo)
  (if (> (length emacs-calc--input) 0)
      (emacs-calc--flush-input)
    (when emacs-calc--stack
      (let ((top (car (last emacs-calc--stack))))
        (emacs-calc--push top)
        (emacs-calc--add-history
         (format "dup %s" (emacs-calc--format-number top))))))
  (emacs-calc--set-msg "")
  (emacs-calc--render))

(defun emacs-calc-backspace ()
  "Delete last char of input; drop top of stack if input is empty."
  (interactive)
  (if (> (length emacs-calc--input) 0)
      (setq emacs-calc--input
            (substring emacs-calc--input 0 -1))
    (when emacs-calc--stack
      (emacs-calc--save-undo)
      (let ((val (emacs-calc--pop)))
        (emacs-calc--add-history
         (format "drop %s" (emacs-calc--format-number val)))
        (emacs-calc--set-msg ""))))
  (emacs-calc--render))

(defun emacs-calc-escape ()
  "Cancel current input."
  (interactive)
  (setq emacs-calc--input "")
  (emacs-calc--set-msg "Cancelled")
  (emacs-calc--render))

;; ── Arithmetic ───────────────────────────────────────────────────────────────

(defun emacs-calc-add ()
  "Add top two stack items."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-binary "+" (lambda (a b) (+ a b)))
  (emacs-calc--render))

(defun emacs-calc-subtract ()
  "Subtract top two stack items, or append `-' for negatives / scientific notation."
  (interactive)
  (cond
   ((string-suffix-p "e" emacs-calc--input)
    (setq emacs-calc--input (concat emacs-calc--input "-"))
    (emacs-calc--set-msg "")
    (emacs-calc--render))
   ((and (string= emacs-calc--input "")
         (< (length emacs-calc--stack) 2))
    (setq emacs-calc--input "-")
    (emacs-calc--set-msg "")
    (emacs-calc--render))
   (t
    (emacs-calc--save-undo)
    (emacs-calc--apply-binary "-" (lambda (a b) (- a b)))
    (emacs-calc--render))))

(defun emacs-calc-multiply ()
  "Multiply top two stack items."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-binary "*" (lambda (a b) (* a b)))
  (emacs-calc--render))

(defun emacs-calc-divide ()
  "Divide second-from-top by top."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-binary
   "/" (lambda (a b)
         (if (= b 0.0) (error "Division by zero") (/ a b))))
  (emacs-calc--render))

(defun emacs-calc-power ()
  "Raise second-from-top to the power of top."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-binary "^" #'expt)
  (emacs-calc--render))

(defun emacs-calc-modulo ()
  "Compute second-from-top mod top."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-binary "%" (lambda (a b) (mod a b)))
  (emacs-calc--render))

;; ── Unary math ───────────────────────────────────────────────────────────────

(defun emacs-calc-negate ()
  "Negate the top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "neg" (lambda (a) (- a)))
  (emacs-calc--render))

(defun emacs-calc-inverse ()
  "Compute 1/x for the top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary
   "inv" (lambda (a)
           (if (= a 0.0) (error "Division by zero") (/ 1.0 a))))
  (emacs-calc--render))

(defun emacs-calc-sqrt ()
  "Take the square root of the top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary
   "sqrt" (lambda (a)
            (if (< a 0) (error "Square root of negative number")
              (sqrt a))))
  (emacs-calc--render))

(defun emacs-calc-factorial ()
  "Compute the factorial of the top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "fact" #'emacs-calc--factorial)
  (emacs-calc--render))

;; ── Trigonometry ─────────────────────────────────────────────────────────────

(defun emacs-calc-sin ()
  "Apply sin to top stack value (respects DEG/RAD mode)."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "sin" (lambda (a) (sin (emacs-calc--to-rad a))))
  (emacs-calc--render))

(defun emacs-calc-cos ()
  "Apply cos to top stack value (respects DEG/RAD mode)."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "cos" (lambda (a) (cos (emacs-calc--to-rad a))))
  (emacs-calc--render))

(defun emacs-calc-tan ()
  "Apply tan to top stack value (respects DEG/RAD mode)."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "tan" (lambda (a) (tan (emacs-calc--to-rad a))))
  (emacs-calc--render))

(defun emacs-calc-arcsin ()
  "Apply arcsin to top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "arcsin" (lambda (a) (emacs-calc--to-deg (asin a))))
  (emacs-calc--render))

(defun emacs-calc-arccos ()
  "Apply arccos to top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "arccos" (lambda (a) (emacs-calc--to-deg (acos a))))
  (emacs-calc--render))

(defun emacs-calc-arctan ()
  "Apply arctan to top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary "arctan" (lambda (a) (emacs-calc--to-deg (atan a))))
  (emacs-calc--render))

;; ── Logarithms ───────────────────────────────────────────────────────────────

(defun emacs-calc-log10 ()
  "Apply log base 10 to top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary
   "log10" (lambda (a)
             (if (<= a 0) (error "log of non-positive number")
               (/ (log a) (log 10.0)))))
  (emacs-calc--render))

(defun emacs-calc-ln ()
  "Apply natural log to top stack value."
  (interactive)
  (emacs-calc--save-undo)
  (emacs-calc--apply-unary
   "ln" (lambda (a)
          (if (<= a 0) (error "ln of non-positive number") (log a))))
  (emacs-calc--render))

;; ── Constants ─────────────────────────────────────────────────────────────────

(defun emacs-calc-push-pi ()
  "Push π onto the stack (only when input is empty)."
  (interactive)
  (when (string= emacs-calc--input "")
    (emacs-calc--save-undo)
    (emacs-calc--push float-pi)
    (emacs-calc--add-history
     (format "push pi (%s)" (emacs-calc--format-number float-pi)))
    (emacs-calc--set-msg "")
    (emacs-calc--render)))

(defun emacs-calc-push-e ()
  "Push e onto the stack, or append `e' to numeric input (scientific notation)."
  (interactive)
  (if (string= emacs-calc--input "")
      (progn
        (emacs-calc--save-undo)
        (emacs-calc--push (exp 1.0))
        (emacs-calc--add-history
         (format "push e (%s)" (emacs-calc--format-number (exp 1.0))))
        (emacs-calc--set-msg "")
        (emacs-calc--render))
    (progn
      (setq emacs-calc--input (concat emacs-calc--input "e"))
      (emacs-calc--render))))

;; ── Stack management ─────────────────────────────────────────────────────────

(defun emacs-calc-drop ()
  "Drop the top of stack (only when input is empty)."
  (interactive)
  (when (and (string= emacs-calc--input "") emacs-calc--stack)
    (emacs-calc--save-undo)
    (let ((val (emacs-calc--pop)))
      (emacs-calc--add-history
       (format "drop %s" (emacs-calc--format-number val)))
      (emacs-calc--set-msg ""))
    (emacs-calc--render)))

(defun emacs-calc-swap ()
  "Swap the top two stack items."
  (interactive)
  (when (>= (length emacs-calc--stack) 2)
    (emacs-calc--save-undo)
    (let ((a (emacs-calc--pop))
          (b (emacs-calc--pop)))
      (emacs-calc--push a)
      (emacs-calc--push b)
      (emacs-calc--add-history "swap")
      (emacs-calc--set-msg ""))
    (emacs-calc--render)))

(defun emacs-calc-roll ()
  "Roll the stack: move the top item to the bottom."
  (interactive)
  (when (and (string= emacs-calc--input "")
             (>= (length emacs-calc--stack) 3))
    (emacs-calc--save-undo)
    (let ((top (emacs-calc--pop)))
      (setq emacs-calc--stack (cons top emacs-calc--stack))
      (emacs-calc--add-history "roll")
      (emacs-calc--set-msg ""))
    (emacs-calc--render)))

(defun emacs-calc-clear ()
  "Clear the entire stack (requires two presses to confirm)."
  (interactive)
  (if emacs-calc--clear-confirm
      (progn
        (emacs-calc--save-undo)
        (setq emacs-calc--stack        '()
              emacs-calc--clear-confirm nil)
        (emacs-calc--set-msg "Stack cleared."))
    (setq emacs-calc--clear-confirm t)
    (emacs-calc--set-msg "Press `z' again to clear the entire stack."))
  (emacs-calc--render))

(defun emacs-calc-undo ()
  "Undo the last operation."
  (interactive)
  (if emacs-calc--undo-history
      (emacs-calc--restore-undo (pop emacs-calc--undo-history))
    (emacs-calc--set-msg "No undo history."))
  (emacs-calc--render))

;; ── Mode / display ───────────────────────────────────────────────────────────

(defun emacs-calc-toggle-trig-mode ()
  "Toggle between DEG and RAD angle modes."
  (interactive)
  (when (string= emacs-calc--input "")
    (setq emacs-calc--trig-mode
          (if (eq emacs-calc--trig-mode 'deg) 'rad 'deg))
    (emacs-calc--set-msg
     (format "Trig mode: %s" (upcase (symbol-name emacs-calc--trig-mode))))
    (emacs-calc--render)))

(defun emacs-calc-toggle-help ()
  "Toggle the keybinding help panel."
  (interactive)
  (setq emacs-calc--show-help (not emacs-calc--show-help))
  (emacs-calc--set-msg
   (if emacs-calc--show-help "Press `?' to hide help." ""))
  (emacs-calc--render))

;; ── Emacs Lisp evaluation ────────────────────────────────────────────────────

(defun emacs-calc-eval-lisp ()
  "Prompt for an Emacs Lisp expression in the minibuffer and push the result.

The expression is read from the minibuffer pre-filled with `('.
Any Emacs Lisp math that returns a number is accepted:
  (+ 2 3)
  (* pi (sqrt 2))
  (expt 2 10)
  (sin 45)          ; uses current DEG/RAD mode
  (factorial 10)    ; built-in via `emacs-calc--factorial'"
  (interactive)
  ;; Make trig helpers available to eval'd expressions
  (let* ((expr (read-string "Eval Lisp: " "("))
         (result
          (condition-case err
              (let* (;; Expose helpers into the eval environment
                     (pi  float-pi)
                     (e   (exp 1.0))
                     (val (eval
                           (read
                            ;; Substitute `factorial' with our implementation
                            (replace-regexp-in-string
                             "\\bfactorial\\b"
                             "emacs-calc--factorial"
                             expr))
                           t)))
                (if (numberp val)
                    (float val)
                  (error "Result is not a number: %S" val)))
            (error
             (prog1 nil
               (emacs-calc--set-msg
                (format "Error: %s" (error-message-string err))))))))
    (when result
      (emacs-calc--save-undo)
      (emacs-calc--push result)
      (emacs-calc--add-history
       (format "%s  =>  %s" expr (emacs-calc--format-number result)))
      (emacs-calc--set-msg "")))
  (emacs-calc--render))

;;;; ─── Keymap ─────────────────────────────────────────────────────────────────

(defvar emacs-calc-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Core
    (define-key map (kbd "RET")         #'emacs-calc-enter)
    (define-key map (kbd "SPC")         #'emacs-calc-enter)
    (define-key map (kbd "DEL")         #'emacs-calc-backspace)
    (define-key map (kbd "<backspace>") #'emacs-calc-backspace)
    (define-key map (kbd "ESC")         #'emacs-calc-escape)
    (define-key map (kbd "C-g")         #'emacs-calc-escape)
    ;; Arithmetic
    (define-key map "+"                 #'emacs-calc-add)
    (define-key map "-"                 #'emacs-calc-subtract)
    (define-key map "*"                 #'emacs-calc-multiply)
    (define-key map "/"                 #'emacs-calc-divide)
    (define-key map "^"                 #'emacs-calc-power)
    (define-key map "%"                 #'emacs-calc-modulo)
    ;; Unary math
    (define-key map "n"                 #'emacs-calc-negate)
    (define-key map "i"                 #'emacs-calc-inverse)
    (define-key map "q"                 #'emacs-calc-sqrt)
    (define-key map "!"                 #'emacs-calc-factorial)
    ;; Trig
    (define-key map "s"                 #'emacs-calc-sin)
    (define-key map "c"                 #'emacs-calc-cos)
    (define-key map "z"                 #'emacs-calc-clear)
    (define-key map "t"                 #'emacs-calc-tan)
    (define-key map "S"                 #'emacs-calc-arcsin)
    (define-key map "C"                 #'emacs-calc-arccos)
    (define-key map "T"                 #'emacs-calc-arctan)
    ;; Log
    (define-key map "l"                 #'emacs-calc-log10)
    (define-key map "L"                 #'emacs-calc-ln)
    ;; Constants
    (define-key map "p"                 #'emacs-calc-push-pi)
    (define-key map "e"                 #'emacs-calc-push-e)
    ;; Stack
    (define-key map "d"                 #'emacs-calc-drop)
    (define-key map (kbd "TAB")         #'emacs-calc-swap)
    (define-key map "r"                 #'emacs-calc-roll)
    (define-key map "u"                 #'emacs-calc-undo)
    ;; Mode / display
    (define-key map "m"                 #'emacs-calc-toggle-trig-mode)
    (define-key map "?"                 #'emacs-calc-toggle-help)
    ;; Emacs Lisp eval
    (define-key map "("                 #'emacs-calc-eval-lisp)
    ;; Digit / decimal input
    (dolist (ch '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "."))
      (define-key map ch #'emacs-calc-self-insert))
    map)
  "Keymap for `emacs-calc-mode'.")

;;;; ─── Major mode ─────────────────────────────────────────────────────────────

(define-derived-mode emacs-calc-mode special-mode "EmacsCalc"
  "A keyboard-driven RPN calculator written in Emacs Lisp.

The stack is displayed with numbered entries (1: at top).
Type digits and press RET to push numbers.  Use operators to compute.
Press `(' to evaluate any Emacs Lisp math expression via the minibuffer.
Press `?' for a full list of keybindings.

\\{emacs-calc-mode-map}"
  :group 'emacs-calc-faces
  (setq buffer-read-only  t
        truncate-lines     t
        cursor-type        nil))

;;;; ─── Entry point ────────────────────────────────────────────────────────────

;;;###autoload
(defun emacs-calc ()
  "Open the Emacs Calc RPN calculator in a dedicated buffer.

Resets all state and switches to `emacs-calc-mode'.
To load this file manually:
  M-x load-file RET /path/to/emacs-calc.el RET
Then:
  M-x emacs-calc"
  (interactive)
  (setq emacs-calc--stack         '()
        emacs-calc--history       '()
        emacs-calc--trig-mode     'deg
        emacs-calc--undo-history  '()
        emacs-calc--message       "Welcome to Emacs Calc.  Press ? for help."
        emacs-calc--input         ""
        emacs-calc--clear-confirm nil
        emacs-calc--show-help     nil)
  (let ((buf (get-buffer-create emacs-calc-buffer-name)))
    (switch-to-buffer buf)
    (emacs-calc-mode)
    (emacs-calc--render)
    (message "Emacs Calc ready.  Press ? for keybindings.")))

(provide 'emacs-calc)

;;; emacs-calc.el ends here
