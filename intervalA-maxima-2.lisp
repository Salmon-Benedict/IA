#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Functions of intervals in Maxima: powers with interval exponents (X^Y), sqrt,
exp, log, abs, sin, cos, tan, and the constants %pi and %e.
Part of Stewart Breier's interval package.
Written by Claude (an AI).

This file is loaded at the end of intervalA-ops.lisp, which defines the
operators it builds on (ia-expt, interval-p, interval-pair, make-interval).
The numerical work is in intervalsC.lisp.
|#

(in-package :maxima)
(load (merge-pathnames "intervalsC.lisp" *load-truename*))

;;; Constants. %pi and %e have no exact interval form, so they stay symbols
;;; until they meet an interval; then they stand in as the two adjacent doubles
;;; that enclose them (see constant-pair in intervalA-ops.lisp).
(setf *constant-enclosures*
      (list (cons '$%pi (interval-pi-double))
            (cons '$%e  (interval-e-double))))

;;; Helpers

(defun numeric-interval-p (x)
"An interval whose ends are all numbers, inf or minf, or the empty interval.
Intervals with symbols in them, such as interval(a,b), are left alone."
  (and (interval-p x)
       (or (equal (cdr x) '($empty))
           (every (lambda (e) (let ((v (from-max e)))
                                (or (numberp v) (member v '(inf minf)))))
                  (cdr x)))))

(defun usable-operand-p (x)
"A numeric interval, a number, or a known constant."
  (or (numeric-interval-p x) (numberp (from-max x)) (constant-pair x)))

(defun apply-interval-fn (fn x)
"Apply the library function FN (lo hi) to the operand x; the result is an
interval, or the empty interval when FN returns nil."
  (let* ((p (interval-pair x))
         (r (funcall fn (first p) (second p))))
    (make-interval (first r) (second r))))

;;; Functions of one argument: sin, cos, tan, log, abs
;;; Each hook takes over Maxima's own simplifier only for a numeric interval,
;;; and otherwise passes the call to the original simplifier unchanged.

(defmacro def-ia-function (name op fn)
  `(progn
     (unless (get ',op 'ia-original-operators)
       (setf (get ',op 'ia-original-operators) (get ',op 'operators)))
     (defun ,name (x w z)
       (with-bigfloat-ends
       (let* ((args (if z
                        (cdr x)
                        (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
              (arg (first args)))
         (cond ((and args (null (rest args)) (numeric-interval-p arg))
                (apply-interval-fn #',fn arg))
               ;; interval(a,b) with symbols: leave it as typed
               ((and args (null (rest args)) (interval-p arg))
                (list '(,op simp) arg))
               (t (funcall (get ',op 'ia-original-operators) x w z))))))
     (setf (get ',op 'operators) ',name)))

(def-ia-function ia-sin %sin interval-sin)
(def-ia-function ia-cos %cos interval-cos)
(def-ia-function ia-tan %tan interval-tan)
(def-ia-function ia-log %log interval-log)
(def-ia-function ia-abs mabs interval-abs)

;;; Powers: sqrt(X) and exp(X) arrive here too, as X^(1/2) and %e^X.

(defun ia-expt-2 (x w z)
"
- Same arguments as ia-expt: x is ((mexpt) base power); z says whether they
  are already simplified.
- %e^interval is exp.
- A number or interval raised to an interval (or to %pi, %e) is X^Y, by the
  library's interval-interval.
- A fractional number power of an interval is a point exponent, so 1/2 is sqrt.
- A whole-number power of a numeric interval goes to ia-expt (exact).
- Anything else, such as interval(1,2)^x or interval(a,b)^2, stays as typed.
"
  (with-bigfloat-ends
  (let* ((args (if z
                   (cdr x)
                   (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
         (base (first args))
         (power (second args)))
    (cond ((and (eq base '$%e) (numeric-interval-p power))
           (apply-interval-fn #'interval-exp power))
          ((and (usable-operand-p base) (usable-operand-p power)
                (or (interval-p base) (interval-p power))
                (not (and (interval-p base) (integerp power))))
           ;; An interval exponent goes to the library's interval-interval.
           ;; A fractional number, such as 1/2 from sqrt, goes to
           ;; interval-interval-tight, which gives exact roots: (4 9) with 1/2
           ;; is (2 3). A point exponent never meets 0^0 (0 is a whole number).
           (let* ((bp (interval-pair base))
                  (pp (interval-pair power))
                  (r (funcall (if (rationalp (from-max power))
                                  #'interval-interval-tight
                                  #'interval-interval)
                              (first bp) (second bp) (first pp) (second pp))))
             (make-interval (first r) (second r))))
          ;; whole-number power of a numeric interval: exact (interval-expt)
          ((and (numeric-interval-p base) (integerp power))
           (ia-expt x w z))
          (t (simpexpt x w z))))))

(setf (get 'mexpt 'operators) 'ia-expt-2)
