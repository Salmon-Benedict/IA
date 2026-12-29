#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Functions of intervals in Maxima: powers with interval exponents (X^Y), sqrt,
exp, log, abs, the trigonometric and hyperbolic functions and their inverses,
floor, ceiling, signum, max, min, atan2, the constants %pi and %e, and the
other IEEE 1788 operations as named functions (interval_mid, interval_subset,
interval_from_text, ...).
Part of Stewart Breier's interval package.
Written by Claude (an AI).

This file is loaded at the end of intervalA-ops.cld.lisp, which defines the
operators it builds on (ia-expt, interval-p, interval-pair, make-interval).
The numerical work is in intervalsC.cld.lisp.
|#

(in-package :maxima)
(unless (fboundp 'interval-add-tight)
  (load (merge-pathnames "ia.cld.lisp" *load-truename*)))

;;; Constants. %pi and %e have no exact interval form, so they stay symbols
;;; until they meet an interval; then they stand in as the two adjacent doubles
;;; that enclose them (see constant-pair in intervalA-ops.cld.lisp).
(setf *constant-enclosures*
      (list (cons '$%pi (interval-pi-double))
            (cons '$%e  (interval-e-double))))

;;; Helpers

(defun numeric-interval-p (x)
"An interval whose ends are all numbers, inf or minf (decorated or not), or
the empty interval, or NaI (not ia(x) with one argument, kept as typed)."
  (numeric-ends-p x))

(defun as-interval (x)
"emptyset (while interval_empty_form is emptyset) as the empty interval;
anything else unchanged."
  (if (empty-symbol-p x) (list '(%ia simp) '$empty) x))

(defun usable-operand-p (x)
"A numeric interval, a number, or a known constant."
  (or (numeric-interval-p x) (numberp (from-max x)) (constant-pair x)))

(defun apply-interval-fn (fn x)
"Apply the library function FN (a symbol, such as interval-sin) to the
operand x, by ia-call (decorated while ia_decorations is true); the result is
an interval, a number when it is a single com point, the empty interval, or
NaI."
  (let ((r (ia-call fn (ia-operand x))))
    (result-value (first r) (second r) (third r))))

;;; Functions of one argument: sin, cos, tan, log, abs
;;; Each hook takes over Maxima's own simplifier only for a numeric interval,
;;; and otherwise passes the call to the original simplifier unchanged.

;;; Every function hooked below, as (op . hook), for the ia_ops switch
;;; in intervalA-ops.cld.lisp.
(defvar *ia-hooked-functions* nil)

(defmacro def-ia-function (name op fn)
  "Hook the one-argument Maxima function OP (such as %sin) so that OP of a
numeric interval is computed by the library function FN, which takes the
ends (lo hi). Anything else goes to OP's original simplifier, which is saved
first. NAME is the new simplifier; it is recorded in *ia-hooked-functions*
for ia_ops."
  `(progn
     (unless (get ',op 'ia-original-operators)
       (setf (get ',op 'ia-original-operators) (get ',op 'operators)))
     (pushnew '(,op . ,name) *ia-hooked-functions* :test #'equal)
     (defun ,name (x w z)
       (with-bigfloat-ends
       (let* ((args (mapcar #'as-interval
                            (if z
                                (cdr x)
                                (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
              (arg (first args)))
         (cond ((and args (null (rest args)) (numeric-interval-p arg))
                (apply-interval-fn ',fn arg))
               (t (funcall (get ',op 'ia-original-operators) x w z))))))
     (setf (get ',op 'operators) ',name)))

(def-ia-function ia-sin %sin interval-sin)
(def-ia-function ia-cos %cos interval-cos)
(def-ia-function ia-tan %tan interval-tan)
(def-ia-function ia-log %log interval-log)
(def-ia-function ia-abs mabs interval-abs)
(def-ia-function ia-asin %asin interval-asin)
(def-ia-function ia-acos %acos interval-acos)
(def-ia-function ia-atan %atan interval-atan)
(def-ia-function ia-sinh %sinh interval-sinh)
(def-ia-function ia-cosh %cosh interval-cosh)
(def-ia-function ia-tanh %tanh interval-tanh)
(def-ia-function ia-asinh %asinh interval-asinh)
(def-ia-function ia-acosh %acosh interval-acosh)
(def-ia-function ia-atanh %atanh interval-atanh)
(def-ia-function ia-floor $floor interval-floor)
(def-ia-function ia-ceiling $ceiling interval-ceil)
(def-ia-function ia-signum %signum interval-sign)

;;; Functions of several arguments: max, min (any number) and atan2(y, x).
;;; As above, they act only when every argument is a numeric interval, a
;;; number or %pi / %e, and at least one is an interval.

(defmacro def-ia-function-n (name op fn &optional arity)
  "Like def-ia-function, for a Maxima function OP of several arguments (max,
min, atan2): when at least one argument is an interval and all are usable,
the library function FN of two intervals is applied left to right over them.
ARITY, if given, is the number of arguments required."
  `(progn
     (unless (get ',op 'ia-original-operators)
       (setf (get ',op 'ia-original-operators) (get ',op 'operators)))
     (pushnew '(,op . ,name) *ia-hooked-functions* :test #'equal)
     (defun ,name (x w z)
       (with-bigfloat-ends
       (let ((args (mapcar #'as-interval
                           (if z
                               (cdr x)
                               (mapcar (lambda (a) (simplifya a nil)) (cdr x))))))
         (if (and args (some #'interval-p args) (every #'usable-operand-p args)
                  ,(if arity `(= (length args) ,arity) t))
             (let ((r (reduce (lambda (p q) (ia-call ',fn p q))
                              (mapcar #'ia-operand args))))
               (result-value (first r) (second r) (third r)))
             (funcall (get ',op 'ia-original-operators) x w z)))))
     (setf (get ',op 'operators) ',name)))

(def-ia-function-n ia-max $max interval-max)
(def-ia-function-n ia-min $min interval-min)
(def-ia-function-n ia-atan2 %atan2 interval-atan2 2)

;;; Division.  Maxima keeps a/b as typed (mquotient) only until it is
;;; simplified, when it becomes a * b^(-1).  Taking the reciprocal and then
;;; multiplying rounds twice: ia(-30.0,-15.0)/ia(3.0,5.0) gave
;;; [-10.000000000000002, -2.9999999999999996], and 1 over a very small
;;; number overflows to inf.  So a quotient of intervals (or of an interval
;;; and a number or constant) is done here, at once, by the tight 1788
;;; division.  Anything else goes to Maxima's own simplifier.  Products such
;;; as x*a/b, where the numerator is not an interval, still take the long
;;; way.
(unless (get 'mquotient 'ia-original-operators)
  (setf (get 'mquotient 'ia-original-operators) (get 'mquotient 'operators)))
(pushnew '(mquotient . ia-quotient) *ia-hooked-functions* :test #'equal)

(defun ia-quotient (x w z)
  "Simplifier for a/b while IA is on: an interval over an interval, number
or constant (or the other way round) by interval-div-tight."
  (with-bigfloat-ends
    (let* ((args (mapcar #'as-interval
                         (if z
                             (cdr x)
                             (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
           (num (first args))
           (den (second args)))
      (cond ((/= (length args) 2)
             (funcall (get 'mquotient 'ia-original-operators) x w z))
            ((and (or (numeric-interval-p num) (numeric-interval-p den))
                  (usable-operand-p num) (usable-operand-p den))
             (let ((r (ia-call 'interval-div-tight (ia-operand num) (ia-operand den))))
               (result-value (first r) (second r) (third r))))
            (t (funcall (get 'mquotient 'ia-original-operators) x w z))))))

(setf (get 'mquotient 'operators) 'ia-quotient)

;;; Powers: sqrt(X) and exp(X) arrive here too, as X^(1/2) and %e^X.

(defun ia-expt-2 (x w z)
"
- Same arguments as ia-expt: x is ((mexpt) base power); z says whether they
  are already simplified.
- %e^interval is exp.
- A number or interval raised to an interval (or to %pi, %e) is X^Y, by
  interval-pow (IEEE 1788 pow, tight).
- A fractional number power of an interval is a point exponent, so 1/2 is
  sqrt; exact roots stay exact (sqrt(ia(4,9)) is ia(2,3)).
- A whole-number power of a numeric interval goes to ia-expt (exact).
- Anything else, such as ia(1,2)^x or ia(a,b)^2, stays as typed.
- Every power Maxima simplifies comes here, so the arguments are simplified
  once: when there is no interval, Maxima's simpexpt gets the simplified
  arguments and is told so (z = t), rather than simplifying them again.
  Except while ratsimpexpons is true: simpexpt then ratsimps the exponent
  as it simplifies it, so it gets the expression as it came.
"
  (with-bigfloat-ends
  (let* ((simplified (if z
                         (cdr x)
                         (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
         (args (lists-as-intervals (mapcar #'as-interval simplified)))
         (base (first args))
         (power (second args)))
    ;; ia(n,n) with n a whole number is the exponent n: pown
    (when (and (numeric-interval-p power) (not (equal (cdr power) '($empty)))
               (interval-p base))
      (let ((pp (interval-pair power)))
        (when (and (integerp (first pp)) (eql (first pp) (second pp)))
          (return-from ia-expt-2 (ia-expt (list (car x) base (first pp)) w t)))))
    (cond ((and (eq base '$%e) (numeric-interval-p power))
           (apply-interval-fn 'interval-exp power))
          ((and (usable-operand-p base) (usable-operand-p power)
                (or (interval-p base) (interval-p power))
                (not (and (interval-p base) (integerp power))))
           ;; IEEE 1788 pow: x > 0, or x = 0 with y > 0.  Exact inputs with
           ;; an exact answer give it exactly: (4 9) with 1/2 is (2 3).
           (let ((r (ia-call 'interval-pow (ia-operand base) (ia-operand power))))
             (result-value (first r) (second r) (third r))))
          ;; whole-number power of a numeric interval: interval-pown
          ((and (numeric-interval-p base) (integerp power))
           (ia-expt (list (car x) base power) w t))
          ((and (not z) $ratsimpexpons) (simpexpt x w z))
          (t (simpexpt (cons (car x) simplified) w t))))))

; The hook on mexpt is set by old-way.cld.lisp; prototype 2
; (ia-core.cld.lisp) calls ia-expt-2 through Maxima's number-like hook.

;;; ------------------------------------------------------------------
;;; The other IEEE 1788 operations, as named functions
;;; ------------------------------------------------------------------
;;; Arguments: an interval is ia(a,b) (or a number, or %pi / %e); n is
;;; an integer.  Results: an interval; a number (und where 1788 gives NaN,
;;; such as the midpoint of the empty interval); true / false; or a symbol
;;; (interval_overlap).

(defun ia-arg (x kind)
  "One argument for a library call, as a list of Lisp values."
  (ecase kind
    ((i x) (interval-pair (as-interval x)))
    ((n k) (list (from-max x)))))

;;; Named ia-check-arg: Maxima has its own macro check-arg (clmacs.lisp).
(defun ia-check-arg (name x kind)
  "Error unless X suits KIND: i an interval, a number or a constant, n a real
number, k an integer; x is an interval, as i."
  (ecase kind
    ((i x) (unless (or (empty-symbol-p x) (numeric-interval-p x)
                   (end-number-p x) (constant-pair x))
         (merror "~M: expected an interval whose ends are real numbers, inf or minf; found ~M"
                 name x)))
    (n (unless (end-number-p x)
         (merror "~M: expected a real number; found ~M" name x)))
    (k (unless (integerp x)
         (merror "~M: expected an integer; found ~M" name x)))))

(defun ia-value (v)
  "A library value for Maxima: numbers, inf / minf, und for NaN, true /
false, and keywords (from interval-overlap) as symbols."
  (cond ((eq v 'nan) '$und)
        ((eq v t) t)
        ((null v) nil)
        ((keywordp v) (intern (concatenate 'string "$" (symbol-name v))
                              :maxima))
        ((and (eq *bigfloat-ends* t) (rationalp v)) ($bfloat (to-max v)))
        (t (to-max v))))

(defun nai-value (r)
  "What a numeric or boolean function gives for NaI (1788 section 12.12.9):
false for a boolean, and NaN (und) for a number; R is its value for the
empty interval, which tells which kind the function is."
  (cond ((member r '(t nil)) nil)
        ((and (consp r) (not (eq (car r) 'mlist))) (list 'nan 'nan))
        (t 'nan)))

(defmacro def-named (mname fn kinds result)
  "Define the Maxima function MNAME on the library function FN.  KINDS lists
the argument kinds (i, n, k, and x: an interval that may be left out, as the
last arguments, and is then ia(minf, inf)); RESULT is i (interval), ii (two
intervals, as a list), v (value) or vv (two values, as a list).  Interval
results are decorated while ia_decorations is true (FN's d- version); values
are computed on the bare intervals, and NaI gives und or false."
  (let* ((vars (loop for nil in kinds collect (gensym)))
         (lambda-list
           (loop with opt = nil
                 for v in vars for k in kinds
                 when (and (eq k 'x) (not opt)) collect '&optional
                   and do (setf opt t)
                 collect (if (eq k 'x)
                             `(,v (list '(%ia simp) '$minf '$inf))
                             v))))
    `(defun ,mname ,lambda-list
       ,@(loop for v in vars for k in kinds
               collect `(ia-check-arg ',mname ,v ',k))
       (with-bigfloat-ends
         ,(ecase result
            (i `(let ((r (apply #'ia-call ',fn
                                (append
                                 (list ,@(loop for v in vars for k in kinds
                                               when (member k '(i x))
                                                 collect `(ia-operand (as-interval ,v))))
                                 (list ,@(loop for v in vars for k in kinds
                                               unless (member k '(i x))
                                                 collect `(from-max ,v)))))))
                  (make-interval (first r) (second r) (third r))))
            (ii `(let ((r (if $ia_decorations
                              (d-interval-mul-rev-to-pair
                               ,@(loop for v in vars collect `(ia-operand (as-interval ,v))))
                              (apply #',fn (append ,@(loop for v in vars for k in kinds
                                                           collect `(ia-arg ,v ',k)))))))
                   (list '(mlist) (make-interval (first (first r)) (second (first r))
                                                 (third (first r)))
                         (make-interval (first (second r)) (second (second r))
                                        (third (second r))))))
            ((v vv)
             `(let* ((nai (and $ia_decorations
                               (or ,@(loop for v in vars for k in kinds
                                           when (member k '(i x))
                                             collect `(nai-form-p ,v)))))
                     (r (apply #',fn (append ,@(loop for v in vars for k in kinds
                                                     collect `(ia-arg ,v ',k)))))
                     (r (if nai (nai-value r) r)))
                ,(if (eq result 'v)
                     '(ia-value r)
                     '(list '(mlist) (ia-value (first r)) (ia-value (second r)))))))))))

;; numeric functions
(def-named $interval_inf interval-inf (i) v)
(def-named $interval_sup interval-sup (i) v)
(def-named $interval_mid interval-mid (i) v)
(def-named $interval_rad interval-rad (i) v)
(def-named $interval_midrad interval-mid-rad (i) vv)
(def-named $interval_wid interval-wid (i) v)
(def-named $interval_mag interval-mag (i) v)
(def-named $interval_mig interval-mig (i) v)
;; comparisons
(def-named $interval_emptyp interval-empty-p (i) v)
(def-named $interval_entirep interval-entire-p (i) v)
(def-named $interval_equal interval-equal-p (i i) v)
(def-named $interval_subset interval-subset-p (i i) v)
(def-named $interval_less interval-less-p (i i) v)
(def-named $interval_precedes interval-precedes-p (i i) v)
(def-named $interval_interior interval-interior-p (i i) v)
(def-named $interval_strict_less interval-strict-less-p (i i) v)
(def-named $interval_strict_precedes interval-strict-precedes-p (i i) v)
(def-named $interval_disjoint interval-disjoint-p (i i) v)
(def-named $interval_commonp interval-common-p (i) v)
(def-named $interval_singletonp interval-singleton-p (i) v)
(def-named $interval_member interval-member-p (n i) v)
(def-named $interval_overlap interval-overlap (i i) v)
;; functions without a Maxima operator of their own
(def-named $interval_pown interval-pown (i k) i)
(def-named $interval_rootn interval-rootn (i k) i)
(def-named $interval_pow interval-pow (i i) i)
(def-named $interval_hypot interval-hypot (i i) i)
(def-named $interval_fma interval-fma (i i i) i)
(def-named $interval_exp2 interval-exp2 (i) i)
(def-named $interval_exp10 interval-exp10 (i) i)
(def-named $interval_expm1 interval-expm1 (i) i)
(def-named $interval_log2 interval-log2 (i) i)
(def-named $interval_log10 interval-log10 (i) i)
(def-named $interval_logp1 interval-logp1 (i) i)
(def-named $interval_rsqrt interval-rsqrt (i) i)
(def-named $interval_trunc interval-trunc (i) i)
(def-named $interval_round_ties_to_even interval-round-ties-to-even (i) i)
(def-named $interval_round_ties_to_away interval-round-ties-to-away (i) i)
(def-named $interval_cancel_minus interval-cancel-minus (i i) i)
(def-named $interval_cancel_plus interval-cancel-plus (i i) i)
;; reverse operations: the x in X with f(x) in C, called as f_rev(C, X)
(def-named $interval_abs_rev interval-abs-rev (i x) i)
(def-named $interval_sqr_rev interval-sqr-rev (i x) i)
(def-named $interval_cosh_rev interval-cosh-rev (i x) i)
(def-named $interval_sin_rev interval-sin-rev (i x) i)
(def-named $interval_cos_rev interval-cos-rev (i x) i)
(def-named $interval_tan_rev interval-tan-rev (i x) i)
(def-named $interval_mul_rev interval-mul-rev (i i x) i)
(def-named $interval_mul_rev_to_pair interval-mul-rev-to-pair (i i) ii)
(def-named $interval_pow_rev1 interval-pow-rev1 (i i x) i)
(def-named $interval_pow_rev2 interval-pow-rev2 (i i x) i)

(defun $interval_pown_rev (c n &optional (x (list '(%ia simp) '$minf '$inf)))
  "x in X with x^n in C, called as interval_pown_rev(C, n) or (C, n, X)."
  (ia-check-arg '$interval_pown_rev c 'i)
  (ia-check-arg '$interval_pown_rev n 'k)
  (ia-check-arg '$interval_pown_rev x 'i)
  (with-bigfloat-ends
    (let* ((c (ia-operand (as-interval c))) (x (ia-operand (as-interval x)))
           (r (if $ia_decorations
                  (d-interval-pown-rev c x n)
                  (or (interval-pown-rev (first c) (second c) n (first x) (second x))
                      (list nil nil)))))
      (make-interval (first r) (second r) (third r)))))

;; constructors from text
(defun $interval_from_text (text)
  "The 1788 text forms: interval_from_text(\"[1.2345]\"), \"[1,+inf]\",
\"3.56?1\", \"[empty]\", ...  Invalid text gives the empty interval, with a
message."
  (with-bigfloat-ends
    (let ((r (if $ia_decorations (d-text-to-interval text) (text-to-interval text))))
      (make-interval (first r) (second r) (third r)))))

;; text output and exact text (IEEE 1788 sections 13.4, 14.4)
(defun $interval_to_text (x &optional (digits 17) (form '$inf_sup))
  "Decimal text for the interval X that, read back by interval_from_text,
contains X: interval_to_text(X), (X, digits), or (X, digits, uncertain) for
the form m?r."
  (ia-check-arg '$interval_to_text x 'i)
  (with-bigfloat-ends
    (let ((p (ia-operand (as-interval x))))
      (interval-to-text (first p) (second p) :digits digits :dec (third p)
                        :form (if (eq form '$uncertain) :uncertain :inf-sup)))))

(defun $interval_to_exact (x)
  "Text that interval_from_exact reads back as exactly X."
  (ia-check-arg '$interval_to_exact x 'i)
  (with-bigfloat-ends
    (let ((p (ia-operand (as-interval x))))
      (interval-to-exact (first p) (second p) (third p)))))

(defmacro noting-undefined ((flag) &body body)
  "Run BODY with FLAG true afterwards if it signalled UndefinedOperation.
The signal goes on to the other handlers (the message, the record)."
  `(let ((,flag nil))
     (handler-bind ((undefined-operation (lambda (c) (declare (ignore c)) (setf ,flag t))))
       (values (progn ,@body) ,flag))))

(defun $interval_from_exact (text)
  "The interval written by interval_to_exact, with no rounding.  While
ia_decorations is true, text that makes no interval, such as \"[3,1]\",
gives NaI (as interval_from_text does); valid \"[empty]\" gives ia(empty)."
  (with-bigfloat-ends
    (multiple-value-bind (r bad) (noting-undefined (bad) (exact-to-interval text))
      (if $ia_decorations
          (let ((r (cond ((and (null r) bad) (nai))
                         ((null r) (list nil nil 'trv))
                         ((third r) r)
                         (t (new-dec (first r) (second r))))))
            (make-interval (first r) (second r) (third r)))
          (make-interval (first r) (second r))))))

(defun $interval_encode (x)
  "The 16 interchange octets of X (IEEE 754 binary64 low end, then high end),
and a 17th for the decoration while ia_decorations is true."
  (ia-check-arg '$interval_encode x 'i)
  (with-bigfloat-ends
    (let ((p (ia-operand (as-interval x))))
      (cons '(mlist) (interval-encode (first p) (second p) (third p))))))

(defun $interval_decode (octets)
  "The interval from 16 interchange octets (a Maxima list), or 17 with a
decoration.  While ia_decorations is false the decoration is dropped (NaI is
then the empty interval); while it is true, 16 octets are decorated by 1788
newDec.  Octets that are no interval give NaI while it is true."
  (with-bigfloat-ends
    (multiple-value-bind (r bad) (noting-undefined (bad) (interval-decode (rest octets)))
      (cond ((not $ia_decorations) (make-interval (first r) (second r)))
            ((and (null r) bad) (make-interval nil nil 'ill))
            ((third r) (make-interval (first r) (second r) (third r)))
            ((null r) (make-interval nil nil 'trv))
            (t (let ((d (new-dec (first r) (second r))))
                 (make-interval (first d) (second d) (third d))))))))

;; X ∩ Y (intersection) and X ∪ Y (hull) of two intervals (or numbers), as
;; infix operators.  Anything else, such as x ∩ y with symbols, is left as
;; typed.  When X and Y do not meet, X ∪ Y also covers the gap between them.
;; Binding powers: looser than + and - (100), tighter than = and < (80), and
;; ∩ before ∪.  So A + B ∩ C is (A + B) ∩ C, and A ∪ B ∩ C is A ∪ (B ∩ C).
;; (Maxima's default for infix is 180, tighter than even ^.)
(meval '(($infix) "∩" 95 95))
(meval '(($infix) "∪" 90 90))

;; Simplifiers, not functions, so that they also act after named ranges are
;; substituted (as + and * do).
(defun ia-set-op (fn x z)
  "Simplify X, an ∩ or ∪ expression, with the library function FN."
  (let* ((args (lists-as-intervals
                (mapcar #'as-interval
                        (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x))))))
         (a (first args)) (b (second args)))
    (if (and (= (length args) 2) (usable-operand-p a) (usable-operand-p b)
             (or (interval-p a) (interval-p b)))
        (with-bigfloat-ends
          (let ((r (ia-call fn (ia-operand a) (ia-operand b))))
            (result-value (first r) (second r) (third r))))
        (cons (list (caar x) 'simp) args))))

(defun ia-intersect (x w z)
  "Maxima's simplifier for A ∩ B: the intersection, by interval-intersect."
  (declare (ignore w))
  (ia-set-op 'interval-intersect x z))

(defun ia-union (x w z)
  "Maxima's simplifier for A ∪ B: the hull (the smallest interval holding
both), by interval-hull."
  (declare (ignore w))
  (ia-set-op 'interval-hull x z))

(setf (get '|$∩| 'operators) 'ia-intersect)
(setf (get '|$∪| 'operators) 'ia-union)

;;; ------------------------------------------------------------------
;;; Decorations as named functions (1788 section 8): newDec, intervalPart,
;;; decorationPart, setDec, isNaI.  They work whether ia_decorations is on
;;; or off.
;;; ------------------------------------------------------------------

(defun dec-arg (name dec)
  "The library decoration for the Maxima symbol DEC, or an error."
  (or (cdr (assoc dec (cons '($ill . ill) *max-decorations*)))
      (merror "~M: the decoration must be com, dac, def, trv or ill; found ~M" name dec)))

(defun $interval_decoration (x)
  "1788 decorationPart: com, dac, def, trv, or ill for NaI.  A bare interval
or a number has the decoration 1788 newDec gives it: com, or dac if
unbounded (trv if empty)."
  (ia-check-arg '$interval_decoration x 'i)
  (let ((d (or (and (interval-p x) (form-dec x))
               (third (let ((p (interval-pair (as-interval x))))
                        (new-dec (first p) (second p)))))))
    (if (eq d 'ill) '$ill (dec-to-max d))))

(defun $interval_part (x)
  "1788 intervalPart: X without its decoration, as a bare ia(a, b).  For NaI
it is the empty interval, with the message IntvlPartOfNaI."
  (ia-check-arg '$interval_part x 'i)
  (with-bigfloat-ends
    (if (nai-form-p x)
        (progn (interval-part (nai)) (make-interval nil nil))
        (let ((p (interval-pair (as-interval x))))
          (make-interval (first p) (second p))))))

(defun $interval_new_dec (x)
  "1788 newDec: the bare part of X decorated com, or dac if unbounded, or trv
if empty.  NaI stays NaI."
  (ia-check-arg '$interval_new_dec x 'i)
  (with-bigfloat-ends
    (if (nai-form-p x)
        (make-interval nil nil 'ill)
        (let* ((p (interval-pair (as-interval x)))
               (d (new-dec (first p) (second p))))
          (make-interval (first d) (second d) (third d))))))

(defun $interval_set_dec (x dec)
  "1788 setDec: the bare part of X with the decoration DEC, weakened to fit
(an unbounded interval is not com, the empty interval is trv); ill gives NaI,
with the message UndefinedOperation."
  (ia-check-arg '$interval_set_dec x 'i)
  (let ((d (dec-arg '$interval_set_dec dec)))
    (with-bigfloat-ends
      (let* ((p (interval-pair (as-interval x)))
             (r (set-dec (first p) (second p) d)))
        (make-interval (first r) (second r) (third r))))))

(defun $interval_naip (x)
  "1788 isNaI: is X NaI, ia(nai)?"
  (ia-check-arg '$interval_naip x 'i)
  (nai-form-p x))
