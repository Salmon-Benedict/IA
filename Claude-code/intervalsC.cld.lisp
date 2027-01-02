;;;; intervalsC.cld.lisp -- the interval library: Stewart Breier's core library
;;;; (section 0, migrated from intervals.lsp and corrected) and the IEEE 1788
;;;; interval functions.  Sections 1 to 6 written by Claude (an AI).
;;;;
;;;; Contents, in order:
;;;;   0. the core library: constructors, + - * /, powers, hull, intersection,
;;;;      bigfloat conversion (from intervals.lsp and lisp-h.lsp)
;;;;   1. rigorous evaluation at a point: exp, log, sin, cos, tan, atan, pi,
;;;;      and the functions built on them, rounded to the nearest doubles
;;;;   2. enclosures of the constants pi and e
;;;;   3. tight X^Y: integer-root, expt-i-tight, interval-interval-tight,
;;;;      interval-expt-frac
;;;;   4. the IEEE 1788 interval functions (see the list at section 4)
;;;;   5. decorations, exceptions, numsToInterval and textToInterval
;;;;   6. formats: interval to text, exact text, interchange encoding
;;;;
;;;; Load with  (load "intervalsC.cld.lisp").  It needs no other file.  Inside
;;;; Maxima, intervalA-maxima.cld.lisp loads it.  Maxima's package has its own
;;;; float, exp, tan and gcd, so those are written cl:float, cl:gcd, and so on.
;;;;
;;;; Conventions (from intervals.lsp)
;;;;   An interval goes in as two arguments, lo hi, and comes back as the list
;;;;   (lo hi).  The empty interval is nil.  Endpoints may be integers, ratios,
;;;;   floats, or the symbols inf / minf.  Exact rational endpoints stay exact
;;;;   when the answer is exact.  Otherwise an answer is an ENCLOSURE in
;;;;   doubles: the low end is <= the true lower value and the high end is >=
;;;;   the true upper value, and both are the nearest such doubles.
;;;;
;;;; How the doubles are found (section 1): no C library is used.  Values are
;;;; computed with exact rational arithmetic as brackets [lo, hi] that are
;;;; proven to contain the true value (series with bounded remainders, outward
;;;; rounding at every step), at 64 bits, then 128, 256, ... until both ends of
;;;; the bracket round to the same double.  This is Ziv's strategy, used by
;;;; MPFR; it gives the correctly rounded (tightest) double.
;;;;
;;;; Ideas from MPFI (C, LGPL; read for ideas only, no code used): the "does the
;;;; interval contain a maximum or minimum" test for sin/cos, the rule that tan
;;;; is the whole line if a pole is inside, and the rule that an infinite end
;;;; gives [-1,1] for sin/cos.

;;; ------------------------------------------------------------------
;;; 0. The core library
;;; ------------------------------------------------------------------
;;; Migrated on 2026-12-18 from Stewart Breier's intervals.lsp and lisp-h.lsp:
;;; his design, names and most of his code, corrected here.  Those two files
;;; stay in the repository as he wrote them, but the program now loads this
;;; file instead.  The corrections:
;;; - Rounding.  Ends are computed exactly (a float is the rational it
;;;   equals) and rounded outward once, to the nearest double on the outside
;;;   (round-pair, section 4).  This replaces widen, round-up, round-down and
;;;   widen-by, which moved a float result out by |x| * 2 eps after the float
;;;   operation.  That could miss the true value when floats and ratios were
;;;   mixed, pushed a square of [0.0, 3.0] below 0, and gave a Lisp error past
;;;   the largest double.  Results are now the tightest doubles, and a float
;;;   result too large for a double is inf.
;;; - interval-expt is the 1788 pown (interval-pown, section 4), which also
;;;   covers what expt-minus did; this fixes the Lisp error for a float zero
;;;   end with an infinite end.
;;; - interval-interval keeps its rules, and uses the tight interval-pow for
;;;   the exp(Y log X) case.
;;; - interval-hull of two empty intervals is nil (it was (nil nil)).
;;; - def-interval-op keeps a docstring.
;;; - def-interval-op functions take intervals as ends or as lists:
;;;   (interval-add a b c d) or (interval-add (a b) (c d)).
;;; - nums-to-interval signals UndefinedOperation (section 5) in place of
;;;   printing a message.

(defun inf-p (&rest n)
  "Returns T if any argument in n is 'inf or 'minf.
n: the values to check."
  (if (some (lambda (x) (or (eq x 'inf) (eq x 'minf))) n)
      t
      nil))

(defun zero-p (n)
  "Replaces zerop, because zerop and equal error on 'inf 'minf."
  (and (numberp n) (zerop n)))

(defun bad-interval-p (lo hi)
  "True if exactly one end is nil, lo is 'inf, hi is 'minf,
  or they are reversed."
  (cond ((not (eq (null lo) (null hi))) t)
        ((or (eq lo 'inf) (eq hi 'minf)) t)
        ((and (numberp lo) (numberp hi) (> lo hi)) t)
        (t nil)))

(defmacro def-interval-op (name args &body body)
  "Like defun, but returns nil if any argument is nil, or any pair of
arguments (lo hi) is not an interval.  A docstring, if the body starts with
one, is kept as the function's docstring.
The function takes its intervals either as ends or as lists: an op written
with args (a b c d) can be called (op a b c d) or (op (a b) (c d)), and nil
in the list form is the empty interval."
  (let* ((doc (and (stringp (first body)) (rest body) (first body)))
         (body (if doc (rest body) body))
         (n (length args))
         (k (/ n 2))                    ; number of intervals
         (ps (loop repeat n collect (gensym "P")))
         (ends-p (gensym "ENDS-P"))
         (lists (subseq ps 0 k)))
    `(defun ,name (,@lists &optional ,@(butlast (subseq ps k))
                   (,(car (last ps)) nil ,ends-p))
       ,@(when doc (list doc))
       (unless ,ends-p
         (dolist (p (list ,@lists))
           (unless (and (listp p) (or (null p) (= (length p) 2)))
             (error "~a: ~s is not an interval (lo hi); give ~d ends or ~d interval~:p."
                    ',name p ,n ,k))))
       (let* ,(loop for arg in args for j from 0
                    collect `(,arg (if ,ends-p ,(nth j ps)
                                       (,(if (evenp j) 'first 'second)
                                        ,(nth (floor j 2) ps)))))
         (unless (or (some #'null (list ,@args))
                     (loop for (lo hi) on (list ,@args) by #'cddr
                           thereis (bad-interval-p lo hi)))
           ,@body)))))

;;; Constructors

(defun nums-to-interval (lo hi)
  "(lo hi), or nil (empty) for invalid ends, signalling UndefinedOperation.
The same as the 1788 interval-from-nums (section 5)."
  (interval-from-nums lo hi))

;;; Bigfloats (Maxima's form: ((bigfloat simp precision) mantissa exponent))

(defun bigfloat-p (x)
  "Is X a Maxima bigfloat, ((bigfloat ...) mantissa exponent)? Scaffolding:
intervals.lsp has its own."
  (and (consp x) (consp (car x)) (eq (caar x) 'bigfloat)))

(defun bigfloat-way-in (bf)
  "The exact rational value of a bigfloat coming in from Maxima."
  (let ((mantissa (second bf)) (exponent (third bf))
        (precision (third (first bf))))
    (* mantissa (expt 2 (- exponent precision)))))

(defun bigfloat-way-out (q &optional (dr 'up) (precision 56))
  "The bigfloat for the rational Q going out to Maxima, rounded up (DR 'up,
the default) or down, with PRECISION bits."
  (if (zero-p q) (return-from bigfloat-way-out
                   (list (list 'bigfloat 'simp precision) 0 0)))
  (let ((e (- (integer-length (numerator (abs q))) (integer-length (denominator q)))))
    ;; estimate e
    (if (>= (abs q) (expt 2 e)) (incf e))
    (let ((mantissa (* q (expt 2 (- precision e)))))
      ;; estimate mantissa
      (if (equal dr 'up) (setf mantissa (ceiling mantissa))
          (setf mantissa (floor mantissa)))
      ;; exactly 2^precision
      (when (= (abs mantissa) (expt 2 precision))
        (setf mantissa (/ mantissa 2)) (incf e))
      (list (list 'bigfloat 'simp precision) mantissa e))))

;;; Handling +/- infinity for min/max

(defun max-i (a b)
  "The larger of A and B, where either may be inf or minf. Scaffolding:
intervals.lsp has its own."
  (cond ((eq a 'minf) b)
        ((eq b 'minf) a)
        ((member 'inf (list a b)) 'inf)
        ((> a b) a)
        (t b)))

(defun min-i (a b)
  "The smaller of A and B, where either may be inf or minf. Scaffolding:
intervals.lsp has its own."
  (cond ((eq a 'inf) b)
        ((eq b 'inf) a)
        ((member 'minf (list a b)) 'minf)
        ((< a b) a)
        (t b)))

;;; Interval exponents

(defun interval-expt (n1 n2 e)
  "[n1,n2]^e for an integer e: the 1788 pown (interval-pown, section 4).
e = 0 gives [1,1]; a negative e is the reciprocal of the positive power."
  (interval-pown n1 n2 e))

(def-interval-op interval-sqr (n1 n2)
  "[n1,n2]^2, tight."
  (interval-expt n1 n2 2))

(defun expt-i (x y)
  "x^y at a corner of interval-interval, for x >= 0.
x, y: numbers, or 'inf / 'minf. Infinite values are read as limits:
- x = inf:  inf for y > 0 or inf, 1 for y = 0, 0 for y < 0 or minf.
- x = 0:    0 for y > 0 or inf, 1 for y = 0, inf for y < 0 or minf.
- y = inf:  0 if x < 1, 1 if x = 1, inf if x > 1.
- y = minf: the reverse of y = inf.
- Otherwise (expt x y)."
  (cond
    ((eq x 'inf)
     (cond ((eq y 'inf) 'inf)
           ((eq y 'minf) 0)
           ((plusp y) 'inf)
           ((zerop y) 1)
           (t 0)))
    ((zerop x)
     (cond ((eq y 'inf) 0)
           ((eq y 'minf) 'inf)
           ((plusp y) 0)
           ((zerop y) 1)
           (t 'inf)))
    ((eq y 'inf)
     (cond ((< x 1) 0)
           ((= x 1) 1)
           (t 'inf)))
    ((eq y 'minf)
     (cond ((< x 1) 'inf)
           ((= x 1) 1)
           (t 0)))
    (t (expt x y))))

(def-interval-op interval-interval (a b c d)
  "X^Y = { x^y : x in X, y in Y }, [lo hi] from the set.
A whole-number point exponent is pown (so a negative base works there); a
base below 0 is otherwise empty, and one crossing 0 is clipped to start at 0;
{0}^y is 0 for y > 0, and 0^0, 0^negative are undefined."
  (cond ((and (integerp c) (eql c d))
         (interval-expt a b c))                 ; point exponent
        ((and (numberp b) (minusp b)) nil)      ; negative base
        ;; base crossing / clip 0
        ((or (eq a 'minf) (minusp a)) (interval-interval 0 b c d))
        ((and (zero-p a) (zero-p b))
         (if (or (eq d 'inf) (plusp d)) (list 0 0) nil))
        ((and (rationalp a) (rationalp b) (integerp c) (integerp d)
              ;; past about a million bits, interval-pow's doubles instead
              (<= (* (max (abs c) (abs d))
                     (loop for x in (list a b) maximize
                       (+ (integer-length (numerator x)) (integer-length (denominator x)))))
                  1000000))
         (let ((powers (loop for x in (list a b)
                             append (loop for y in (list c d)
                                          collect (expt-i x y)))))
           (list (reduce #'min-i powers) (reduce #'max-i powers))))
        (t (interval-pow a b c d))))            ; tight (section 4)

;;; Hardware rounding (a switch, off by default; SBCL only)
;;;
;;; IEEE 754 hardware rounds + - * / and sqrt correctly in every rounding
;;; mode: with the mode set to up, a + b is the smallest double >= the exact
;;; sum, which is the double rat-double picks.  So with the switch on, the
;;; answers are the same as with it off; only the speed changes (about 17x
;;; for add and 50x for mult on ordinary doubles).  Used only when every end
;;; is a finite double; exact rationals and inf / minf take the exact path.
;;;
;;; Each operation saves the caller's mode, sets round-up, and puts the old
;;; mode back (unwind-protect), so the rest of Maxima never rounds up.  The
;;; low end uses R. Fateman's trick, rounded down = -(rounded up of the
;;; negatives): a + c down is -((-a) + (-c)) up, so one mode setting gives
;;; both ends.  The negation is written (- 0d0 x), never (- x): SBCL
;;; compiles (* (- a) c) to one FNMUL instruction, -(a*c) with a*c rounded
;;; up, which would make the low end too high.  sqrt has no such trick, so it
;;; sets the mode down, then up.  Turning the switch on (ia-hw-rounding)
;;; first compares the two ways on test cases and refuses if any differ.

(defvar *ia-hw-rounding* nil
  "True: + - * / and sqrt of intervals with finite double ends use the
hardware's directed rounding.  Set it with (ia-hw-rounding t), which checks
first.  The answers are the same either way.")

#+sbcl
(progn
  (defun hw-mode-word (rounding)
    "The raw floating-point mode word with ROUNDING and no traps (an
overflow gives an infinity, which becomes inf or minf)."
    (let ((old (sb-vm:floating-point-modes)) new)
      (unwind-protect
           (progn (sb-int:set-floating-point-modes :rounding-mode rounding :traps '())
                  (setf new (sb-vm:floating-point-modes)))
        (setf (sb-vm:floating-point-modes) old))
      new))
  (defparameter *hw-up* (hw-mode-word :positive-infinity))
  (defparameter *hw-dn* (hw-mode-word :negative-infinity))
  (defmacro with-hw-mode ((word) &body body)
    "BODY with the rounding mode WORD; the caller's mode is put back."
    (let ((old (gensym "OLD")))
      `(let ((,old (sb-vm:floating-point-modes)))
         (unwind-protect (progn (setf (sb-vm:floating-point-modes) ,word) ,@body)
           (setf (sb-vm:floating-point-modes) ,old))))))

(defun hw-doubles-p (&rest xs)
  "True if the switch is on and every X is a finite double."
  (and *ia-hw-rounding*
       (every (lambda (x) (and (typep x 'double-float)
                               #+sbcl (not (sb-ext:float-infinity-p x))
                               #+sbcl (not (sb-ext:float-nan-p x))))
              xs)))

(defun hw-end (x)
  "A hardware result as an IA end: an infinity becomes inf or minf, and
-0.0 becomes 0.0 (as the exact path gives)."
  (declare (double-float x))
  (cond ((> x most-positive-double-float) 'inf)
        ((< x most-negative-double-float) 'minf)
        ((zerop x) 0d0)
        (t x)))

#+sbcl
(progn
  (defun hw-add (a b c d)
    "[a,b] + [c,d] for finite doubles."
    (declare (double-float a b c d))
    (let ((lo 0d0) (hi 0d0))
      (declare (double-float lo hi))
      (with-hw-mode (*hw-up*)
        (setf hi (+ b d)
              lo (- 0d0 (+ (- 0d0 a) (- 0d0 c)))))
      (list (hw-end lo) (hw-end hi))))

  (defun hw-mul (a b c d)
    "[a,b] * [c,d] for finite doubles: the corners, each rounded outward."
    (declare (double-float a b c d))
    (let ((lo 0d0) (hi 0d0))
      (declare (double-float lo hi))
      (with-hw-mode (*hw-up*)
        (let ((na (- 0d0 a)) (nb (- 0d0 b)))
          (setf hi (max (* a c) (* a d) (* b c) (* b d))
                lo (- 0d0 (max (* na c) (* na d) (* nb c) (* nb d))))))
      (list (hw-end lo) (hw-end hi))))

  (defun hw-div (a b c d)
    "[a,b] / [c,d] for finite doubles, 0 not in [c,d]: the corners."
    (declare (double-float a b c d))
    (let ((lo 0d0) (hi 0d0))
      (declare (double-float lo hi))
      (with-hw-mode (*hw-up*)
        (let ((na (- 0d0 a)) (nb (- 0d0 b)))
          (setf hi (max (/ a c) (/ a d) (/ b c) (/ b d))
                lo (- 0d0 (max (/ na c) (/ na d) (/ nb c) (/ nb d))))))
      (list (hw-end lo) (hw-end hi))))

  (defun hw-sqrt (a b)
    "sqrt of [a,b] for finite doubles, b >= 0 (a < 0 is clipped to 0)."
    (declare (double-float a b))
    (let ((lo 0d0) (hi 0d0))
      (declare (double-float lo hi))
      (when (> a 0d0)
        (with-hw-mode (*hw-dn*) (setf lo (sqrt a))))
      (with-hw-mode (*hw-up*) (setf hi (sqrt b)))
      (list (hw-end lo) (hw-end hi)))))

(defun hw-self-test ()
  "Compare the hardware and exact ways on edge cases and seeded random
doubles of every size.  Returns nil if they agree, else the first case that
differs: (operation arguments exact hardware)."
  (let* ((*random-state* #+sbcl (sb-ext:seed-random-state 1788)
                         #-sbcl (make-random-state nil))
         (edge (list 0d0 -0d0 1d0 -1d0 0.1d0 -0.1d0 3d0 least-positive-double-float
                     (- least-positive-double-float) least-positive-normalized-double-float
                     most-positive-double-float most-negative-double-float
                     (* 0.5d0 most-positive-double-float) 1d300 -1d300 1d-300))
         (rnd (loop repeat 300 collect
                (let ((x (case (random 3)
                           (0 (- (random 200d0) 100d0))
                           (1 (scale-float (random 1d0) (- (random 2098) 1074)))
                           (t (scale-float (+ 1d0 (random 1d0)) (+ 1000 (random 23)))))))
                  (if (zerop (random 2)) x (- x)))))
         (xs (append edge rnd)))
    (flet ((same (p q)
             (and (= (length p) (length q))
                  (every (lambda (u v) (or (eq u v) (and (numberp u) (numberp v) (= u v))))
                         p q)))
           (iv () (let ((x (nth (random (length xs)) xs)) (y (nth (random (length xs)) xs)))
                    (if (<= x y) (list x y) (list y x)))))
      (loop repeat 3000 do
        (destructuring-bind (a b) (iv)
          (destructuring-bind (c d) (iv)
            (dolist (op '(add mul div sqrt))
              (let ((exact (let ((*ia-hw-rounding* nil))
                             (case op
                               (add (interval-add a b c d)) (mul (interval-multiply a b c d))
                               (div (interval-div a b c d)) (sqrt (interval-sqrt a b)))))
                    (hw (let ((*ia-hw-rounding* t))
                          (case op
                            (add (interval-add a b c d)) (mul (interval-multiply a b c d))
                            (div (interval-div a b c d)) (sqrt (interval-sqrt a b))))))
                (unless (same exact hw)
                  (return-from hw-self-test
                    (list op (if (eq op 'sqrt) (list a b) (list a b c d)) exact hw)))))))))
    nil))

(defun ia-hw-rounding (on)
  "Turn hardware rounding on (ON true) or off.  Turning it on first runs
hw-self-test, and stays off if the two ways differ.  Returns the new state."
  (cond ((not on) (setf *ia-hw-rounding* nil))
        (#-sbcl t #+sbcl nil
         (format t "~&IA: hardware rounding needs SBCL; it stays off.~%")
         (setf *ia-hw-rounding* nil))
        (t (let ((bad (hw-self-test)))
             (when bad
               (format t "~&IA: hardware rounding disagrees with the exact way on ~s; ~
it stays off.~%" bad))
             (setf *ia-hw-rounding* (null bad))))))

;;; Interval arithmetic: + - * /

(defun add-infinity (a b)
  "A + B where either may be inf or minf (minf wins over inf). Scaffolding:
intervals.lsp has its own."
  (cond ((member 'minf (list a b)) 'minf)
        ((member 'inf (list a b)) 'inf)
        (t (+ a b))))

(def-interval-op interval-add (a b c d)
  "[a,b] + [c,d], computed exactly, then rounded outward once (tightest).
With *ia-hw-rounding* and finite double ends: the hardware (hw-add)."
  (if (hw-doubles-p a b c d)
      (hw-add a b c d)
      (round-pair (add-infinity (ex a) (ex c)) (add-infinity (ex b) (ex d))
                  (fl-p a b c d))))

(defun flip-sign (a)
  "-A, with inf and minf swapped. Scaffolding: intervals.lsp has its own."
  (cond ((eq a 'inf) 'minf)
        ((eq a 'minf) 'inf)
        (t (- a))))

(def-interval-op interval-sub (a b c d)
  "[a,b] - [c,d] = [a,b] + [-d,-c]."
  (interval-add a b (flip-sign d) (flip-sign c)))

(defun sign-of (x)
  "1 for inf or a number >= 0, -1 for minf or a negative number. Scaffolding:
intervals.lsp has its own."
  (cond ((eq x 'inf) 1)
        ((eq x 'minf) -1)
        ((minusp x) -1)
        (t 1)))

(defun mult-infinity (a b)
  "If at least one member of (a b) is 'inf or 'minf, returns
a product: 0, 'inf, or 'minf. Otherwise, it returns the
numerical product i.e. (3 4) -> 12"
  (cond
    ((or (null a) (null b)) nil)
    ((or (zero-p a) (zero-p b)) 0)
    ((or (member a '(inf minf)) (member b '(inf minf)))
     (if (= (sign-of a) (sign-of b)) 'inf 'minf))
    (t (* a b))))

(def-interval-op interval-multiply (a b c d)
  "[a,b] * [c,d]: the min and max of a*c, a*d, b*c and b*d (0 * inf = 0),
computed exactly, then rounded outward once (tightest).  With
*ia-hw-rounding* and finite double ends: the hardware (hw-mul)."
  (if (hw-doubles-p a b c d)
      (hw-mul a b c d)
  (let* ((fl (fl-p a b c d))
         (a (ex a)) (b (ex b)) (c (ex c)) (d (ex d))
         (r1 (mult-infinity a c))
         (r2 (mult-infinity a d))
         (r3 (mult-infinity b c))
         (r4 (mult-infinity b d))
         (list-i (list r1 r2 r3 r4))       ; min / max won't work on 'inf & 'minf
         (list-r (remove 'inf (remove 'minf list-i))))
    (cond ((and (member 'inf list-i) (member 'minf list-i))
           (list 'minf 'inf))
          ((member 'inf list-i) (round-pair (apply #'min list-r) 'inf fl))
          ((member 'minf list-i) (round-pair 'minf (apply #'max list-r) fl))
          (t (round-pair (apply #'min list-r) (apply #'max list-r) fl))))))

(defun inf-recip (q)
  "Returns the reciprocal of q, 0 if +- infinity."
  (if (member q '(inf minf)) 0 (/ 1 q)))

(def-interval-op interval-recip (c d)
  "1/[c,d] as one interval: [minf,inf] if 0 is inside, nil for [0,0];
exact, then rounded outward once."
  (let ((fl (fl-p c d)) (c (ex c)) (d (ex d)))
    (cond
      ((and (zero-p c) (zero-p d)) nil)
      ((zero-p c) (round-pair (inf-recip d) 'inf fl))
      ((zero-p d) (round-pair 'minf (inf-recip c) fl))
      ((and (= (sign-of c) -1) (= (sign-of d) 1)) (list 'minf 'inf)) ; 0 inside
      (t (round-pair (inf-recip d) (inf-recip c) fl)))))             ; 0 outside

(def-interval-op interval-div (a b c d)
  "[a,b] / [c,d] = [a,b] * 1/[c,d], with both steps exact and one outward
rounding at the end (so the result is the tightest).  With *ia-hw-rounding*,
finite double ends and 0 not in [c,d]: the hardware (hw-div)."
  (if (and (hw-doubles-p a b c d) (or (> c 0d0) (< d 0d0)))
      (hw-div a b c d)
  (let ((recip (interval-recip (ex c) (ex d))))
    (if (null recip)
        nil
        (let ((m (interval-multiply (ex a) (ex b) (first recip) (second recip))))
          (round-pair (first m) (second m) (fl-p a b c d)))))))

(defun interval-hull (a b c d)
  "Returns the smaller of a c and the larger of b d;
considering 'inf & 'minf.  Empty with empty is empty (nil)."
  (cond
    ((bad-interval-p a b) nil)
    ((bad-interval-p c d) nil)
    ((and (null a) (null c)) nil)
    ((null a) (list c d))
    ((null c) (list a b))
    (t (list (min-i a c) (max-i b d)))))

(defun point-simplify (a b)
  "The number a when [a, b] is a single point (the float end, if there is
one); otherwise the interval (a b).  Empty (nil nil) stays nil."
  (cond ((inf-p a b) (list a b))
        ((not (and (realp a) (realp b))) nil)
        ((= a b) (if (floatp b) b a))
        (t (list a b))))

(def-interval-op interval-intersect (a b c d)
  "[a,b] intersected with [c,d] (1788 intersection); nil when they do not meet.
Scaffolding: intervals.lsp has its own."
  (let ((lb (max-i a c)) (ub (min-i b d)))
    (cond ((eq lb 'inf) nil)
          ((eq ub 'minf) nil)
          ((eq lb 'minf) (list lb ub))
          ((eq ub 'inf) (list lb ub))
          ((> lb ub) nil)
          (t (list lb ub)))))

;;; ------------------------------------------------------------------
;;; 1. Rigorous evaluation at a point, rounded outward to doubles
;;; ------------------------------------------------------------------
;;; Every value here is computed as a BRACKET (lo . hi) of exact rationals that
;;; is guaranteed to contain the true value: each arithmetic step rounds its
;;; lo down and its hi up (to p significant bits), and every series adds a
;;; proven bound for the terms it leaves out.  Nothing relies on the C library.
;;;
;;; To get a double, hp-ziv asks for a bracket at 64 bits, then 128, 256, ...
;;; If both ends of the bracket round to the same double, that double is the
;;; correctly rounded (tightest) answer.  This is Ziv's strategy, as in MPFR.
;;; If the precision limit is reached first (only when the true value is itself
;;; a double, a case the callers catch before, or for an exact argument far
;;; smaller than any double, such as exp(10^-2000)), the outer end is used:
;;; still an enclosure, at most one ulp wider than the tightest.

(defun hp-ilog2 (q)
  "floor(log2 |q|) for a rational q /= 0."
  (let* ((n (abs (numerator q))) (d (denominator q))
         (e (- (integer-length n) (integer-length d))))
    ;; now 2^(e-1) < |q| < 2^(e+1)
    (if (if (minusp e) (>= (ash n (- e)) d) (>= n (ash d e))) e (1- e))))

(defun hp-cut (q p rounding)
  "Q to P significant bits: ROUNDING (floor or ceiling) of q * 2^k, over 2^k.
The scaling is done by shifts, so q * 2^k is never reduced as a fraction."
  (if (zerop q) 0
      (let* ((k (- p 1 (hp-ilog2 q))) (n (numerator q)) (d (denominator q))
             (m (if (minusp k)
                    (funcall rounding n (ash d (- k)))
                    (funcall rounding (ash n k) d))))
        (if (minusp k) (ash m (- k)) (/ m (ash 1 k))))))

(defun hp-rd (q p) "Q rounded down to P significant bits." (hp-cut q p #'floor))
(defun hp-ru (q p) "Q rounded up to P significant bits." (hp-cut q p #'ceiling))

;;; Exact rational -> double, rounded in a direction

(defparameter *max-double-rational* (rational most-positive-double-float))

(defun rat-double (q dir)
  "The double next to the rational Q: DIR down gives the largest double <= Q,
up the smallest double >= Q.  Past the largest double, up gives inf and down
gives the largest double (mirrored for negative Q).  Tiny values round to 0 or
to the smallest subnormal as they should.  A double Q comes back unchanged."
  (cond ((zerop q) 0d0)
        ((minusp q)
         (let ((r (rat-double (- q) (if (eq dir 'down) 'up 'down))))
           (if (eq r 'inf) 'minf (- r))))
        (t (let* ((e (hp-ilog2 q))
                  (sh (if (< e -1022) 1074 (- 52 e)))   ; makes the mantissa an integer
                  (m (* q (expt 2 sh)))
                  (mi (if (eq dir 'down) (floor m) (ceiling m)))
                  (v (/ mi (expt 2 sh))))
             (cond ((> v *max-double-rational*)
                    (if (eq dir 'down) most-positive-double-float 'inf))
                   ((zerop mi) 0d0)
                   ;; mi <= 2^53, so it and the scaled value are exact doubles
                   (t (scale-float (cl:float mi 1d0) (- sh))))))))

;;; Brackets (lo . hi)

(defun hp-pt (q)
  "The bracket (q . q) of the exact rational Q."
  (cons q q))
(defun hp-round (b p)
  "The bracket B with its ends rounded outward to P significant bits."
  (cons (hp-rd (car b) p) (hp-ru (cdr b) p)))
(defun hp-neg (b)
  "The bracket of -x for x in the bracket B."
  (cons (- (cdr b)) (- (car b))))
(defun hp+ (x y p)
  "The bracket of x + y for x in X and y in Y, rounded outward to P bits."
  (hp-round (cons (+ (car x) (car y)) (+ (cdr x) (cdr y))) p))
(defun hp- (x y p)
  "The bracket of x - y for x in X and y in Y, rounded outward to P bits."
  (hp-round (cons (- (car x) (cdr y)) (- (cdr x) (car y))) p))
(defun hp* (x y p)
  "The bracket of x * y for x in X and y in Y (the extremes are at the
corners), rounded outward to P bits."
  (let ((c (list (* (car x) (car y)) (* (car x) (cdr y))
                 (* (cdr x) (car y)) (* (cdr x) (cdr y)))))
    (hp-round (cons (reduce #'min c) (reduce #'max c)) p)))
(defun hp/ (x y p)
  "x / y, or nil if the bracket y contains 0 (more precision is needed)."
  (when (or (plusp (car y)) (minusp (cdr y)))
    (hp* x (cons (/ 1 (cdr y)) (/ 1 (car y))) p)))
(defun hp-scale (b k p)
  "The bracket B times the exact rational K."
  (hp-round (if (minusp k) (cons (* k (cdr b)) (* k (car b)))
                (cons (* k (car b)) (* k (cdr b))))
            p))

(defun hp-sqrt-dn (q p)
  "A lower bound of sqrt(q), q >= 0 rational, good to about P bits."
  (if (zerop q) 0
      (let ((k (+ p 2 (- (floor (hp-ilog2 q) 2)))))
        (/ (isqrt (floor (* q (expt 4 k)))) (expt 2 k)))))

(defun hp-sqrt-up (q p)
  "An upper bound of sqrt(q)."
  (if (zerop q) 0
      (let* ((k (+ p 2 (- (floor (hp-ilog2 q) 2))))
             (n (ceiling (* q (expt 4 k))))
             (r (isqrt n)))
        (/ (if (< (* r r) n) (1+ r) r) (expt 2 k)))))

(defun hp-sqrt (b p)
  "The bracket of sqrt(x) for x in the bracket B (ends >= 0), rounded outward
to P bits."
  (cons (hp-sqrt-dn (car b) p) (hp-sqrt-up (cdr b) p)))

;;; The driver

(defparameter *ziv-start* 64)
(defparameter *ziv-max* 4096)

(defun hp-ziv-both (fn)
  "hp-ziv in both directions at once, from the same brackets: (down . up).
Each direction gives what hp-ziv would give it, but FN is asked for each
precision once, not once per direction."
  (let ((last nil) (down nil) (up nil))
    (loop for p = *ziv-start* then (* 2 p) while (<= p *ziv-max*) do
      (let ((b (funcall fn p)))
        (when (and b (= (car b) (cdr b)))      ; exact: the rational itself
          (return-from hp-ziv-both (cons (or down (car b)) (or up (car b)))))
        (when b
          (setf last b)
          (unless down
            (let ((x (rat-double (car b) 'down)) (y (rat-double (cdr b) 'down)))
              (when (eql x y) (setf down x))))
          (unless up
            (let ((x (rat-double (car b) 'up)) (y (rat-double (cdr b) 'up)))
              (when (eql x y) (setf up x))))
          (when (and down up) (return-from hp-ziv-both (cons down up))))))
    (cons (or down (if last (rat-double (car last) 'down) 'minf))
          (or up (if last (rat-double (cdr last) 'up) 'inf)))))

(defun hp-ziv (fn dir)
  "FN maps a precision p to a bracket of the true value (or nil: try more
precision).  Returns the double next to the true value in direction DIR, or
the exact rational when the bracket is a single point (the value is exact)."
  (let ((last nil))
    (loop for p = *ziv-start* then (* 2 p) while (<= p *ziv-max*) do
      (let ((b (funcall fn p)))
        (when (and b (= (car b) (cdr b)))      ; exact: give the rational itself
          (return-from hp-ziv (car b)))
        (when b
          (setf last b)
          (let ((x (rat-double (car b) dir)) (y (rat-double (cdr b) dir)))
            (when (eql x y) (return-from hp-ziv x))))))
    (cond ((null last) (if (eq dir 'down) 'minf 'inf))
          ((eq dir 'down) (rat-double (car last) 'down))
          (t (rat-double (cdr last) 'up)))))

;;; Series.  Each returns a bracket; terms are carried as brackets too.

(defun hp-atan-inv (n p)
  "atan(1/n) for an integer n >= 2: 1/n - 1/(3 n^3) + 1/(5 n^5) - ...
Summed in whole units of 2^-(p+16), so no fractions need reducing.  As
floor(floor(a/b)/c) = floor(a/(bc)), each term's unit count is the floor of
its true value, so the term lies in [t, t+1] units.  Once 1/n^(2k+1) is
below one unit, so is the rest (alternating, with decreasing terms)."
  (let* ((unit (ash 1 (+ p 16))) (pw (floor unit n)) (n2 (* n n)) (lo 0) (hi 0))
    (loop for k from 0 until (zerop pw) do
      (let ((term (floor pw (+ (* 2 k) 1))))
        (if (evenp k)
            (setf lo (+ lo term) hi (+ hi term 1))
            (setf lo (- lo term 1) hi (- hi term)))
        (setf pw (floor pw n2))))
    (cons (/ (- lo 1) unit) (/ (+ hi 1) unit))))

(defvar *hp-pi* nil "Cache: (precision . bracket of pi).")
(defun hp-pi (p)
  "Bracket of pi, good to at least P bits (Machin: 16 atan(1/5) - 4 atan(1/239))."
  (if (and *hp-pi* (>= (car *hp-pi*) p))
      (cdr *hp-pi*)
      (let* ((q (+ p 10))
             (r (hp- (hp-scale (hp-atan-inv 5 q) 16 q)
                     (hp-scale (hp-atan-inv 239 q) 4 q) q)))
        (setf *hp-pi* (cons p r))
        r)))

(defun hp-atanh-series (x p)
  "atanh(x) for a rational 0 <= x <= 1/2: x + x^3/3 + x^5/5 + ...
After the terms used, the rest is at most (next term) / (1 - x^2) <= 4/3 of it."
  (if (zerop x) (hp-pt 0)
      (let ((x2 (hp-round (hp-pt (* x x)) p)) (pw (hp-pt x)) (lo 0) (hi 0)
            (eps (* x (expt 2 (- (+ p 6))))))
        (loop for k from 0 do
          (let ((term (hp-scale pw (/ 1 (+ (* 2 k) 1)) p)))
            (when (< (cdr term) eps)
              (return (cons lo (hp-ru (+ hi (* 4/3 (cdr term))) p))))
            (setf lo (hp-rd (+ lo (car term)) p) hi (hp-ru (+ hi (cdr term)) p))
            (setf pw (hp* pw x2 p)))))))

(defun hp-atanh-fixed (sl sh f)
  "atanh(x) for every x in [SL, SH] units of 2^-F (integers, 0 <= x <= 1/2),
as a bracket (lo . hi) in the same units: x + x^3/3 + x^5/5 + ...
Like hp-exp-taylor, everything is a whole number of units: the powers of x
and x^2 are rounded down at the low end (floor) and up at the high end
(ceiling), and so are the terms.  All terms are >= 0.  When a term's high end
is under 4 units the loop stops; the rest is at most (that term) / (1 - x^2)
<= 4/3 of it, so 2 times it is added to the high end."
  (let* ((one (ash 1 f))
         (x2l (floor (* sl sl) one)) (x2h (ceiling (* sh sh) one))
         (pl sl) (ph sh) (lo 0) (hi 0))
    (loop for d from 1 by 2 do
      (let ((tl (floor pl d)) (th (ceiling ph d)))
        (when (< th 4) (return (cons lo (+ hi (* 2 th)))))
        (setf lo (+ lo tl) hi (+ hi th)
              pl (floor (* pl x2l) one) ph (ceiling (* ph x2h) one))))))

(defun hp-atanh-small (x p)
  "atanh(x) for a rational |x| <= 1/2.  Increasing and odd.  The series is
summed once over the bracket of x in units of 2^-f (hp-atanh-fixed).  x may
be tiny (log of a number near 1), so f grows with 1/x: f = p + 8 bits past
x's leading bit, and the bracket is good to about p bits relative to x."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-atanh-small (- x) p)))
        (t (let* ((f (+ p 8 (max 0 (- (hp-ilog2 x)))))
                  (n (ash (numerator x) f)) (d (denominator x))
                  (b (hp-atanh-fixed (floor n d) (ceiling n d) f))
                  (unit (ash 1 f)))
             (hp-round (cons (/ (car b) unit) (/ (cdr b) unit)) p)))))

(defvar *hp-ln2* nil)
(defun hp-ln2 (p)
  "Bracket of log 2 = 2 atanh(1/3)."
  (if (and *hp-ln2* (>= (car *hp-ln2*) p))
      (cdr *hp-ln2*)
      (let ((r (hp-scale (hp-atanh-series 1/3 (+ p 10)) 2 (+ p 10))))
        (setf *hp-ln2* (cons p r))
        r)))

(defun hp-exp-taylor (sl sh f)
  "e^s for every s in [SL, SH] units of 2^-F (integers, |s| <= 1/2), as a
bracket (lo . hi) in the same units.  Everything is a whole number of units,
so no fractions need reducing: each term is the one before times s/k, taken
over the corners of the two brackets, the low end rounded down (floor) and
the high end up (ceiling), so each term's bracket holds the true term for
every s in [SL, SH].  After the terms used, the rest is at most 2 times the
next term (|s| <= 1/2), and the loop stops when that term is under 4 units."
  (let* ((one (ash 1 f)) (lo one) (hi one) (tl one) (th one))
    (loop for k from 1 do
      (let ((c1 (* tl sl)) (c2 (* tl sh)) (c3 (* th sl)) (c4 (* th sh))
            (d (* k one)))
        (setf tl (floor (min c1 c2 c3 c4) d)
              th (ceiling (max c1 c2 c3 c4) d)))
      (let ((m (max (abs tl) (abs th))))
        (when (< m 4)
          (return (cons (- lo (* 2 m)) (+ hi (* 2 m)))))
        (setf lo (+ lo tl) hi (+ hi th))))))

(defparameter *hp-exp-limit* 1000
  "hp-exp is used for |x| < this; callers deal with larger arguments.")

(defun hp-exp (x p)
  "Bracket of e^x for a rational x with |x| < *hp-exp-limit*.
x = k log 2 + r with |r| about 0.35 or less, e^r = (e^(r/64))^64, times 2^k.
The series and the squaring are done in whole units of 2^-f (hp-exp-taylor),
so that no fractions need reducing: e^(r/64) is near 1, so f bits after the
point are about f significant bits.  Squaring a bracket of positive values:
the low end rounded down, the high end up."
  (if (zerop x)
      (hp-pt 1)
      (let* ((k (round x 6931471805599453/10000000000000000))
             (q (+ p 24 (integer-length k)))
             (r (hp- (hp-pt x) (hp-scale (hp-ln2 q) k q) q))
             (f (+ q 8))
             (unit/64 (ash 1 (- f 6)))           ; r/64 in units of 2^-f
             (b (hp-exp-taylor (floor (* (car r) unit/64))
                               (ceiling (* (cdr r) unit/64)) f)))
        (dotimes (i 6)
          (setf b (cons (ash (* (car b) (car b)) (- f))
                        (- (ash (- (* (cdr b) (cdr b))) (- f))))))
        (let ((scale (expt 2 (- k f))))
          (hp-round (cons (* (car b) scale) (* (cdr b) scale)) q)))))

(defun hp-exp-b (b p)
  "e^x over a bracket B of arguments (increasing).  An argument past
*hp-exp-limit* is answered by a stand-in that rounds the same way: 2^1100
(above every double) or 2^-1100 (between 0 and the smallest double).  Only use
the result for rounding, not in further arithmetic or comparisons; a caller
that compares (pow-end) raises the limit, which moves the stand-ins too."
  (flet ((at (x)
           (cond ((>= x *hp-exp-limit*) (hp-pt (expt 2 (+ *hp-exp-limit* 100))))
                 ((<= x (- *hp-exp-limit*))
                  (hp-pt (expt 2 (- (+ *hp-exp-limit* 100)))))
                 (t (hp-exp x p)))))
    (let ((lo (hp-rd (car b) p)) (hi (hp-ru (cdr b) p)))
      (if (= lo hi)
          (at lo)                       ; a point: one e^x gives both ends
          (cons (car (at lo)) (cdr (at hi)))))))

(defun hp-log (x p)
  "Bracket of log x for a rational x > 0.  x = 2^e m with m in [1/sqrt 2, sqrt 2],
log m = 2 atanh((m-1)/(m+1)), and |(m-1)/(m+1)| <= 0.172."
  (if (= x 1)
      (hp-pt 0)
      (let* ((e (hp-ilog2 x)) (m (/ x (expt 2 e))))
        (when (> (* m m) 2) (setf m (/ m 2) e (1+ e)))
        (let* ((q (+ p 20 (integer-length e)))
               (lm (hp-scale (hp-atanh-small (/ (- m 1) (+ m 1)) q) 2 q)))
          (if (zerop e) lm (hp+ lm (hp-scale (hp-ln2 q) e q) q))))))

(defun hp-log1p (u p)
  "Bracket of log(1+u) for a rational u > -1, accurate when u is tiny:
log(1+u) = 2 atanh(u/(2+u))."
  (let ((tq (/ u (+ 2 u))))
    (if (<= (abs tq) 1/2)
        (hp-scale (hp-atanh-small tq p) 2 p)
        (hp-log (+ 1 u) p))))

;;; Trigonometric

(defun hp-reduce-half-pi (x p)
  "x = k pi/2 + r.  Returns k and a bracket of r, |r| <= about pi/4."
  (let* ((q (+ p 24 (max 0 (+ 2 (hp-ilog2 x)))))
         (pib (hp-pi q))
         (h (cons (/ (car pib) 2) (/ (cdr pib) 2)))
         (k (round x (/ (+ (car h) (cdr h)) 2))))
    (values k (hp- (hp-pt x) (hp-scale h k q) q))))

(defun hp-fix-bits (m p)
  "Bits after the point for a fixed-point series whose answer is about M
(a rational > 0) and must be good to P bits: P + 8, plus more for a small M."
  (+ p 8 (max 0 (- (hp-ilog2 m)))))

(defun hp-units (q f rounding)
  "The rational Q in whole units of 2^-F, ROUNDING (floor or ceiling)."
  (funcall rounding (ash (numerator q) f) (denominator q)))

(defun hp-from-units (b f p)
  "The bracket B of whole units of 2^-F as rationals, rounded outward to P bits."
  (let ((u (ash 1 f)))
    (hp-round (cons (/ (car b) u) (/ (cdr b) u)) p)))

(defun hp-square-units (sl sh one)
  "The bracket of x^2 for x in [SL, SH] units (ONE = one unit's count for 1)."
  (cond ((>= sl 0) (cons (floor (* sl sl) one) (ceiling (* sh sh) one)))
        ((<= sh 0) (cons (floor (* sh sh) one) (ceiling (* sl sl) one)))
        (t (cons 0 (ceiling (max (* sl sl) (* sh sh)) one)))))

(defun hp-alt-series (lo hi tl th r2l r2h one dfn)
  "Sum an alternating series in whole units, starting from the sum so far
[LO, HI] and the last term [TL, TH]: each next term is the last times -x^2
(x^2 in [R2L, R2H]) over (funcall DFN k) for k = 1, 2, ...  The term's
bracket is taken over the corners, the low end rounded down and the high end
up, so it holds the true term for every x.  The terms decrease (|x| <= 1.2),
so once a term is under 4 units the rest is at most that term."
  (loop for k from 1 do
    (let* ((d (* (funcall dfn k) one))
           (c1 (* tl r2l)) (c2 (* tl r2h)) (c3 (* th r2l)) (c4 (* th r2h)))
      (setf tl (floor (- (max c1 c2 c3 c4)) d)
            th (ceiling (- (min c1 c2 c3 c4)) d)))
    (let ((m (max (abs tl) (abs th))))
      (when (< m 4) (return (cons (- lo m) (+ hi m))))
      (setf lo (+ lo tl) hi (+ hi th)))))

(defun hp-sin-r (r p)
  "sin over a small bracket R (|r| < 1.2): r - r^3/3! + ..., summed once over
the whole bracket in whole units of 2^-f (hp-alt-series), so no fractions
need reducing.  f grows as r gets small, so the answer stays good to about P
bits relative to r."
  (let ((m (max (abs (car r)) (abs (cdr r)))))
    (if (zerop m)
        (hp-pt 0)
        (let* ((f (hp-fix-bits m p)) (one (ash 1 f))
               (sl (hp-units (car r) f #'floor)) (sh (hp-units (cdr r) f #'ceiling))
               (r2 (hp-square-units sl sh one)))
          (hp-from-units
           (hp-alt-series sl sh sl sh (car r2) (cdr r2) one
                          (lambda (k) (* (* 2 k) (+ (* 2 k) 1))))
           f p)))))

(defun hp-cos-r (r p)
  "cos over a small bracket R (|r| < 1.2): 1 - r^2/2! + ..., summed once over
the whole bracket in whole units (hp-alt-series).  cos r <= 1, so the high
end is at most 1."
  (let* ((f (+ p 8)) (one (ash 1 f))
         (sl (hp-units (car r) f #'floor)) (sh (hp-units (cdr r) f #'ceiling))
         (r2 (hp-square-units sl sh one))
         (b (hp-alt-series one one one one (car r2) (cdr r2) one
                           (lambda (k) (* (- (* 2 k) 1) (* 2 k))))))
    (hp-from-units (cons (car b) (min one (cdr b))) f p)))

(defun hp-sin (x p)
  "A bracket of sin(x) for the exact rational X, at P bits: X is reduced by
multiples of pi/2, then the quadrant picks sin or cos of the remainder and
its sign."
  (if (zerop x) (hp-pt 0)
      (multiple-value-bind (k r) (hp-reduce-half-pi x p)
        (case (mod k 4)
          (0 (hp-sin-r r p)) (1 (hp-cos-r r p))
          (2 (hp-neg (hp-sin-r r p))) (t (hp-neg (hp-cos-r r p)))))))

(defun hp-cos (x p)
  "A bracket of cos(x) for the exact rational X, at P bits: X is reduced by
multiples of pi/2, then the quadrant picks cos or sin of the remainder and
its sign."
  (if (zerop x) (hp-pt 1)
      (multiple-value-bind (k r) (hp-reduce-half-pi x p)
        (case (mod k 4)
          (0 (hp-cos-r r p)) (1 (hp-neg (hp-sin-r r p)))
          (2 (hp-neg (hp-cos-r r p))) (t (hp-sin-r r p))))))

(defun hp-tan (x p)
  "tan x = sin r / cos r (k even) or -cos r / sin r (k odd); nil if the
divisor's bracket holds 0 (needs more precision)."
  (if (zerop x) (hp-pt 0)
      (multiple-value-bind (k r) (hp-reduce-half-pi x p)
        (let ((s (hp-sin-r r p)) (c (hp-cos-r r p)))
          (if (evenp k) (hp/ s c p)
              (let ((b (hp/ c s p))) (and b (hp-neg b))))))))

(defun hp-atan-fixed (sl sh f)
  "atan x for every x in [SL, SH] units of 2^-F (0 <= x <= 1/4), as a bracket
in the same units: x - x^3/3 + x^5/5 - ...  Whole units only: the powers of x
are rounded down at the low end and up at the high end, and so are the
terms.  Alternating with decreasing terms, so once a term is under 4 units
the rest is at most that term."
  (let* ((one (ash 1 f))
         (x2l (floor (* sl sl) one)) (x2h (ceiling (* sh sh) one))
         (pl sl) (ph sh) (lo 0) (hi 0))
    (loop for d from 1 by 2 for plus = t then (not plus) do
      (let ((tl (floor pl d)) (th (ceiling ph d)))
        (when (< th 4) (return (cons (- lo th) (+ hi th))))
        (if plus
            (setf lo (+ lo tl) hi (+ hi th))
            (setf lo (- lo th) hi (- hi tl)))
        (setf pl (floor (* pl x2l) one) ph (ceiling (* ph x2h) one))))))

(defun hp-atan-b (lo hi p)
  "Bracket of atan x for every x in [LO, HI] (rationals; atan is increasing).
Past 1: atan x = pi/2 - atan(1/x).  Up to 1: atan x = 2 atan(x / (1 +
sqrt(1+x^2))), twice, so the series' argument is <= tan(pi/16); then the
series runs once over the bracket (hp-atan-fixed)."
  (cond ((and (zerop lo) (zerop hi)) (hp-pt 0))
        ((minusp hi) (hp-neg (hp-atan-b (- hi) (- lo) p)))
        ((or (minusp lo) (and (<= lo 1) (> hi 1)))   ; across 0 or 1: each end
         (cons (car (hp-atan-b lo lo p)) (cdr (hp-atan-b hi hi p))))
        ((> lo 1)
         (let ((q (+ p 10)))
           (hp- (hp-scale (hp-pi q) 1/2 q) (hp-atan-b (/ 1 hi) (/ 1 lo) q) q)))
        (t
         (let ((q (+ p 10)))
           (flet ((half (y dir)
                    (if (eq dir 'down)
                        (hp-rd (/ y (+ 1 (hp-sqrt-up (+ 1 (* y y)) q))) q)
                        (hp-ru (/ y (+ 1 (hp-sqrt-dn (+ 1 (* y y)) q))) q))))
             (let* ((l (half (half (hp-rd lo q) 'down) 'down))
                    (h (half (half (hp-ru hi q) 'up) 'up)))
               (if (zerop h)
                   (hp-pt 0)
                   (let* ((f (hp-fix-bits h q))
                          (b (hp-atan-fixed (hp-units l f #'floor)
                                            (hp-units h f #'ceiling) f)))
                     (hp-from-units (cons (* 4 (car b)) (* 4 (cdr b))) f p)))))))))

(defun hp-atan (x p)
  "Bracket of atan x for a rational x."
  (hp-atan-b x x p))

;;; More functions at a point.  Each takes an exact rational and a precision and
;;; returns a bracket.  Stand-ins: where a value is certainly beyond the
;;; doubles, a bracket that rounds the same way is returned (see hp-exp-b).

(defparameter *hp-huge* (cons (expt 2 1100) (expt 2 1101))
  "Stand-in for a value above every double.")

(defun hp-exp* (x p)
  "A bracket of exp(x) for the exact rational X, at P bits."
  (hp-exp-b (hp-pt x) p))

(defun hp-asin (x p)
  "asin x, |x| <= 1: atan(x / sqrt(1 - x^2)).  Odd and increasing."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-asin (- x) p)))
        ((= x 1) (hp-scale (hp-pi (+ p 4)) 1/2 p))
        (t (let* ((q (+ p 10)) (w (* (- 1 x) (+ 1 x))))
             (hp-round (hp-atan-b (hp-rd (/ x (hp-sqrt-up w q)) q)
                                  (hp-ru (/ x (hp-sqrt-dn w q)) q) q)
                       p)))))

(defun hp-acos (x p)
  "acos x, |x| <= 1: 2 atan(sqrt((1-x)/(1+x))), no cancellation near 1."
  (cond ((= x 1) (hp-pt 0))
        ((= x -1) (hp-pi p))
        (t (let* ((q (+ p 10)) (z (/ (- 1 x) (+ 1 x))))
             (hp-scale (hp-atan-b (hp-rd (hp-sqrt-dn z q) q) (hp-ru (hp-sqrt-up z q) q) q)
                       2 p)))))

(defun hp-atan2 (y x p)
  "atan2(y, x) in [-pi, pi], for rationals, not both 0."
  (let ((q (+ p 10)))
    (cond ((plusp x) (hp-atan (/ y x) p))
          ((zerop x) (hp-scale (hp-pi q) (if (plusp y) 1/2 -1/2) p))
          ((zerop y) (hp-pi p))
          ((plusp y) (hp+ (hp-pi q) (hp-atan (/ y x) q) p))
          (t (hp- (hp-atan (/ y x) q) (hp-pi q) p)))))

(defun hp-sinh-series (x p)
  "sinh x for a rational 0 < x <= 1/2: x + x^3/3! + ..., in whole units of
2^-f (f grows as x gets small).  All terms are > 0, and the rest after the
terms used is at most 2 times the next term."
  (let* ((f (hp-fix-bits x p)) (one (ash 1 f))
         (sl (hp-units x f #'floor)) (sh (hp-units x f #'ceiling))
         (x2l (floor (* sl sl) one)) (x2h (ceiling (* sh sh) one))
         (lo sl) (hi sh) (tl sl) (th sh))
    (hp-from-units
     (loop for k from 1 do
       (let ((d (* (* 2 k) (+ (* 2 k) 1) one)))
         (setf tl (floor (* tl x2l) d) th (ceiling (* th x2h) d)))
       (when (< th 4) (return (cons lo (+ hi (* 2 th)))))
       (setf lo (+ lo tl) hi (+ hi th)))
     f p)))

(defun hp-sinh (x p)
  "sinh x: series near 0, else (E - 1/E)/2 with E = e^x (increasing in E)."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-sinh (- x) p)))
        ((>= x *hp-exp-limit*) *hp-huge*)
        ((<= x 1/2) (hp-sinh-series x p))
        (t (let* ((q (+ p 10)) (e (hp-exp x q)))
             (hp-round (cons (/ (- (car e) (/ 1 (car e))) 2)
                             (/ (- (cdr e) (/ 1 (cdr e))) 2))
                       p)))))

(defun hp-cosh (x p)
  "cosh x = (E + 1/E)/2, E = e^|x| >= 1 (increasing in E)."
  (let ((x (abs x)))
    (cond ((zerop x) (hp-pt 1))
          ((>= x *hp-exp-limit*) *hp-huge*)
          (t (let* ((q (+ p 10)) (e (hp-exp x q)))
               (hp-round (cons (/ (+ (car e) (/ 1 (car e))) 2)
                               (/ (+ (cdr e) (/ 1 (cdr e))) 2))
                         p))))))

(defun hp-tanh (x p)
  "tanh x = sinh x / cosh x; for x >= 40, 1 - 2^-100 < tanh x < 1."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-tanh (- x) p)))
        ((>= x 40) (cons (- 1 (expt 2 -100)) 1))
        (t (let ((q (+ p 10))) (hp/ (hp-sinh x q) (hp-cosh x q) p)))))

(defun hp-log1p-b (lo hi p)
  "log(1+u) over u in [lo, hi] (increasing), u > -1."
  (cons (car (hp-log1p (hp-rd lo p) p)) (cdr (hp-log1p (hp-ru hi p) p))))

(defun hp-asinh (x p)
  "asinh x = log1p(x + x^2/(1 + sqrt(1+x^2))) for small x, else
log(x + sqrt(x^2+1)).  Odd and increasing."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-asinh (- x) p)))
        (t (let* ((q (+ p 10)) (w (+ 1 (* x x))))
             (if (<= x 1/2)
                 (hp-round (hp-log1p-b (+ x (/ (* x x) (+ 1 (hp-sqrt-up w q))))
                                       (+ x (/ (* x x) (+ 1 (hp-sqrt-dn w q)))) q)
                           p)
                 (hp-round (cons (car (hp-log (hp-rd (+ x (hp-sqrt-dn w q)) q) q))
                                 (cdr (hp-log (hp-ru (+ x (hp-sqrt-up w q)) q) q)))
                           p))))))

(defun hp-acosh (x p)
  "acosh x, x >= 1: log1p(y + sqrt(y(y+2))), y = x - 1 exact."
  (if (= x 1) (hp-pt 0)
      (let* ((q (+ p 10)) (y (- x 1)) (w (* y (+ y 2))))
        (hp-round (hp-log1p-b (+ y (hp-sqrt-dn w q)) (+ y (hp-sqrt-up w q)) q) p))))

(defun hp-atanh (x p)
  "atanh x, |x| < 1: the series for |x| <= 1/2, else log((1+x)/(1-x))/2."
  (if (<= (abs x) 1/2)
      (hp-atanh-small x p)
      (hp-scale (hp-log (/ (+ 1 x) (- 1 x)) (+ p 2)) 1/2 p)))

(defun hp-expm1 (x p)
  "e^x - 1, accurate for tiny x (series for |x| <= 1/2)."
  (cond ((zerop x) (hp-pt 0))
        ((>= x *hp-exp-limit*) *hp-huge*)
        ((<= x (- *hp-exp-limit*)) (cons -1 (+ -1 (expt 2 -1100))))
        ((<= (abs x) 1/2)
         (let ((lo x) (hi x) (term (hp-pt x)) (eps (* (abs x) (expt 2 (- (+ p 6))))))
           (loop for k from 2 do
             (setf term (hp-scale term (/ x k) p))
             (let ((m (max (abs (car term)) (abs (cdr term)))))
               (when (< m eps)
                 (return (cons (hp-rd (- lo (* 2 m)) p) (hp-ru (+ hi (* 2 m)) p))))
               (setf lo (hp-rd (+ lo (car term)) p) hi (hp-ru (+ hi (cdr term)) p))))))
        (t (let ((e (hp-exp x (+ p 10)))) (hp-round (cons (1- (car e)) (1- (cdr e))) p)))))

(defun hp-log1p* (x p)
  "A bracket of log(1 + x) for the exact rational X, at P bits; exactly 0 at x
= 0."
  (if (zerop x) (hp-pt 0) (hp-log1p x p)))

(defun power-of-p (x base)
  "k if the rational x is exactly base^k (k an integer), else nil."
  (let ((n (numerator x)) (d (denominator x)) (k 0))
    (cond ((and (= d 1) (plusp n))
           (loop while (zerop (mod n base)) do (setf n (/ n base)) (incf k))
           (and (= n 1) k))
          ((= n 1)
           (loop while (zerop (mod d base)) do (setf d (/ d base)) (decf k))
           (and (= d 1) k)))))

(defun hp-exp2 (x p)
  "2^x: exact for an integer x; else e^(x log 2)."
  (cond ((and (integerp x) (< (abs x) 2000)) (hp-pt (expt 2 x)))
        ((>= x 2000) *hp-huge*)
        ((<= x -2000) (cons (expt 2 -2200) (expt 2 -2199)))
        (t (let ((q (+ p 20 (integer-length (floor (abs x))))))
             (hp-exp-b (hp-scale (hp-ln2 q) x q) p)))))

(defun hp-ln10 (p)
  "A bracket of log(10), at P bits."
  (hp-log 10 p))

(defun hp-exp10 (x p)
  "10^x: exact for an integer x; else e^(x log 10)."
  (cond ((and (integerp x) (< (abs x) 400)) (hp-pt (expt 10 x)))
        ((>= x 400) *hp-huge*)
        ((<= x -400) (cons (expt 10 -440) (expt 10 -439)))
        (t (let ((q (+ p 20 (integer-length (floor (abs x))))))
             (hp-exp-b (hp-scale (hp-ln10 q) x q) p)))))

(defun hp-log2 (x p)
  "log2 x: exact for powers of 2."
  (let ((k (power-of-p x 2)))
    (if k (hp-pt k)
        (let ((q (+ p 10))) (hp/ (hp-log x q) (hp-ln2 q) p)))))

(defun hp-log10 (x p)
  "log10 x: exact for powers of 10."
  (let ((k (power-of-p x 10)))
    (if k (hp-pt k)
        (let ((q (+ p 10))) (hp/ (hp-log x q) (hp-ln10 q) p)))))

(defun hp-pow (x y p)
  "x^y for rationals x > 0, y: exact when the answer is rational (and small
enough to form), else e^(y log x)."
  (let ((v (and (< (abs y) 100000) (exact-power x y))))
    (if v (hp-pt v)
        (let* ((q (+ p 20 (max 0 (integer-length (ceiling (abs y))))))
               (l (hp-log x q)))
          (hp-exp-b (hp-scale l y q) p)))))

(defun hp-rootn (x n p)
  "The real n-th root x^(1/n), n a nonzero integer; for odd n, x may be < 0."
  (cond ((zerop x) (hp-pt 0))
        ((minusp x) (hp-neg (hp-rootn (- x) n p)))
        (t (hp-pow x (/ 1 n) p))))

(defun rational-sqrt (x)
  "The square root of the rational X >= 0 if it is rational, else nil."
  (let* ((n (numerator x)) (d (denominator x)) (rn (isqrt n)) (rd (isqrt d)))
    (and (= (* rn rn) n) (= (* rd rd) d) (/ rn rd))))

(defun hp-sqrt* (x p)
  "sqrt(x), exact when it is rational."
  (let ((r (rational-sqrt x)))
    (if r (hp-pt r) (hp-round (hp-sqrt (hp-pt x) (+ p 4)) p))))

(defun hp-hypot (x y p)
  "A bracket of sqrt(x^2 + y^2) for exact rationals X and Y, at P bits."
  (hp-sqrt* (+ (* x x) (* y y)) p))

(defun hp-rsqrt (x p)
  "1/sqrt(x), x > 0, exact when it is rational."
  (let ((r (rational-sqrt x)) (s (hp-sqrt (hp-pt x) (+ p 4))))
    (if r (hp-pt (/ 1 r))
        (hp-round (cons (/ 1 (cdr s)) (/ 1 (car s))) p))))

;;; ------------------------------------------------------------------
;;; 2. Constants
;;; ------------------------------------------------------------------
;;; The digits come from mpmath at 520 digits and were re-checked against
;;; mpmath in the test script.  pi = *pi-digits* / 10^400 to the last digit
;;; shown, so  *pi-digits*/10^400 <= pi < (*pi-digits*+1)/10^400.

(defparameter *pi-digits*
  (parse-integer
   (concatenate 'string
   "3141592653589793238462643383279502884197169399375105820974944592307816"
   "4062862089986280348253421170679821480865132823066470938446095505822317"
   "2535940812848111745028410270193852110555964462294895493038196442881097"
   "5665933446128475648233786783165271201909145648566923460348610454326648"
   "2133936072602491412737245870066063155881748815209209628292540917153643"
   "678925903600113305305488204665213841469519415116094")))

(defparameter *e-digits*
  (parse-integer
   (concatenate 'string
   "2718281828459045235360287471352662497757247093699959574966967627724076"
   "630353547594571382178525166427427466391932003059921")))

(defparameter *pi-lo* (/ *pi-digits* (expt 10 400)))
(defparameter *pi-hi* (/ (1+ *pi-digits*) (expt 10 400)))
(defparameter *e-lo* (/ *e-digits* (expt 10 120)))
(defparameter *e-hi* (/ (1+ *e-digits*) (expt 10 120)))

(defun round-bracket (lo hi digits)
  "Shorten the rational bracket (LO HI) to DIGITS decimal places, outward."
  (let ((scale (expt 10 digits)))
    (list (/ (floor (* lo scale)) scale) (/ (ceiling (* hi scale)) scale))))

(defun interval-pi (&optional (digits 40))
  "Exact rational interval (lo hi) containing pi, DIGITS decimal places wide
(default 40, at most 400)."
  (assert (and (integerp digits) (<= 0 digits 400)))
  (round-bracket *pi-lo* *pi-hi* digits))

(defun interval-e (&optional (digits 40))
  "Exact rational interval (lo hi) containing e, DIGITS decimal places wide
(default 40, at most 120)."
  (assert (and (integerp digits) (<= 0 digits 120)))
  (round-bracket *e-lo* *e-hi* digits))

(defun interval-pi-over-2 (&optional (digits 40))
  "Exact rational interval containing pi/2, DIGITS decimal places wide
(default 40, at most 400).  Halving the 400-digit bracket is exact."
  (assert (and (integerp digits) (<= 0 digits 400)))
  (round-bracket (/ *pi-lo* 2) (/ *pi-hi* 2) digits))

(defun interval-2pi (&optional (digits 40))
  "Rational interval containing 2*pi (doubling is exact)."
  (mapcar (lambda (q) (* q 2)) (interval-pi digits)))

(defun interval-pi-double ()
  "Interval of two adjacent doubles containing pi: (3.141592653589793d0 3.1415926535897936d0)."
  (list (rat-double *pi-lo* 'down) (rat-double *pi-hi* 'up)))

(defun interval-e-double ()
  "Interval of two adjacent doubles containing e."
  (list (rat-double *e-lo* 'down) (rat-double *e-hi* 'up)))

;;; ------------------------------------------------------------------
;;; 3. Tight X^Y (the X^Y that Maxima uses for fractional powers)
;;; ------------------------------------------------------------------

(defun integer-root (n q)
  "Largest integer r with r^q <= n, for integers n >= 0 and q >= 1.
Newton's method on integers: start above the root, and go down while it falls."
  (cond ((< n 2) n)
        ((= q 1) n)
        (t (let ((x (ash 1 (ceiling (integer-length n) q)))) ; x^q >= n
             (loop
               (let ((y (floor (+ (* (1- q) x) (floor n (expt x (1- q)))) q)))
                 (if (< y x) (setf x y) (return x))))))))

(defun exact-root (r q)
  "The q-th root of the rational R >= 0 if it is rational, else nil."
  (let* ((n (numerator r)) (d (denominator r))
         (rn (integer-root n q)) (rd (integer-root d q)))
    (when (and (= (expt rn q) n) (= (expt rd q) d))
      (/ rn rd))))

(defparameter *exact-bit-limit* 20000
  "Exact powers are only formed if the answer needs about this many bits or fewer.")

(defun bounded-expt (r p)
  "r^p for an integer p, or nil if it needs more than *exact-bit-limit* bits."
  (and (<= (* (abs p) (+ (integer-length (numerator r)) (integer-length (denominator r))))
           *exact-bit-limit*)
       (expt r p)))

(defun exact-power (x y)
  "x^y as an exact rational for rational x > 0 and rational y, or nil if it is
not rational, or too big to form.  (4 1/2) -> 2, (8 -2/3) -> 1/4, (2 1/2) -> nil."
  (let ((n (numerator x)) (d (denominator x))
        (p (numerator y)) (q (denominator y)))
    (cond ((= x 1) 1)
          ((= q 1) (bounded-expt x p))
          ;; a rational q-th root of n/d other than 1 needs n or d >= 2^q
          ((> q (max (integer-length n) (integer-length d))) nil)
          (t (let ((r (exact-root x q)))
               (and r (bounded-expt r p)))))))

(defun expt-i-tight (x y)
  "Enclosure (lo hi) of x^y at a corner of interval-interval, for x >= 0.
X, Y: numbers or inf / minf, read as limits exactly as expt-i does
(those cases return a point such as (0 0) or (inf inf)).  Otherwise x^y is
evaluated by hp-pow (section 1): an exact rational when x^y is rational and
small enough to form, else the two doubles around it (correctly rounded).
With a float x or y the ends are doubles."
  (cond ((or (inf-p x y) (zero-p x))
         (let ((v (expt-i x y))) (list v v)))
        (t (let ((rx (rational x)) (ry (rational y)))
             (round-pair (pdn #'hp-pow rx ry) (pup #'hp-pow rx ry) (fl-p x y))))))

(defun interval-interval-tight (a b c d)
  "The same as interval-interval, which is itself tight since the migration
(section 0); the name is kept for older callers."
  (interval-interval a b c d))

(defun pos-frac-power (lo hi y)
  "Range of x^y for x in [lo,hi], 0 <= lo <= hi (hi may be inf), y a rational.
x^y is increasing for y > 0 and decreasing for y < 0, so only the ends matter."
  (cond ((zerop y) (list 1 1))
        ((and (minusp y) (zero-p hi)) nil)   ; {0}^negative is undefined, as in interval-interval
        ((plusp y) (list (first (expt-i-tight lo y))
                         (second (expt-i-tight hi y))))
        (t (list (first (expt-i-tight hi y))
                 (second (expt-i-tight lo y))))))

(defun interval-expt-frac (a b p q)
  "X^(p/q) for a point exponent p/q (integers, q > 0).
Meaning: the real q-th root of x, then the power p.
 - q even: only x >= 0 is real, so a base wholly below 0 gives nil and a base
   reaching below 0 is clipped to start at 0 (same as interval-interval).
 - q odd (this includes whole-number exponents, q = 1): the real root exists
   for negative x too, with the sign of x, so negative bases are kept.
   (-8)^(1/3) = -2.  DESIGN DECISION: interval-interval says negative base
   means nil; this function is the only place that gives odd roots.
 - {0}^(negative) is nil (as in interval-interval); an interval that only
   touches 0, such as [0,2], gets the limit inf at its high end.
Uses the monotone corner enclosures of expt-i-tight, so it is rigorous for
floats too; (4 9) with 1/2 gives exactly (2 3)."
  (cond ((or (null a) (null b) (bad-interval-p a b)) nil)
        (t
         (assert (and (integerp p) (integerp q) (plusp q)))
         (let* ((g (cl:gcd p q)) (p (/ p g)) (q (/ q g)) (y (/ p q)))
           (cond
             ((evenp q)
              (cond ((and (numberp b) (minusp b)) nil)
                    (t (pos-frac-power (if (or (eq a 'minf) (minusp a)) 0 a) b y))))
             ;; q odd: positive part and negative part, then the hull
             (t
              (let* ((pos (when (or (eq b 'inf) (not (minusp b)))
                            (pos-frac-power (if (or (eq a 'minf) (minusp a)) 0 a) b y)))
                     (neg (when (or (eq a 'minf) (minusp a))
                            ;; |x| runs over [max(0,-b), -a]
                            (let ((r (pos-frac-power
                                      (if (or (eq b 'inf) (not (minusp b))) 0 (- b))
                                      (flip-sign a) y)))
                              (if (oddp p)
                                  (list (flip-sign (second r)) (flip-sign (first r)))
                                  r)))))
                (cond ((null neg) pos)
                      ((null pos) neg)
                      (t (interval-hull (first pos) (second pos)
                                        (first neg) (second neg)))))))))))

;;; ------------------------------------------------------------------
;;; 4. Interval functions (IEEE 1788, set-based flavor)
;;; ------------------------------------------------------------------
;;; Conventions, as in the rest of the library: an interval is two arguments
;;; lo hi; the result is (lo hi), or nil for the empty set.  If any endpoint
;;; given is a float, the answer's ends are doubles, rounded outward (the
;;; tightest doubles: the evaluations in section 1 are correctly rounded).  If
;;; every endpoint is an exact rational, an answer that is exactly a rational
;;; (exp 0 = 1, sqrt 4 = 2, log2 8 = 3, ...) stays an exact rational.
;;;
;;; Each function's domain follows IEEE 1788 Table 9.1: the answer is the
;;; hull of f(x) over the x in the input interval where f is defined (so
;;; sqrt([-4, 9]) = [0, 3], and sqrt([-4, -1]) is empty).  Limits at
;;; infinity are used for infinite ends (exp(minf) = 0, atan(inf) = pi/2).

(defun fl-p (&rest xs)
  "True if any endpoint given is a float: then the answer is given in doubles."
  (some #'floatp xs))

(defun ex (x)
  "An endpoint as an exact value: a float becomes the rational it equals."
  (if (numberp x) (rational x) x))

(defun pdn (fn &rest args)
  "Largest double <= fn(args) (or the exact rational, when exact)."
  (hp-ziv (lambda (p) (apply fn (append args (list p)))) 'down))

(defun pup (fn &rest args)
  "Smallest double >= fn(args) (or the exact rational, when exact)."
  (hp-ziv (lambda (p) (apply fn (append args (list p)))) 'up))

(defun fin (v dir fl)
  "Finish one end: with float inputs (FL), an exact rational is rounded to a
double in direction DIR.  Symbols (inf, minf) and doubles pass through."
  (if (and fl (rationalp v)) (rat-double v dir) v))

(defun round-pair (lo hi fl)
  "The interval (lo hi) as a result: with float inputs (FL), exact rational
ends are rounded outward to doubles, LO down and HI up."
  (list (fin lo 'down fl) (fin hi 'up fl)))

(defun x< (x y)
  "x < y for endpoints that may be inf or minf."
  (cond ((eq x y) nil)
        ((or (eq x 'minf) (eq y 'inf)) t)
        ((or (eq x 'inf) (eq y 'minf)) nil)
        (t (< x y))))

(defun x<= (x y)
  "x <= y for endpoints that may be inf or minf."
  (not (x< y x)))
(defun x= (x y)
  "x = y for endpoints that may be inf or minf."
  (and (x<= x y) (x<= y x)))
(defun xmin (x y)
  "The smaller of two endpoints that may be inf or minf."
  (if (x< y x) y x))
(defun xmax (x y)
  "The larger of two endpoints that may be inf or minf."
  (if (x< x y) y x))

(defun const-dn (fn &rest args)
  "Rounded-down value of a constant bracket function such as hp-pi."
  (rat-double (car (apply fn (append args (list 200)))) 'down))
(defun const-up (fn &rest args)
  "The double just above a constant: FN is a bracket function of the precision
(such as hp-pi), called at 200 bits with ARGS first. Not used at present."
  (rat-double (cdr (apply fn (append args (list 200)))) 'up))

(defun half-pi-dn ()
  "The largest double <= pi/2. Not used at present."
  (rat-double (/ (car (hp-pi 200)) 2) 'down))
(defun half-pi-up ()
  "The smallest double >= pi/2 (the limit of atan at inf)."
  (rat-double (/ (cdr (hp-pi 200)) 2) 'up))
(defun pi-dn ()
  "The largest double <= pi. Not used at present."
  (rat-double (car (hp-pi 200)) 'down))
(defun pi-up ()
  "The smallest double >= pi. Not used at present."
  (rat-double (cdr (hp-pi 200)) 'up))

(defun increasing (fn a b lim-lo lim-hi fl)
  "f over [a,b] for an increasing f; LIM-LO and LIM-HI are f(minf), f(inf).
The limits are exact values (0, -1, 1, inf ...).  For a point (a = b), both
ends come from one run of Ziv's loop (hp-ziv-both)."
  (if (and (numberp a) (numberp b) (= (ex a) (ex b)))
      (let ((both (hp-ziv-both (lambda (p) (funcall fn (ex a) p)))))
        (round-pair (car both) (cdr both) fl))
      (round-pair (if (eq a 'minf) lim-lo (pdn fn (ex a)))
                  (if (eq b 'inf) lim-hi (pup fn (ex b)))
                  fl)))

;;; Exponentials and logarithms

(def-interval-op interval-exp (a b)
  "e^X.  exp(minf) = 0, exp(inf) = inf; exact only at 0 (e^0 = 1)."
  (increasing #'hp-exp* a b 0 'inf (fl-p a b)))

(def-interval-op interval-exp2 (a b)
  "2^X.  Exact at whole numbers."
  (increasing #'hp-exp2 a b 0 'inf (fl-p a b)))

(def-interval-op interval-exp10 (a b)
  "10^X.  Exact at whole numbers."
  (increasing #'hp-exp10 a b 0 'inf (fl-p a b)))

(def-interval-op interval-expm1 (a b)
  "e^X - 1 (1788 recommended function), accurate near 0."
  (increasing #'hp-expm1 a b -1 'inf (fl-p a b)))

(defun point-both (fn a fl)
  "f at the point A, both ends from one run of Ziv's loop (hp-ziv-both)."
  (let ((both (hp-ziv-both (lambda (p) (funcall fn (ex a) p)))))
    (round-pair (car both) (cdr both) fl)))

(defun log-like (fn a b fl)
  "A logarithm over (0, inf]: the part of [a,b] above 0; a low end <= 0 gives minf.
A point (a = b > 0) is done once, for both ends (point-both)."
  (cond ((x<= b 0) nil)
        ((and (numberp a) (numberp b) (= (ex a) (ex b))) (point-both fn a fl))
        (t (round-pair (if (x<= a 0) 'minf (pdn fn (ex a)))
                (if (eq b 'inf) 'inf (pup fn (ex b)))
                fl))))

(def-interval-op interval-log (a b)
  "Natural log of the part of X above 0.  log(1) = 0 exactly."
  (log-like #'hp-log a b (fl-p a b)))

(def-interval-op interval-log2 (a b)
  "log2 of the part of X above 0.  Exact at powers of 2."
  (log-like #'hp-log2 a b (fl-p a b)))

(def-interval-op interval-log10 (a b)
  "log10 of the part of X above 0.  Exact at powers of 10."
  (log-like #'hp-log10 a b (fl-p a b)))

(def-interval-op interval-logp1 (a b)
  "log(1 + X) (1788 recommended function), domain X > -1, accurate near 0."
  (cond ((x<= b -1) nil)
        ((and (numberp a) (numberp b) (= (ex a) (ex b)))
         (point-both #'hp-log1p* a (fl-p a b)))
        (t (round-pair (if (x<= a -1) 'minf (pdn #'hp-log1p* (ex a)))
                (if (eq b 'inf) 'inf (pup #'hp-log1p* (ex b)))
                (fl-p a b)))))

;;; Roots and powers

(def-interval-op interval-sqrt (a b)
  "sqrt of the part of X at or above 0.  Wholly negative -> nil.
Perfect squares give exact rationals: (4 9) -> (2 3).  (minf 4) -> (0 2).
With *ia-hw-rounding* and finite double ends: the hardware (hw-sqrt)."
  (cond
    ((x< b 0) nil)
    ((hw-doubles-p a b) (hw-sqrt a b))
    (t (round-pair (if (x<= a 0) 0 (pdn #'hp-sqrt* (ex a)))
           (if (eq b 'inf) 'inf (pup #'hp-sqrt* (ex b)))
           (fl-p a b)))))

(def-interval-op interval-rsqrt (a b)
  "1/sqrt(x) over the part of X above 0 (1788 recommended function)."
  (if (x<= b 0)
      nil
      (round-pair (if (eq b 'inf) 0 (pdn #'hp-rsqrt (ex b)))
           (if (x<= a 0) 'inf (pup #'hp-rsqrt (ex a)))
           (fl-p a b))))

(defun mig-mag (a b)
  "The smallest and largest |x| over [a,b], as two values."
  (let ((aa (if (symbolp a) 'inf (abs (ex a))))
        (bb (if (symbolp b) 'inf (abs (ex b)))))
    (values (if (and (x<= a 0) (x<= 0 b)) 0 (xmin aa bb))
            (xmax aa bb))))

(defun opposite (dir)
  "The other rounding direction: up for down, down for up."
  (if (eq dir 'down) 'up 'down))

(defun pown-at (v n dir)
  "v^n for an exact endpoint v (or inf / minf) and an integer n /= 0, rounded
in DIR when inexact.  Small |n|: exact.  Large |n|: through hp-pow, so a huge
exact power is never formed."
  (cond ((eq v 'inf) (if (plusp n) 'inf 0))
        ((eq v 'minf) (cond ((minusp n) 0) ((evenp n) 'inf) (t 'minf)))
        ((zerop v) (if (plusp n) 0 'inf))
        (t (let* ((neg (and (minusp v) (oddp n)))
                  (m (abs v))
                  (d (if neg (opposite dir) dir))
                  (mag (cond ((<= (abs n) 64) (expt m n))
                             ((eq d 'down) (pdn #'hp-pow m n))
                             (t (pup #'hp-pow m n)))))
             (if neg (flip-sign mag) mag)))))

(defun interval-pown (a b n)
  "X^n for an integer n (1788 pown): X^0 = [1,1] (0^0 = 1 here); for n < 0,
X^n = 1/X^|n|, empty for X = [0,0].  Exact for rational ends; float ends are
rounded outward once."
  (unless (or (null a) (null b) (bad-interval-p a b))
    (let ((fl (fl-p a b)) (x (ex a)) (y (ex b)))
      (cond ((zerop n) (round-pair 1 1 fl))
            ((and (plusp n) (oddp n)) (round-pair (pown-at x n 'down) (pown-at y n 'up) fl))
            ((plusp n)
             (multiple-value-bind (lo hi) (mig-mag x y)
               (round-pair (pown-at lo n 'down) (pown-at hi n 'up) fl)))
            ((and (x= x 0) (x= y 0)) nil)
            ((oddp n)
             (cond ((and (x< x 0) (x< 0 y)) (list 'minf 'inf))
                   ((x= x 0) (round-pair (pown-at y n 'down) 'inf fl))
                   ((x= y 0) (round-pair 'minf (pown-at x n 'up) fl))
                   (t (round-pair (pown-at y n 'down) (pown-at x n 'up) fl))))
            (t (multiple-value-bind (lo hi) (mig-mag x y)
                 (round-pair (pown-at hi n 'down) (pown-at lo n 'up) fl)))))))

(defun pow-corner (x y dir)
  "x^y at a corner for 1788 pow, x >= 0, infinities and 0 read as limits
(the same table as expt-i).  DIR says which way an inexact value rounds."
  (cond ((or (symbolp x) (symbolp y) (zerop x))
         (expt-i x y))
        ((= x 1) 1)
        ((zerop y) 1)
        ((eq dir 'down) (pdn #'hp-pow x y))
        (t (pup #'hp-pow x y))))

(def-interval-op interval-pow (a b c d)
  "X^Y as IEEE 1788 pow: defined for x > 0, and for x = 0 when y > 0.  The
part of X below 0 is ignored; 0^0 and 0^negative are undefined.  x^y is
monotone in each variable, so the extremes are at the corners."
  (let ((fl (fl-p a b c d)) (a (ex a)) (b (ex b)) (c (ex c)) (d (ex d)))
    (cond ((x< b 0) nil)
          (t (let ((a (if (x< a 0) 0 a)))
               (cond ((and (x= a 0) (x= b 0))          ; X = {0}
                      (if (x< 0 d) (round-pair 0 0 fl) nil))
                     (t (let* ((xs (list a b)) (ys (list c d))
                               (los (loop for x in xs append
                                      (loop for y in ys collect (pow-corner x y 'down))))
                               (his (loop for x in xs append
                                      (loop for y in ys collect (pow-corner x y 'up)))))
                          (round-pair (reduce #'xmin los) (reduce #'xmax his) fl)))))))))

(defun interval-rootn (a b n)
  "The real n-th root of X (1788 rootn), n a nonzero integer.  Odd n: every
real x; even n: x >= 0.  Negative n is 1/rootn(x, |n|), undefined at 0."
  (when (and a b (not (bad-interval-p a b)))
   (let ((fl (fl-p a b)) (x (ex a)) (y (ex b)))
    (flet ((rt (v dir) (cond ((eq v 'inf) (if (plusp n) 'inf 0))
                             ((eq v 'minf) (if (plusp n) 'minf 0))
                             ((eq dir 'down) (pdn #'hp-rootn v n))
                             (t (pup #'hp-rootn v n)))))
      (cond ((zerop n) nil)
            ((and (evenp n) (x< y 0)) nil)
            ((and (plusp n) (oddp n)) (round-pair (rt x 'down) (rt y 'up) fl))
            ((plusp n) (round-pair (rt (xmax x 0) 'down) (rt y 'up) fl))
            ;; negative n
            ((evenp n)
             (if (x<= y 0) nil
                 (round-pair (rt y 'down) (if (x<= x 0) 'inf (rt x 'up)) fl)))
            ((and (x= x 0) (x= y 0)) nil)
            ((and (x< x 0) (x< 0 y)) (list 'minf 'inf))
            ((x= x 0) (round-pair (rt y 'down) 'inf fl))
            ((x= y 0) (round-pair 'minf (rt x 'up) fl))
            (t (round-pair (rt y 'down) (rt x 'up) fl)))))))

(def-interval-op interval-hypot (a b c d)
  "sqrt(x^2 + y^2) (1788 recommended function)."
  (let ((fl (fl-p a b c d)))
    (multiple-value-bind (xl xh) (mig-mag a b)
      (multiple-value-bind (yl yh) (mig-mag c d)
        (round-pair (pdn #'hp-hypot xl yl)
             (if (or (eq xh 'inf) (eq yh 'inf)) 'inf (pup #'hp-hypot xh yh))
             fl)))))

;;; Trigonometric

(defun lattice-point-p (lo hi c m)
  "Could some point (c + m*k)*pi, k an integer, lie in [lo,hi]?  (rationals)
Solve  lo <= (c + m k) pi <= hi  for k:  k lies in [lo/(m pi) - c/m, hi/(m pi) - c/m].
pi is only known to lie in [*pi-lo*, *pi-hi*], so the k-range is widened to
cover both, and the answer errs toward yes.  (Idea: like MPFI, decide from
where the ends fall relative to multiples of pi/2; here by an exact rational
test with a 400-digit pi.)"
  (flet ((k-at (x pi-value) (- (/ x (* m pi-value)) (/ c m))))
    (let ((k-low (min (k-at lo *pi-lo*) (k-at lo *pi-hi*)))
          (k-high (max (k-at hi *pi-lo*) (k-at hi *pi-hi*))))
      (<= (ceiling k-low) (floor k-high)))))


(defun sin-cos-enclosure (fn a b)
  "Shared by interval-sin and interval-cos.  fn is sin or cos.
1. an infinite end, or width >= 2 pi: [-1, 1].
2. a maximum (value 1) is at c*pi + 2 pi k: c = 1/2 for sin, 0 for cos.
   a minimum (value -1) is at c = -1/2 for sin, 1 for cos.
   If one might lie in [a,b], the matching end is exactly 1 or -1.
3. otherwise the ends of the range come from the values at the two ends,
   because between extremes the function is monotone.  Each end's value is
   found once for both directions (hp-ziv-both), and a point once in all."
  (let ((fl (fl-p a b)))
    (if (inf-p a b)
        (round-pair -1 1 fl)
        (let ((ra (rational a)) (rb (rational b))
              (f (if (eq fn 'sin) #'hp-sin #'hp-cos)))
          (if (>= (- rb ra) (* 2 *pi-lo*))
              (round-pair -1 1 fl)
              (let ((has-max (lattice-point-p ra rb (if (eq fn 'sin) 1/2 0) 2))
                    (has-min (lattice-point-p ra rb (if (eq fn 'sin) -1/2 1) 2)))
                (if (and has-min has-max)
                    (round-pair -1 1 fl)
                    (let* ((va (hp-ziv-both (lambda (p) (funcall f ra p))))
                           (vb (if (= ra rb) va (hp-ziv-both (lambda (p) (funcall f rb p))))))
                      (round-pair (if has-min -1 (xmin (car va) (car vb)))
                                  (if has-max 1 (xmax (cdr va) (cdr vb)))
                                  fl)))))))))

(def-interval-op interval-sin (a b)
  "sin of X.  Exactly -1 or 1 when X contains a minimum or maximum; an
infinite end, or width >= 2 pi, gives [-1, 1]."
  (sin-cos-enclosure 'sin a b))

(def-interval-op interval-cos (a b)
  "cos of X.  Same rules as interval-sin."
  (sin-cos-enclosure 'cos a b))

(def-interval-op interval-tan (a b)
  "tan of X.  If X contains a pole pi/2 + k pi, or an end is infinite, the
answer is the whole line (1788: tan is undefined at the poles, and the hull of
the two branches is everything)."
  (let ((fl (fl-p a b)))
    (if (or (inf-p a b)
            (lattice-point-p (rational a) (rational b) 1/2 1))
        (list 'minf 'inf)
        (if (= (rational a) (rational b))
            (point-both #'hp-tan a fl)
            (round-pair (pdn #'hp-tan (rational a)) (pup #'hp-tan (rational b)) fl)))))

(def-interval-op interval-asin (a b)
  "asin of the part of X in [-1, 1]."
  (cond ((or (x< b -1) (x< 1 a)) nil)
        ((and (numberp a) (numberp b) (= (ex a) (ex b)))
         (point-both #'hp-asin a (fl-p a b)))
        (t (round-pair (pdn #'hp-asin (ex (xmax a -1))) (pup #'hp-asin (ex (xmin b 1)))
                       (fl-p a b)))))

(def-interval-op interval-acos (a b)
  "acos of the part of X in [-1, 1] (decreasing)."
  (cond ((or (x< b -1) (x< 1 a)) nil)
        ((and (numberp a) (numberp b) (= (ex a) (ex b)))
         (point-both #'hp-acos a (fl-p a b)))
        (t (round-pair (pdn #'hp-acos (ex (xmin b 1))) (pup #'hp-acos (ex (xmax a -1)))
                       (fl-p a b)))))

(def-interval-op interval-atan (a b)
  "atan of X; atan(minf) = -pi/2, atan(inf) = pi/2 (as rounded doubles)."
  (if (and (numberp a) (numberp b) (= (ex a) (ex b)))
      (point-both #'hp-atan a (fl-p a b))
  (round-pair (if (eq a 'minf) (- (half-pi-up)) (pdn #'hp-atan (ex a)))
       (if (eq b 'inf) (half-pi-up) (pup #'hp-atan (ex b)))
       (fl-p a b))))

(defun atan2-point (y x dir q3)
  "atan2(y, x) at a corner, rounded in DIR.  Infinite coordinates are limits.
Q3: the corner belongs to the part with y < 0, x < 0, so y = 0 there means
the limit from below, -pi (the cut along the negative x-axis)."
  (flet ((pi-val (k) ; k * pi, k in -1 -1/2 1/2 1
           (let ((b (hp-scale (hp-pi 200) k 200)))
             (rat-double (if (eq dir 'down) (car b) (cdr b)) dir))))
    (cond ((and q3 (x= y 0) (x< x 0)) (pi-val -1))
          ((eq x 'inf) 0)
          ((eq x 'minf) (if (x< y 0) (pi-val -1) (pi-val 1)))
          ((eq y 'inf) (pi-val 1/2))
          ((eq y 'minf) (pi-val -1/2))
          ((and (zerop x) (zerop y)) nil)
          ((eq dir 'down) (pdn #'hp-atan2 (rational y) (rational x)))
          (t (pup #'hp-atan2 (rational y) (rational x))))))

(defun atan2-point-both (y x q3)
  "atan2-point rounded down and up, as (down . up), from one run of Ziv's
loop where a run is needed."
  (if (or (symbolp x) (symbolp y) (and (zerop x) (zerop y))
          (and q3 (x= y 0) (x< x 0)))
      (cons (atan2-point y x 'down q3) (atan2-point y x 'up q3))
      (hp-ziv-both (lambda (p) (hp-atan2 (rational y) (rational x) p)))))

(def-interval-op interval-atan2 (a b c d)
  "atan2(Y, X), the angle of the point (x, y), in [-pi, pi].  Arguments: Y
first (a b), then X (c d), as in the standard.  (0, 0) is undefined; the
points with y = 0, x < 0 have angle pi.  The box is split by the signs of x
and y; in each piece the angle is monotone in x and y, so it takes its
extremes at corners (a corner at the origin is left out)."
  (let* ((fl (fl-p a b c d))
         (ys (append (when (x<= 0 b) (list (list (xmax a 0) b :pos)))
                     (when (x< a 0) (list (list a (xmin b 0) :neg)))))
         (xs (append (when (x<= 0 d) (list (list (xmax c 0) d :pos)))
                     (when (x< c 0) (list (list c (xmin d 0) :neg)))))
         (los nil) (his nil) (done nil))     ; done: ((y x q3) . (down . up))
    (dolist (yp ys)
      (dolist (xp xs)
        (let ((q3 (and (eq (third yp) :neg) (eq (third xp) :neg))))
          (dolist (y (list (first yp) (second yp)))
            (dolist (x (list (first xp) (second xp)))
              (unless (or (and (x= x 0) (x= y 0))
                          (and (symbolp x) (symbolp y)))
                (let* ((key (list y x q3))
                       (v (or (cdr (assoc key done :test #'equal))
                              (let ((v (atan2-point-both y x q3)))
                                (push (cons key v) done)
                                v))))
                  (push (car v) los)
                  (push (cdr v) his))))))))
    (if (null los)
        nil
        (round-pair (reduce #'xmin los) (reduce #'xmax his) fl))))

;;; Hyperbolic

(def-interval-op interval-sinh (a b)
  "sinh over [a,b] (1788 sinh); sinh is increasing, with limits minf and inf."
  (increasing #'hp-sinh a b 'minf 'inf (fl-p a b)))

(def-interval-op interval-cosh (a b)
  "cosh of X: even, so from the smallest and largest |x|."
  (multiple-value-bind (lo hi) (mig-mag a b)
    (round-pair (pdn #'hp-cosh lo) (if (eq hi 'inf) 'inf (pup #'hp-cosh hi)) (fl-p a b))))

(def-interval-op interval-tanh (a b)
  "tanh over [a,b] (1788 tanh); tanh is increasing, with limits -1 and 1."
  (increasing #'hp-tanh a b -1 1 (fl-p a b)))

(def-interval-op interval-asinh (a b)
  "asinh over [a,b] (1788 asinh); asinh is increasing, with limits minf and
inf."
  (increasing #'hp-asinh a b 'minf 'inf (fl-p a b)))

(def-interval-op interval-acosh (a b)
  "acosh of the part of X at or above 1."
  (if (x< b 1)
      nil
      (round-pair (pdn #'hp-acosh (ex (xmax a 1)))
           (if (eq b 'inf) 'inf (pup #'hp-acosh (ex b)))
           (fl-p a b))))

(def-interval-op interval-atanh (a b)
  "atanh of the part of X in the open interval (-1, 1)."
  (if (or (x<= b -1) (x<= 1 a))
      nil
      (round-pair (if (x<= a -1) 'minf (pdn #'hp-atanh (ex a)))
           (if (x<= 1 b) 'inf (pup #'hp-atanh (ex b)))
           (fl-p a b))))

;;; Integer-valued and other exact functions

(def-interval-op interval-abs (a b)
  "|x| for x in X.  Exact.  A crossing interval gets low end 0."
  (cond ((and (numberp a) (not (minusp a))) (list a b))          ; all >= 0
        ((and (numberp b) (not (plusp b)))                      ; all <= 0
         (list (flip-sign b) (flip-sign a)))
        (t (round-pair 0 (max-i (flip-sign a) b) (fl-p a b)))))  ; crosses 0


(defun step-fn (f a b)
  "A nondecreasing step function f (floor, ceiling, ...) over [a, b]."
  (let ((fl (fl-p a b)))
    (round-pair (if (symbolp a) a (funcall f (rational a)))
         (if (symbolp b) b (funcall f (rational b)))
         fl)))

(def-interval-op interval-floor (a b)
  "floor over [a,b] (1788 floor)."
  (step-fn #'floor a b))
(def-interval-op interval-ceil (a b)
  "ceiling over [a,b] (1788 ceil)."
  (step-fn #'ceiling a b))
(def-interval-op interval-trunc (a b)
  "truncation toward 0 over [a,b] (1788 trunc)."
  (step-fn #'truncate a b))
(def-interval-op interval-round-ties-to-even (a b)
  "Rounding to the nearest integer, ties to even, over [a,b] (1788
roundTiesToEven); Lisp's round does ties to even."
  (step-fn #'round a b))
(def-interval-op interval-round-ties-to-away (a b)
  "Rounding to the nearest integer, ties away from 0, over [a,b] (1788
roundTiesToAway)."
  (step-fn (lambda (x) (if (minusp x) (- (floor (+ (- x) 1/2))) (floor (+ x 1/2))))
           a b))
(def-interval-op interval-sign (a b)
  "The hull of the signs: -1, 0 or 1 at each end."
  (step-fn (lambda (x) (cond ((plusp x) 1) ((minusp x) -1) (t 0)))
           (if (eq a 'minf) -1 a) (if (eq b 'inf) 1 b)))

(def-interval-op interval-neg (a b)
  "-[a,b] = [-b,-a] (1788 neg)."
  (list (flip-sign b) (flip-sign a)))

(def-interval-op interval-pos (a b)
  "+[a,b] = [a,b] (1788 pos)."
  (list a b))

(def-interval-op interval-min (a b c d)
  "min(x, y) for x in [a,b], y in [c,d] (1788 min): [min(a,c), min(b,d)]."
  (list (xmin a c) (xmin b d)))

(def-interval-op interval-max (a b c d)
  "max(x, y) for x in [a,b], y in [c,d] (1788 max): [max(a,c), max(b,d)]."
  (list (xmax a c) (xmax b d)))

;;; Tight + - * /.  Since the migration (section 0) the library's own
;;; functions are tight, so these names call them; they are kept because the
;;; Maxima interface and itl-1788.cld.lisp use them.

(defun interval-add-tight (a b c d)
  "[a,b] + [c,d]; the same as interval-add, which is tight."
  (interval-add a b c d))
(defun interval-sub-tight (a b c d)
  "[a,b] - [c,d]; the same as interval-sub, which is tight."
  (interval-sub a b c d))
(defun interval-mult-tight (a b c d)
  "[a,b] * [c,d]; the same as interval-multiply, which is tight."
  (interval-multiply a b c d))
(defun interval-recip-tight (c d)
  "1/[c,d]; the same as interval-recip, which is tight."
  (interval-recip c d))
(defun interval-div-tight (a b c d)
  "[a,b] / [c,d]; the same as interval-div, which is tight."
  (interval-div a b c d))
(defun interval-sqr-tight (a b)
  "[a,b]^2; the same as interval-sqr, which is tight."
  (interval-sqr a b))

;; Exact helpers, used by interval-fma and the reverse operations
(defun ex-add (x y) (add-infinity (ex x) (ex y)))

(defun ex-mul (a b c d)
  "Exact product of [a,b] and [c,d] (exact ends), 0 * inf = 0, as (lo hi)."
  (let ((r (list (mult-infinity a c) (mult-infinity a d)
                 (mult-infinity b c) (mult-infinity b d))))
    (list (reduce #'xmin r) (reduce #'xmax r))))

(defun ex-recip (c d)
  "Exact 1/[c,d] as one interval (nil for [0,0])."
  (flet ((inv (v) (cond ((symbolp v) 0) (t (/ 1 v)))))
    (cond ((and (x= c 0) (x= d 0)) nil)
          ((and (x< c 0) (x< 0 d)) (list 'minf 'inf))
          ((x= c 0) (list (inv d) 'inf))
          ((x= d 0) (list 'minf (inv c)))
          (t (list (inv d) (inv c))))))

(def-interval-op interval-fma (a b c d e f)
  "X * Y + Z, computed exactly and rounded once."
  (let ((m (ex-mul (ex a) (ex b) (ex c) (ex d))))
    (round-pair (ex-add (first m) e) (ex-add (second m) f) (fl-p a b c d e f))))

;;; Rounding to nearest (for mid and the sums)

(defun rat-double-nearest (q)
  "The double nearest to the rational Q, ties to the even mantissa; inf or
minf past the overflow threshold, as IEEE 754 round-to-nearest."
  (let ((d (rat-double q 'down)) (u (rat-double q 'up)))
    (cond ((eql d u) d)
          ((eq u 'inf) (if (< q (+ *max-double-rational* (expt 2 970))) d 'inf))
          ((eq d 'minf) (if (> q (- (+ *max-double-rational* (expt 2 970)))) u 'minf))
          (t (let ((dd (- q (rational d))) (du (- (rational u) q)))
               (cond ((< dd du) d)
                     ((< du dd) u)
                     ((evenp (nth-value 0 (integer-decode-float d))) d)
                     (t u)))))))

;;; Numeric functions (1788 section 10.5.9).  nan stands for NaN.

(defun interval-inf (a b)
  "The lower end; +inf for the empty interval."
  (declare (ignore b))
  (if (null a) 'inf a))

(defun interval-sup (a b)
  "The upper end; -inf for the empty interval."
  (declare (ignore a))
  (if (null b) 'minf b))

(defun interval-mid (a b)
  "The midpoint, rounded to nearest with float ends (exact with rational ends).
Entire -> 0; [minf, b] -> minus the largest double; [a, inf] -> the largest
double; empty -> nan."
  (cond ((null a) 'nan)
        ((and (eq a 'minf) (eq b 'inf)) 0)
        ((eq a 'minf) (- most-positive-double-float))
        ((eq b 'inf) most-positive-double-float)
        (t (let ((m (/ (+ (rational a) (rational b)) 2)))
             (if (fl-p a b) (rat-double-nearest m) m)))))

(defun interval-rad (a b)
  "The radius: the smallest r with [mid - r, mid + r] containing X (rounded
up with float ends).  Unbounded -> inf; empty -> nan."
  (cond ((null a) 'nan)
        ((inf-p a b) 'inf)
        (t (let* ((m (rational (interval-mid a b)))
                  (r (max (- m (rational a)) (- (rational b) m))))
             (fin r 'up (fl-p a b))))))

(defun interval-mid-rad (a b)
  "(mid rad) as a list."
  (list (interval-mid a b) (interval-rad a b)))

(defun interval-wid (a b)
  "The width b - a (rounded up with float ends); inf if unbounded; nan if empty."
  (cond ((null a) 'nan)
        ((inf-p a b) 'inf)
        (t (fin (- (rational b) (rational a)) 'up (fl-p a b)))))

(defun interval-mag (a b)
  "The largest |x| in X; nan if empty."
  (if (null a) 'nan (nth-value 1 (mig-mag a b))))

(defun interval-mig (a b)
  "The smallest |x| in X; nan if empty."
  (if (null a) 'nan (nth-value 0 (mig-mag a b))))

;;; Boolean functions (1788 sections 10.5.10 and 10.6.2)

(defun interval-empty-p (a b)
  "Is [a,b] the empty interval (A nil)? (1788 isEmpty)"
  (declare (ignore b)) (null a))
(defun interval-entire-p (a b)
  "Is [a,b] the whole real line, [minf, inf]? (1788 isEntire)"
  (and (eq a 'minf) (eq b 'inf)))

(defun interval-equal-p (a b c d)
  "Are [a,b] and [c,d] the same set? Two empty intervals are equal. (1788
equal)"
  (cond ((and (null a) (null c)) t)
        ((or (null a) (null c)) nil)
        (t (and (x= a c) (x= b d)))))

(defun interval-subset-p (a b c d)
  "Is [a,b] a subset of [c,d]?  The empty set is a subset of everything."
  (cond ((null a) t)
        ((null c) nil)
        (t (and (x<= c a) (x<= b d)))))

(defun interval-less-p (a b c d)
  "a <= c and b <= d."
  (cond ((and (null a) (null c)) t)
        ((or (null a) (null c)) nil)
        (t (and (x<= a c) (x<= b d)))))

(defun interval-precedes-p (a b c d)
  "Every x in X is <= every y in Y: b <= c (true if either is empty)."
  (declare (ignore d))
  (or (null a) (null c) (x<= b c)))

(defun strict<= (x y inf)
  "x < y, or x = y = the infinity INF (used by interior and strictLess)."
  (or (x< x y) (and (eq x inf) (eq y inf))))

(defun interval-interior-p (a b c d)
  "Is [a,b] in the interior of [c,d]?"
  (cond ((null a) t)
        ((null c) nil)
        (t (and (strict<= c a 'minf) (strict<= b d 'inf)))))

(defun interval-strict-less-p (a b c d)
  "1788 strictLess: a < c and b < d, where infinite ends count as equal to
themselves. Two empty intervals are strictly less."
  (cond ((and (null a) (null c)) t)
        ((or (null a) (null c)) nil)
        (t (and (strict<= a c 'minf) (strict<= b d 'inf)))))

(defun interval-strict-precedes-p (a b c d)
  "Every x in X is < every y in Y: b < c (true if either is empty)."
  (declare (ignore d))
  (or (null a) (null c) (x< b c)))

(defun interval-disjoint-p (a b c d)
  "Do [a,b] and [c,d] have no point in common? True if either is empty. (1788
disjoint)"
  (or (null a) (null c) (x< b c) (x< d a)))

(defun interval-common-p (a b)
  "Nonempty and bounded (1788 isCommonInterval)."
  (and a (not (inf-p a b))))

(defun interval-singleton-p (a b)
  "Is [a,b] a single point, a = b? (1788 isSingleton)"
  (and a (x= a b)))

(defun interval-member-p (x a b)
  "Is the real number x in [a,b]?  (inf is not a real number.)"
  (and a (numberp x) (x<= a x) (x<= x b)))

(defun interval-overlap (a b c d)
  "How [a,b] and [c,d] lie relative to each other: one of the 16 states of
IEEE 1788 Table 10.7, as a keyword (:before, :meets, :overlaps, :starts,
:containedBy, :finishes, :equals, :finishedBy, :contains, :startedBy,
:overlappedBy, :metBy, :after, :bothEmpty, :firstEmpty, :secondEmpty)."
  (cond ((and (null a) (null c)) :bothEmpty)
        ((null a) :firstEmpty)
        ((null c) :secondEmpty)
        ((x< b c) :before)
        ((x< d a) :after)
        ((and (x= a c) (x= b d)) :equals)
        ((and (x< a b) (x= b c) (x< c d)) :meets)
        ((and (x< c d) (x= d a) (x< a b)) :metBy)
        ((and (x= a c) (x< b d)) :starts)
        ((and (x= a c) (x< d b)) :startedBy)
        ((and (x= b d) (x< c a)) :finishes)
        ((and (x= b d) (x< a c)) :finishedBy)
        ((and (x< c a) (x< b d)) :containedBy)
        ((and (x< a c) (x< d b)) :contains)
        ((and (x< a c) (x< c b) (x< b d)) :overlaps)
        (t :overlappedBy)))

;;; Cancellative addition and subtraction (1788 section 9.2)

(defun interval-cancel-minus (a b c d)
  "The interval Z with Y + Z = X, when it exists: [a - c, b - d] if X is at
least as wide as Y (both bounded); otherwise the whole line.  X empty gives
empty (whole line if Y is unbounded); Y empty and X not gives the whole line."
  (cond ((or (bad-interval-p a b) (bad-interval-p c d)) nil)
        ((null a) (if (and c (inf-p c d)) (list 'minf 'inf) nil))
        ((null c) (list 'minf 'inf))
        ((inf-p a b c d) (list 'minf 'inf))
        (t (let ((x1 (rational a)) (x2 (rational b)) (y1 (rational c)) (y2 (rational d)))
             (if (< (- x2 x1) (- y2 y1))
                 (list 'minf 'inf)
                 (round-pair (- x1 y1) (- x2 y2) (fl-p a b c d)))))))

(defun interval-cancel-plus (a b c d)
  "cancelMinus(X, -Y)."
  (interval-cancel-minus a b (and d (flip-sign d)) (and c (flip-sign c))))

;;; Exact reductions (1788 section 12.12.12): sums of numbers, computed
;;; exactly and rounded once to nearest.

(defun exact-reduce (xs fn)
  "Sum of (fn x) over the list XS of numbers / inf / minf / nan: nan if any
is nan or both infinities appear; inf / minf if one does."
  (let ((vals (mapcar fn xs)))
    (cond ((member 'nan vals) 'nan)
          ((and (member 'inf vals) (member 'minf vals)) 'nan)
          ((member 'inf vals) 'inf)
          ((member 'minf vals) 'minf)
          (t (let ((s (reduce #'+ (mapcar #'rational vals))))
               (if (some #'floatp xs) (rat-double-nearest s) s))))))

(defun interval-sum (xs)
  "The exact sum of the list XS of numbers, inf, minf and nan (1788 sum), as
exact-reduce gives it."
  (exact-reduce xs #'identity))
(defun interval-sum-abs (xs)
  "The exact sum of |x| over the list XS (1788 sumAbs); an infinite x counts as
inf, nan stays nan."
  (exact-reduce xs (lambda (x) (if (symbolp x) (if (eq x 'nan) 'nan 'inf) (abs (rational x))))))
(defun interval-sum-sqr (xs)
  "The exact sum of x^2 over the list XS (1788 sumSquare); an infinite x counts
as inf, nan stays nan."
  (exact-reduce xs (lambda (x) (if (symbolp x) (if (eq x 'nan) 'nan 'inf)
                                   (let ((r (rational x))) (* r r))))))
(defun interval-dot (xs ys)
  "Exact dot product, rounded once; 0 * inf is nan here, as in IEEE 754.
Lists of different lengths give nan, signalling UndefinedOperation."
  (when (/= (length xs) (length ys))
    (raise-interval-exception 'undefined-operation "dot" "lists of different lengths")
    (return-from interval-dot 'nan))
  (let ((r (exact-reduce (mapcar (lambda (x y)
                                   (cond ((or (eq x 'nan) (eq y 'nan)) 'nan)
                                         ((or (symbolp x) (symbolp y))
                                          (if (or (zero-p x) (zero-p y)) 'nan
                                              (mult-infinity x y)))
                                         (t (* (rational x) (rational y)))))
                                 xs ys)
                         #'identity)))
    (if (and (rationalp r) (some #'floatp (append xs ys))) (rat-double-nearest r) r)))

;;; ------------------------------------------------------------------
;;; Reverse operations (1788 section 10.5.4)
;;; ------------------------------------------------------------------
;;; fRev(C, X) is the hull of { x in X : f(x) in C }; fRev(C) is fRev(C, entire).
;;; The set { x : f(x) in C } is found as a few PIECES [lo, hi].  A piece end
;;; is either exact (a number, inf or minf) or a function of the precision p
;;; that returns a bracket of a transcendental value such as asin(c) + 2 k pi.
;;; Each piece is cut down to X with rigorous comparisons, then the hull is
;;; taken; transcendental ends are rounded outward (to the tightest doubles).

(defun e-bracket (e p)
  "A bracket for the piece end E at P bits: E's own function of P for a
transcendental end, else the point (e . e)."
  (if (functionp e) (funcall e p) (cons e e)))

(defun e-cmp (x e)
  "Compare the exact endpoint X (number, inf, minf) with the end E: -1, 0, 1.
Undecided at the precision limit counts as 0 (equal), which only widens."
  (cond ((not (functionp e))
         (cond ((x< x e) -1) ((x< e x) 1) (t 0)))
        ((eq x 'minf) -1)
        ((eq x 'inf) 1)
        (t (let ((x (rational x)))
             (loop for p = *ziv-start* then (* 2 p) while (<= p *ziv-max*) do
               (let ((b (or (funcall e p) (cons 'minf 'inf))))
                 (cond ((eq (car b) 'minf))
                       ((< x (car b)) (return-from e-cmp -1))
                       ((> x (cdr b)) (return-from e-cmp 1))
                       ((= (car b) (cdr b) x) (return-from e-cmp 0)))))
             0))))

(defun e-round (e dir)
  "The end E rounded outward in DIR (exact ends are returned as they are)."
  (if (functionp e) (hp-ziv e dir) e))

(defun e-cmp-ends (e1 e2)
  "Compare two ends (either kind); -1, 0, 1 (undecided counts as 0)."
  (cond ((eq e1 e2) 0)                  ; the same end: more precision cannot help
        ((not (functionp e1)) (e-cmp e1 e2))
        ((not (functionp e2)) (- (e-cmp e2 e1)))
        (t (loop for p = *ziv-start* then (* 2 p) while (<= p *ziv-max*) do
             (let ((b1 (funcall e1 p)) (b2 (funcall e2 p)))
               (cond ((or (null b1) (null b2)))
                     ((< (cdr b1) (car b2)) (return-from e-cmp-ends -1))
                     ((> (car b1) (cdr b2)) (return-from e-cmp-ends 1)))))
           0)))

(defun clip-pieces (pieces a b fl)
  "Hull of the parts of the PIECES (each (lo hi)) that lie in [a, b]."
  (let ((lo nil) (hi nil))
    (dolist (pc pieces)
      (let ((pl (first pc)) (ph (second pc)))
        ;; a piece may be open at an end (third / fourth element true): then
        ;; touching it only at that end is no contact
        (unless (or (< (e-cmp b pl) 0) (> (e-cmp a ph) 0)
                    (< (e-cmp-ends ph pl) 0)
                    (and (third pc) (= (e-cmp b pl) 0))
                    (and (fourth pc) (= (e-cmp a ph) 0)))
          (let ((l (if (>= (e-cmp a pl) 0) a (e-round pl 'down)))
                (h (if (<= (e-cmp b ph) 0) b (e-round ph 'up))))
            (setf lo (if lo (xmin lo l) l)
                  hi (if hi (xmax hi h) h))))))
    (and lo (round-pair lo hi fl))))

(defun neg-end (e)
  "The end -E."
  (cond ((functionp e) (lambda (p) (hp-neg (funcall e p))))
        (t (flip-sign e))))

(defun fn-end (fn &rest args)
  "The end fn(args) as a bracket function (exact args)."
  (lambda (p) (apply fn (append args (list p)))))

(defun symmetric-pieces (s1 s2 &optional open)
  "The pieces [-s2, -s1] and [s1, s2], for an even function's preimage.
OPEN: s1 is only a limit, not a solution (see clip-pieces)."
  (list (list (neg-end s2) (neg-end s1) nil open) (list s1 s2 open nil)))

(defmacro def-rev (name (c1 c2 &rest more) &body body)
  "Define NAME (c1 c2 ... a b): BODY computes the list of pieces from C (and
MORE arguments); empty C or X gives empty; X defaults to the whole line when
the -bin form is not used."
  `(defun ,name (,c1 ,c2 ,@more &optional (a 'minf) (b 'inf))
     (unless (or (null ,c1) (null a) (bad-interval-p ,c1 ,c2) (bad-interval-p a b))
       (let ((pieces (progn ,@body)))
         (clip-pieces pieces a b (fl-p ,c1 ,c2 a b))))))

(def-rev interval-abs-rev (c1 c2)
  "x in X with |x| in C."
  (if (x< c2 0) nil
      (let ((lo (xmax (ex c1) 0)) (hi (ex c2)))
        (symmetric-pieces lo hi))))

(def-rev interval-sqr-rev (c1 c2)
  "x in X with x^2 in C."
  (if (x< c2 0) nil
      (let ((lo (xmax (ex c1) 0)) (hi (ex c2)))
        (symmetric-pieces (fn-end #'hp-sqrt* lo)
                          (if (eq hi 'inf) 'inf (fn-end #'hp-sqrt* hi))))))

(defun root-end (v n)
  "The end v^(1/n) for an exact v >= 0 (or inf), n > 0."
  (cond ((eq v 'inf) 'inf) ((zerop v) 0) (t (fn-end #'hp-rootn v n))))

(defun recip-root-end (v n)
  "The end v^(-1/n) for an exact v >= 0 (or inf), n > 0: 0 -> inf, inf -> 0."
  (cond ((eq v 'inf) 0) ((zerop v) 'inf) (t (fn-end #'hp-rootn v (- n)))))

(def-rev interval-pown-rev (c1 c2 n)
  "x in X with x^n in C (n an integer; x^0 = 1).  For n < 0, x = 0 is never a
solution, so a piece reaching 0 (C unbounded) is open there."
  (let ((c1 (ex c1)) (c2 (ex c2)))
    (cond ((zerop n) (if (and (x<= c1 1) (x<= 1 c2)) (list (list 'minf 'inf)) nil))
          ((and (plusp n) (oddp n))
           (list (list (if (eq c1 'minf) 'minf (if (minusp c1) (neg-end (root-end (- c1) n)) (root-end c1 n)))
                       (if (eq c2 'inf) 'inf (if (minusp c2) (neg-end (root-end (- c2) n)) (root-end c2 n))))))
          ((plusp n)                     ; even: |x| = c^(1/n)
           (if (x< c2 0) nil (symmetric-pieces (root-end (xmax c1 0) n) (root-end c2 n))))
          ((oddp n)                      ; x^n = 1/x^|n|, x /= 0, odd
           (let ((m (- n)) (out nil))
             (when (x< 0 c2)             ; positive values c in (0, c2]: x = c^(-1/m)
               (push (list (recip-root-end c2 m) (recip-root-end (xmax c1 0) m) (eq c2 'inf) nil) out))
             (when (x< c1 0)             ; negative values
               ;; |c| in (max(-c2, 0), -c1]: x = -|c|^(-1/m) runs from -inf up
               (push (list (neg-end (recip-root-end (xmax (flip-sign c2) 0) m))
                           (neg-end (recip-root-end (flip-sign c1) m))
                           nil (eq c1 'minf))
                     out))
             out))
          (t (if (x<= c2 0) nil          ; even negative: x^n > 0
                 (let ((m (- n)))
                   (symmetric-pieces (recip-root-end c2 m) (recip-root-end (xmax c1 0) m)
                                     (eq c2 'inf))))))))

(def-rev interval-cosh-rev (c1 c2)
  "x in X with cosh x in C."
  (if (x< c2 1) nil
      (let ((lo (xmax (ex c1) 1)) (hi (ex c2)))
        (symmetric-pieces (if (eql lo 1) 0 (fn-end #'hp-acosh lo))
                          (if (eq hi 'inf) 'inf (fn-end #'hp-acosh hi))))))

;;; sin, cos, tan: periodic.  From an end of X that is not in the preimage,
;;; move to the first point where f reaches a level of C.

(defun e-in-range-p (fn x c1 c2)
  "Is fn(x) in [c1, c2]?  (exact x; c1, c2 exact or infinite.)"
  (let ((e (fn-end fn x)))
    (and (<= (e-cmp c1 e) 0) (>= (e-cmp c2 e) 0))))

(defun family-end (phi period k)
  "The end phi + k * period as a bracket function (phi, period: functions)."
  (lambda (p) (let ((q (+ p 10 (integer-length (abs k)))))
                (hp-round (hp+ (funcall phi q) (hp-scale (funcall period q) k q) q) p))))

(defun first-solution (x families dir)
  "The first point after x (DIR up) or before x (DIR down) among the families
phi + k * period (each a (phi period) pair of bracket functions).  The first
guess at k needs the period to more bits the larger x is: an error in the
period is multiplied by k."
  (let* ((best nil) (xr (rational x))
         (bits (+ 64 (if (zerop xr) 0 (max 0 (hp-ilog2 xr))))))
    (dolist (fam families)
      (destructuring-bind (phi period) fam
        (let* ((ph (car (funcall phi bits))) (pr (car (funcall period bits)))
               (k0 (if (eq dir 'up) (ceiling (- xr ph) pr) (floor (- xr ph) pr))))
          (loop for k from (- k0 2) to (+ k0 2) do
            (let* ((e (family-end phi period k)) (c (e-cmp xr e)))
              (when (if (eq dir 'up) (< c 0) (> c 0))
                (when (or (null best)
                          (if (eq dir 'up) (< (e-cmp-ends e best) 0) (> (e-cmp-ends e best) 0)))
                  (setf best e))))))))
    best))

(defun periodic-rev (fn families-of c1 c2 a b fl)
  "The hull of { x in [a,b] : fn(x) in [c1, c2] } for a periodic fn whose
level sets are given by FAMILIES-OF (a level -> list of (phi period))."
  (let* ((levels (remove-duplicates (remove-if #'symbolp (list c1 c2))))
         (fams (loop for c in levels append (funcall families-of c)))
         (lo (cond ((eq a 'minf) 'minf)
                   ((e-in-range-p fn (rational a) c1 c2) a)
                   (t (first-solution a fams 'up))))
         (hi (cond ((eq b 'inf) 'inf)
                   ((e-in-range-p fn (rational b) c1 c2) b)
                   (t (first-solution b fams 'down)))))
    (cond ((or (null lo) (null hi)) nil)
          ((and (functionp lo) (< (e-cmp b lo) 0)) nil)
          ((and (functionp hi) (> (e-cmp a hi) 0)) nil)
          ((< (e-cmp-ends hi lo) 0) nil)
          (t (round-pair (e-round lo 'down) (e-round hi 'up) fl)))))

(defun two-pi (p)
  "A bracket of 2 pi at P bits: the period added to the families of sin and
cos."
  (hp-scale (hp-pi p) 2 p))
(defun one-pi (p)
  "A bracket of pi at P bits: the period added to the family of tan."
  (hp-pi p))

(defun sin-families (c)
  "sin x = c: x = asin c + 2 k pi, or pi - asin c + 2 k pi."
  (list (list (fn-end #'hp-asin c) #'two-pi)
        (list (lambda (p) (hp- (hp-pi p) (hp-asin c p) p)) #'two-pi)))

(defun cos-families (c)
  "cos x = c: x = acos c + 2 k pi, or - acos c + 2 k pi."
  (list (list (fn-end #'hp-acos c) #'two-pi)
        (list (lambda (p) (hp-neg (hp-acos c p))) #'two-pi)))

(defun interval-sin-rev (c1 c2 &optional (a 'minf) (b 'inf))
  "x in X with sin x in C."
  (unless (or (null c1) (null a) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let ((fl (fl-p c1 c2 a b)) (l (xmax (ex c1) -1)) (h (xmin (ex c2) 1)))
      (cond ((x< h l) nil)
            ((and (x= l -1) (x= h 1)) (list a b))
            (t (periodic-rev #'hp-sin #'sin-families l h a b fl))))))

(defun interval-cos-rev (c1 c2 &optional (a 'minf) (b 'inf))
  "x in X with cos x in C."
  (unless (or (null c1) (null a) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let ((fl (fl-p c1 c2 a b)) (l (xmax (ex c1) -1)) (h (xmin (ex c2) 1)))
      (cond ((x< h l) nil)
            ((and (x= l -1) (x= h 1)) (list a b))
            (t (periodic-rev #'hp-cos #'cos-families l h a b fl))))))

(defun interval-tan-rev (c1 c2 &optional (a 'minf) (b 'inf))
  "x in X with tan x in C.  tan increases on each branch, so from a below the
preimage the next entry is where tan reaches c1 (a pole -pi/2 + k pi if c1 is
minf), and from b above it, where tan last was c2."
  (unless (or (null c1) (null a) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let* ((fl (fl-p c1 c2 a b)) (l (ex c1)) (h (ex c2)))
      (if (and (eq l 'minf) (eq h 'inf))
          (list a b)
          (flet ((fam (c) (list (list (if (symbolp c)
                                          (lambda (p) (hp-scale (hp-pi p) (if (eq c 'inf) 1/2 -1/2) p))
                                          (fn-end #'hp-atan c))
                                      #'one-pi))))
            (let ((lo (cond ((eq a 'minf) 'minf)
                            ((e-in-range-p #'hp-tan (rational a) l h) a)
                            (t (first-solution a (fam l) 'up))))
                  (hi (cond ((eq b 'inf) 'inf)
                            ((e-in-range-p #'hp-tan (rational b) l h) b)
                            (t (first-solution b (fam h) 'down)))))
              (cond ((and (functionp lo) (< (e-cmp b lo) 0)) nil)
                    ((and (functionp hi) (> (e-cmp a hi) 0)) nil)
                    ((< (e-cmp-ends hi lo) 0) nil)
                    (t (round-pair (e-round lo 'down) (e-round hi 'up) fl)))))))))

;;; Multiplication: two-output division

(defun two-piece-div (b1 b2 c1 c2)
  "{ x : x * b = c for some b in B, c in C } as a list of exact pieces (lo hi)
(1788 mulRevToPair before rounding): two pieces when B has 0 inside and C
does not contain 0."
  (flet ((q (x y) (cond ((and (symbolp x) (symbolp y)) (error "inf/inf"))
                        ((symbolp y) 0)
                        ((symbolp x) (if (eq (eq x 'inf) (plusp y)) 'inf 'minf))
                        (t (/ x y)))))
    (cond ((and (x<= c1 0) (x<= 0 c2) (x<= b1 0) (x<= 0 b2)) (list (list 'minf 'inf)))
          ((and (x= b1 0) (x= b2 0)) nil)
          ((or (x< 0 b1) (x< b2 0))     ; 0 not in B: ordinary division
           (list (interval-div-exact c1 c2 b1 b2)))
          ((x< 0 c1)                     ; C > 0, 0 in B
           (append (when (x< b1 0) (list (list 'minf (q c1 b1))))
                   (when (x< 0 b2) (list (list (q c1 b2) 'inf)))))
          (t                             ; C < 0, 0 in B
           (append (when (x< 0 b2) (list (list 'minf (q c2 b2))))
                   (when (x< b1 0) (list (list (q c2 b1) 'inf))))))))

(defun interval-div-exact (a b c d)
  "Exact [a,b] / [c,d] for 0 not in [c,d] (exact ends), as (lo hi)."
  (let ((r (ex-recip c d)))
    (ex-mul a b (first r) (second r))))

(defun interval-mul-rev-to-pair (b1 b2 c1 c2)
  "The two intervals of { x : x * b in C for some b in B } (1788
mulRevToPair), lower one first; the second is nil (empty) when one is enough."
  (if (or (null b1) (null c1) (bad-interval-p b1 b2) (bad-interval-p c1 c2))
      (list nil nil)
      (let* ((fl (fl-p b1 b2 c1 c2))
             (pieces (sort (two-piece-div (ex b1) (ex b2) (ex c1) (ex c2))
                           (lambda (p q) (x< (first p) (first q)))))
             (out (mapcar (lambda (pc) (round-pair (first pc) (second pc) fl)) pieces)))
        (list (first out) (second out)))))

(defun interval-mul-rev (b1 b2 c1 c2 &optional (a 'minf) (b 'inf))
  "x in X with x * b in C for some b in B (1788 mulRev)."
  (unless (or (null b1) (null c1) (null a)
              (bad-interval-p b1 b2) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let ((pieces (two-piece-div (ex b1) (ex b2) (ex c1) (ex c2))))
      ;; without 0 in C, x = 0 is no solution: an end 0 is only the limit of
      ;; c / b for an unbounded b, so the piece is open there
      (unless (and (x<= c1 0) (x<= 0 c2))
        (setf pieces (mapcar (lambda (pc) (list (first pc) (second pc)
                                                (x= (first pc) 0) (x= (second pc) 0)))
                             pieces)))
      (clip-pieces pieces a b (fl-p b1 b2 c1 c2 a b)))))

;;; Powers: powRev1 (solve x^b in C for x) and powRev2 (solve a^y in C for y)

(defun e-extreme (ends dir)
  "The smallest (DIR down) or largest (up) of a list of ends, as one end."
  (let ((syms (remove-if-not #'symbolp ends))
        (nums (remove-if #'symbolp ends)))
    (cond ((and (eq dir 'down) (member 'minf syms)) 'minf)
          ((and (eq dir 'up) (member 'inf syms)) 'inf)
          ((null nums) (first syms))
          ((notany #'functionp nums) (reduce (if (eq dir 'down) #'min #'max) nums))
          (t (lambda (p)
               (let ((bs (remove nil (mapcar (lambda (e) (e-bracket e p)) nums))))
                 (when (= (length bs) (length nums))
                   (if (eq dir 'down)
                       (cons (reduce #'min (mapcar #'car bs)) (reduce #'min (mapcar #'cdr bs)))
                       (cons (reduce #'max (mapcar #'car bs)) (reduce #'max (mapcar #'cdr bs)))))))))))

(defun pow-end (c y)
  "The end c^y for exact c >= 0 and exact y (either may be inf / minf, read
as limits as in expt-i).  It is compared with exact ends of X, which can lie
outside the doubles, so true values are used up to e^100000."
  (cond ((or (symbolp c) (symbolp y) (zerop c)) (expt-i c y))
        ((or (= c 1) (zerop y)) 1)
        (t (lambda (p) (let ((*hp-exp-limit* 100000)) (hp-pow c y p))))))

(defun recip-ends (lo hi)
  "1/[lo, hi] for lo, hi of one sign (0 or inf allowed at the ends), as the
list (low high) of exact values, inf / minf for 1/0."
  (flet ((inv (v pos) (cond ((symbolp v) 0) ((zerop v) (if pos 'inf 'minf)) (t (/ 1 v)))))
    (let ((pos (or (x< 0 lo) (and (x= lo 0) (x< 0 hi)))))
      (list (inv hi pos) (inv lo pos)))))

(defun end-cmp (e1 e2)
  "Compare two ends (exact, inf / minf, or bracket functions): -1, 0, 1.
The same object is equal at once (no need to raise the precision)."
  (cond ((eq e1 e2) 0)
        ((and (symbolp e1) (symbolp e2)) (cond ((x< e1 e2) -1) ((x< e2 e1) 1) (t 0)))
        (t (e-cmp-ends e1 e2))))

(defun distinct-ends (ends)
  "ENDS is a list of (end real-p) with exact ends: one entry per value (real
if any copy is), so that corner-piece never compares two copies of one
corner, which would run to the precision limit."
  (if (eql (first (first ends)) (first (second ends)))
      (list (list (first (first ends)) (or (second (first ends)) (second (second ends)))))
      ends))

(defun corner-piece (corners)
  "A piece from corner values: CORNERS is a list of (end . attained-p).  The
piece runs from the smallest to the largest corner; an end is open when no
attained corner reaches it (it is only a limit)."
  (let ((lo (first corners)) (hi (first corners)))
    (dolist (cn (rest corners))
      (when (< (end-cmp (car cn) (car lo)) 0) (setf lo cn))
      (when (> (end-cmp (car cn) (car hi)) 0) (setf hi cn)))
    (flet ((open-p (best)
             (and (not (cdr best))
                  (notany (lambda (cn) (and (cdr cn)
                                            (or (eq (car cn) (car best))
                                                (and (not (functionp (car cn)))
                                                     (not (functionp (car best)))
                                                     (= 0 (end-cmp (car cn) (car best)))))))
                          corners))))
      (list (car lo) (car hi) (open-p lo) (open-p hi)))))

(defun interval-pow-rev1 (b1 b2 c1 c2 &optional (a 'minf) (b 'inf))
  "x in X with x^b in C for some b in B (1788 powRev1; pow's domain: x > 0,
or x = 0 with b > 0)."
  (unless (or (null b1) (null c1) (null a)
              (bad-interval-p b1 b2) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let* ((fl (fl-p b1 b2 c1 c2 a b))
           (b1 (ex b1)) (b2 (ex b2)) (c1 (ex c1)) (c2 (ex c2))
           (pieces nil))
      (when (x<= 0 c2)
        (let ((cl (xmax c1 0)) (ch c2))
          (cond
            ((x= ch 0)                            ; C+ = {0}: only x = 0, b > 0
             (when (x< 0 b2) (push (list 0 0) pieces)))
            (t
             (when (x< 0 b2)                      ; b > 0 part: y = 1/b
               (destructuring-bind (y-lo y-hi) (recip-ends (xmax b1 0) b2)
                 (let ((y-lo-real (not (eq b2 'inf))) (y-hi-real (x< 0 b1)))
                   (push (corner-piece
                          (loop for (c c-real) in (distinct-ends (list (list cl t) (list ch (numberp ch))))
                                append (loop for (y y-real) in (distinct-ends (list (list y-lo y-lo-real) (list y-hi y-hi-real)))
                                             collect (cons (pow-end c y) (and c-real y-real)))))
                         pieces))))
             (when (x< b1 0)                      ; b < 0 part (x = 0 not allowed)
               (destructuring-bind (y-lo y-hi) (recip-ends b1 (xmin b2 0))
                 (let ((y-lo-real (x< b2 0)) (y-hi-real (numberp b1)))
                   (push (corner-piece
                          (loop for (c c-real) in (distinct-ends (list (list cl (x< 0 cl)) (list ch (numberp ch))))
                                append (loop for (y y-real) in (distinct-ends (list (list y-lo y-lo-real) (list y-hi y-hi-real)))
                                             unless (and (zero-p c) (zero-p y))
                                             collect (cons (pow-end c y) (and c-real y-real)))))
                         pieces))))
             ;; b = 0: x^0 = 1 for every x > 0
             (when (and (x<= b1 0) (x<= 0 b2) (x<= c1 1) (x<= 1 c2))
               (push (list 0 'inf t t) pieces))))))
      (let ((r (clip-pieces pieces (xmax a 0) b fl)))
        ;; x = 0 is a solution only if 0 is in C and some b > 0
        (if (and r (zero-p (first r)) (zero-p (second r))
                 (not (and (x<= c1 0) (x<= 0 c2) (x< 0 b2))))
            nil
            (and (x<= 0 b) r))))))

(defun exact-log-ratio (c a)
  "log c / log a as an exact rational when it is one (c^q = a^p), else nil."
  (let ((approx (ignore-errors (rationalize (/ (log (cl:float c 1d0)) (log (cl:float a 1d0)))))))
    (when (and approx (<= (abs (numerator approx)) 2000) (<= (denominator approx) 2000))
      (let ((p (numerator approx)) (q (denominator approx)))
        (when (= (expt c q) (expt a p)) approx)))))

(defun log-ratio-end (c a)
  "The end log c / log a for exact c, a > 0 (a /= 1); inf / minf / 0 at the
limits c in {0, inf} and a in {0, 1, inf} (the limit in c is taken first)."
  (flet ((sgn-log (v) (cond ((eq v 'inf) 1) ((zerop v) -1) ((< v 1) -1) ((> v 1) 1) (t 0))))
    (cond ((and (numberp c) (= c 1)) 0)
          ((or (eq c 'inf) (zero-p c))
           (if (= (sgn-log c) (sgn-log a)) 'inf 'minf))
          ((or (eq a 'inf) (zero-p a)) 0)
          ((exact-log-ratio c a))
          (t (lambda (p) (let ((q (+ p 10))) (hp/ (hp-log c q) (hp-log a q) p)))))))

(defun log-ratio-end-at-1 (c side)
  "log c / log a as a tends to 1 from below (SIDE :below) or above."
  (let ((s (cond ((eq c 'inf) 1) ((zero-p c) -1) ((< c 1) -1) ((> c 1) 1) (t 0))))
    (cond ((zerop s) 0)
          ((eq (= s 1) (eq side :above)) 'inf)
          (t 'minf))))

(defun interval-pow-rev2 (a1 a2 c1 c2 &optional (a 'minf) (b 'inf))
  "y in X with a^y in C for some a in A (1788 powRev2; a > 0, or a = 0 with
y > 0)."
  (unless (or (null a1) (null c1) (null a)
              (bad-interval-p a1 a2) (bad-interval-p c1 c2) (bad-interval-p a b))
    (let* ((fl (fl-p a1 a2 c1 c2 a b))
           (a1 (ex a1)) (a2 (ex a2)) (c1 (ex c1)) (c2 (ex c2))
           (pieces nil))
      (when (x<= 0 c2)
        (let ((cl (xmax c1 0)) (ch c2))
          (flet ((add-piece (lo hi lo-real hi-real lo-at1 hi-at1)
                   ;; a in [lo, hi], on one side of 1.  LO-AT1 / HI-AT1: that
                   ;; end is 1 itself (a limit).  *-REAL: the end is in A.
                   (push (corner-piece
                          (loop for (c c-real) in (distinct-ends (list (list cl (x< 0 cl)) (list ch (numberp ch))))
                                collect (cons (if lo-at1 (log-ratio-end-at-1 c :above)
                                                  (log-ratio-end c lo))
                                              (and c-real lo-real))
                                unless (eql lo hi) ; a point: one corner, not two copies
                                collect (cons (if hi-at1 (log-ratio-end-at-1 c :below)
                                                  (log-ratio-end c hi))
                                              (and c-real hi-real))))
                         pieces)))
            (unless (x= ch 0)
              (when (and (x< a1 1) (x< 0 a2))       ; part of A in (0, 1)
                (let ((lo (xmax a1 0)) (hi (xmin a2 1)))
                  (add-piece lo hi (x< 0 a1) (x< a2 1) nil (x= hi 1))))
              (when (x< 1 a2)                       ; part of A in (1, inf]
                (let ((lo (xmax a1 1)) (hi a2))
                  (add-piece lo hi (x< 1 a1) (numberp a2) (x= lo 1) nil))))
            ;; a = 1: 1^y = 1 for every y
            (when (and (x<= a1 1) (x<= 1 a2) (x<= c1 1) (x<= 1 c2))
              (push (list 'minf 'inf) pieces))
            ;; a = 0: 0^y = 0 for every y > 0
            (when (and (x<= a1 0) (x<= 0 a2) (x<= c1 0))
              (push (list 0 'inf t nil) pieces)))))
      (let ((r (clip-pieces pieces a b fl)))
        ;; y = 0 is a solution only if 1 is in C and some a > 0
        (if (and r (zero-p (first r)) (zero-p (second r))
                 (not (and (x<= c1 1) (x<= 1 c2) (x< 0 a2))))
            nil
            r)))))

;;; ------------------------------------------------------------------
;;; 5. Decorations (1788 section 8 and 11)
;;; ------------------------------------------------------------------
;;; A decorated interval is the list (lo hi dec), dec one of
;;;   com  nonempty, bounded, and every operation that made it was defined,
;;;        continuous and bounded there
;;;   dac  defined and continuous (on the input, restricted to it)
;;;   def  defined
;;;   trv  nothing known (always the decoration of the empty interval)
;;;   ill  not an interval (NaI), written (nil nil ill)
;;; An operation's result decoration is the lowest of its inputs' decorations
;;; and of what the operation itself guarantees on the inputs (its "local"
;;; decoration).  NaI in gives NaI out.

;;; Exceptions (1788 section 12.12).  An operation that meets one raises a
;;; condition with SIGNAL and then carries on with its result (the empty
;;; interval or NaI), so by default nothing stops: as the standard asks, the
;;; exception is a flag, and the result is still defined.  To see or act on
;;; them, bind a handler, for example
;;;   (handler-bind ((interval-exception
;;;                    (lambda (c) (format t "~a~%" c))))
;;;     (text-to-interval "[3,1]"))
;;; prints the message, and the call still returns nil (empty).  To make them
;;; errors instead, (handler-bind ((interval-exception
;;;                                  (lambda (c) (error "~a" c)))) ...).

(define-condition interval-exception (condition)
  ((operation :initarg :operation :reader exception-operation)
   (detail :initarg :detail :initform "" :reader exception-detail))
  (:report (lambda (c stream)
             (format stream "~a in ~a~@[: ~a~]"
                     (exception-name c) (exception-operation c)
                     (let ((d (exception-detail c))) (and (plusp (length d)) d))))))

(define-condition undefined-operation (interval-exception) ()
  (:documentation "1788 UndefinedOperation: the inputs make no interval (such
as reversed ends or invalid text); the result is empty or NaI."))
(define-condition possibly-undefined-operation (interval-exception) ()
  (:documentation "1788 PossiblyUndefinedOperation: text whose exact ends are
reversed, but which make an interval once rounded to doubles."))
(define-condition interval-part-of-nai (interval-exception) ()
  (:documentation "1788 IntvlPartOfNaI: the interval part of NaI was asked
for; the result is empty."))

(defun exception-name (c)
  "The 1788 name of the interval exception C, as text: UndefinedOperation,
PossiblyUndefinedOperation, IntvlPartOfNaI or IntervalException."
  (typecase c
    (possibly-undefined-operation "PossiblyUndefinedOperation")
    (undefined-operation "UndefinedOperation")
    (interval-part-of-nai "IntvlPartOfNaI")
    (t "IntervalException")))

(defun raise-interval-exception (type operation &optional (detail ""))
  "Signal an interval exception and return nil, so a caller goes on."
  (signal type :operation operation :detail detail)
  nil)

(defparameter *dec-order* '(ill trv def dac com))

(defun dec-rank (d)
  "The position of the decoration D in *dec-order*, from ill (0) to com (4)."
  (position d *dec-order*))
(defun dec-min (d1 d2)
  "The weaker of the decorations D1 and D2."
  (if (< (dec-rank d1) (dec-rank d2)) d1 d2))

(defun nai ()
  "NaI, Not an Interval: the empty interval with decoration ill."
  (list nil nil 'ill))
(defun nai-p (x)
  "Is the decorated interval X NaI (decoration ill)?"
  (eq (third x) 'ill))

(defun new-dec (lo hi)
  "The decorated interval for a bare one: com if bounded, dac if unbounded,
trv if empty."
  (cond ((null lo) (list nil nil 'trv))
        ((inf-p lo hi) (list lo hi 'dac))
        (t (list lo hi 'com))))

(defun set-dec (lo hi dec)
  "Attach a decoration: ill gives NaI (signalling UndefinedOperation); the
empty interval is always trv; an unbounded interval cannot be com, so it
becomes dac."
  (cond ((eq dec 'ill) (raise-interval-exception 'undefined-operation "setDec" "decoration ill") (nai))
        ((null lo) (list nil nil 'trv))
        ((and (eq dec 'com) (inf-p lo hi)) (list lo hi 'dac))
        (t (list lo hi dec))))

(defun interval-part (x)
  "The bare interval (lo hi) of a decorated interval; nil (empty) for NaI,
signalling IntvlPartOfNaI."
  (cond ((nai-p x) (raise-interval-exception 'interval-part-of-nai "intervalPart"))
        ((null (first x)) nil)
        (t (list (first x) (second x)))))

(defun decoration-part (x)
  "The decoration of the decorated interval X, (lo hi dec)."
  (third x))

(defun valid-ends-p (lo hi)
  "Can lo, hi make an interval?  Numbers or infinities, lo not inf, hi not
minf, lo <= hi."
  (and (or (realp lo) (eq lo 'minf)) (or (realp hi) (eq hi 'inf))
       (x<= lo hi)))

(defun num-end (x)
  "An end given as a number: a float infinity becomes inf / minf, and a float
NaN nil (which is not a valid end)."
  (cond ((not (floatp x)) x)
        ((ignore-errors (<= most-negative-double-float x most-positive-double-float)) x)
        ((ignore-errors (> x 0)) 'inf)
        ((ignore-errors (< x 0)) 'minf)
        (t nil)))

(defun interval-from-nums (lo hi &aux (lo (num-end lo)) (hi (num-end hi)))
  "1788 numsToInterval, bare: (lo hi), or nil (empty) for invalid ends,
signalling UndefinedOperation.  Float infinities become inf / minf."
  (if (valid-ends-p lo hi)
      (list lo hi)
      (raise-interval-exception 'undefined-operation "numsToInterval" (format nil "ends ~(~a~), ~(~a~)" lo hi))))

(defun d-interval-from-nums (lo hi &aux (lo (num-end lo)) (hi (num-end hi)))
  "1788 numsToInterval, decorated: com / dac, or NaI for invalid ends,
signalling UndefinedOperation."
  (if (valid-ends-p lo hi)
      (new-dec lo hi)
      (progn (raise-interval-exception 'undefined-operation "numsToInterval" (format nil "ends ~(~a~), ~(~a~)" lo hi))
             (nai))))

;;; Decorated operations

(defun d-call (bare local ints extra)
  "Apply the bare operation to decorated intervals INTS (plus EXTRA
arguments); LOCAL gives the operation's own decoration from the bare ends."
  (if (some #'nai-p ints)
      (nai)
      (let* ((flat (loop for x in ints append (list (first x) (second x))))
             (r (apply bare (append flat extra))))
        (if (null r)
            (list nil nil 'trv)
            (let* ((dv (if (functionp local) (apply local (append flat extra)) local))
                   (dv (if (and (eq dv 'com) (inf-p (first r) (second r))) 'dac dv)))
              (list (first r) (second r)
                    (reduce #'dec-min (cons dv (mapcar #'third ints)))))))))

(defmacro def-dec (dname bare n local)
  "Define DNAME: the decorated version of BARE.  It takes decorated intervals
(up to N of them; reverse operations take X as optional) and then any extra
arguments (such as the integer of pown)."
  (declare (ignore n))
  `(defun ,dname (&rest args)
     (let ((k (or (position-if-not #'listp args) (length args))))
       (d-call #',bare ,local (subseq args 0 k) (nthcdr k args)))))

(defun com-if (test)
  "The decoration com if TEST holds, else trv: for an operation that is defined
and continuous on the input only when TEST holds."
  (if test 'com 'trv))

(defun step-dec (f jump-p a b)
  "Local decoration of a step function: def if its value changes across X;
if constant, dac when X holds a jump point (f is not continuous there, only
its restriction to X is), else com."
  (let ((fa (if (symbolp a) a (funcall f (rational a))))
        (fb (if (symbolp b) b (funcall f (rational b)))))
    (cond ((not (x= fa fb)) 'def)
          ((funcall jump-p (ex a) (ex b)) 'dac)
          (t 'com))))

(defun integer-in-p (a b)
  "Does [a,b] contain an integer? Ends must be finite numbers."
  (and (numberp a) (numberp b) (<= (ceiling a) (floor b))))
(defun nonzero-integer-in-p (a b)
  "Does [a,b] contain a nonzero integer? Ends must be finite numbers."
  (and (numberp a) (numberp b)
       (let ((l (ceiling a)) (h (floor b))) (and (<= l h) (not (= l h 0))))))
(defun half-integer-in-p (a b)
  "Does [a,b] contain a half integer, n + 1/2? Ends must be finite numbers.
These are the points where rounding ties to away jumps."
  (and (numberp a) (numberp b) (<= (ceiling (- a 1/2)) (floor (- b 1/2)))))

(defun round-away (x)
  "X rounded to the nearest integer, ties away from 0."
  (if (minusp x) (- (floor (+ (- x) 1/2))) (floor (+ x 1/2))))
(defun sign-of-x (x)
  "The sign of the number X: 1, -1 or 0."
  (cond ((plusp x) 1) ((minusp x) -1) (t 0)))

(def-dec d-interval-pos interval-pos 1 'com)
(def-dec d-interval-neg interval-neg 1 'com)
(def-dec d-interval-add interval-add-tight 2 'com)
(def-dec d-interval-sub interval-sub-tight 2 'com)
(def-dec d-interval-mult interval-mult-tight 2 'com)
(def-dec d-interval-div interval-div-tight 2
  (lambda (a b c d) (declare (ignore a b)) (com-if (not (and (x<= c 0) (x<= 0 d))))))
(def-dec d-interval-recip interval-recip-tight 1
  (lambda (c d) (com-if (not (and (x<= c 0) (x<= 0 d))))))
(def-dec d-interval-sqr interval-sqr-tight 1 'com)
(def-dec d-interval-fma interval-fma 3 'com)
(def-dec d-interval-sqrt interval-sqrt 1 (lambda (a b) (declare (ignore b)) (com-if (x<= 0 a))))
(def-dec d-interval-rsqrt interval-rsqrt 1 (lambda (a b) (declare (ignore b)) (com-if (x< 0 a))))
(def-dec d-interval-pown interval-pown 1
  (lambda (a b n) (com-if (not (and (minusp n) (x<= a 0) (x<= 0 b))))))
(def-dec d-interval-pow interval-pow 2
  (lambda (a b c d) (declare (ignore b d)) (com-if (or (x< 0 a) (and (x= a 0) (x< 0 c))))))
(def-dec d-interval-rootn interval-rootn 1
  (lambda (a b n) (com-if (cond ((zerop n) nil)
                                ((and (plusp n) (oddp n)) t)
                                ((plusp n) (x<= 0 a))
                                ((evenp n) (x< 0 a))
                                (t (not (and (x<= a 0) (x<= 0 b))))))))
(def-dec d-interval-hypot interval-hypot 2 'com)
(def-dec d-interval-exp interval-exp 1 'com)
(def-dec d-interval-exp2 interval-exp2 1 'com)
(def-dec d-interval-exp10 interval-exp10 1 'com)
(def-dec d-interval-expm1 interval-expm1 1 'com)
(def-dec d-interval-log interval-log 1 (lambda (a b) (declare (ignore b)) (com-if (x< 0 a))))
(def-dec d-interval-log2 interval-log2 1 (lambda (a b) (declare (ignore b)) (com-if (x< 0 a))))
(def-dec d-interval-log10 interval-log10 1 (lambda (a b) (declare (ignore b)) (com-if (x< 0 a))))
(def-dec d-interval-logp1 interval-logp1 1 (lambda (a b) (declare (ignore b)) (com-if (x< -1 a))))
(def-dec d-interval-sin interval-sin 1 'com)
(def-dec d-interval-cos interval-cos 1 'com)
(def-dec d-interval-tan interval-tan 1
  (lambda (a b) (com-if (not (or (inf-p a b) (lattice-point-p (rational a) (rational b) 1/2 1))))))
(def-dec d-interval-asin interval-asin 1 (lambda (a b) (com-if (and (x<= -1 a) (x<= b 1)))))
(def-dec d-interval-acos interval-acos 1 (lambda (a b) (com-if (and (x<= -1 a) (x<= b 1)))))
(def-dec d-interval-atan interval-atan 1 'com)
(def-dec d-interval-atan2 interval-atan2 2
  (lambda (a b c d)
    (cond ((and (x<= a 0) (x<= 0 b) (x<= c 0) (x<= 0 d)) 'trv)  ; holds (0, 0)
          ((and (x< c 0) (x< a 0) (x<= 0 b)) 'def)                ; crosses the cut
          ((and (x< c 0) (x= a 0)) 'dac)                          ; touches it from above
          (t 'com))))
(def-dec d-interval-sinh interval-sinh 1 'com)
(def-dec d-interval-cosh interval-cosh 1 'com)
(def-dec d-interval-tanh interval-tanh 1 'com)
(def-dec d-interval-asinh interval-asinh 1 'com)
(def-dec d-interval-acosh interval-acosh 1 (lambda (a b) (declare (ignore b)) (com-if (x<= 1 a))))
(def-dec d-interval-atanh interval-atanh 1 (lambda (a b) (com-if (and (x< -1 a) (x< b 1)))))
(def-dec d-interval-sign interval-sign 1
  (lambda (a b) (step-dec #'sign-of-x (lambda (a b) (and (x<= a 0) (x<= 0 b)))
                          (if (eq a 'minf) -1 a) (if (eq b 'inf) 1 b))))
(def-dec d-interval-ceil interval-ceil 1 (lambda (a b) (step-dec #'ceiling #'integer-in-p a b)))
(def-dec d-interval-floor interval-floor 1 (lambda (a b) (step-dec #'floor #'integer-in-p a b)))
(def-dec d-interval-trunc interval-trunc 1 (lambda (a b) (step-dec #'truncate #'nonzero-integer-in-p a b)))
(def-dec d-interval-round-ties-to-even interval-round-ties-to-even 1
  (lambda (a b) (step-dec #'round #'half-integer-in-p a b)))
(def-dec d-interval-round-ties-to-away interval-round-ties-to-away 1
  (lambda (a b) (step-dec #'round-away #'half-integer-in-p a b)))
(def-dec d-interval-abs interval-abs 1 'com)
(def-dec d-interval-min interval-min 2 'com)
(def-dec d-interval-max interval-max 2 'com)
;; Set operations, cancellation and reverse operations are not point
;; functions, so their results are trv.
(def-dec d-interval-intersect interval-intersect 2 'trv)
(def-dec d-interval-hull interval-hull 2 'trv)
(def-dec d-interval-cancel-minus interval-cancel-minus 2 'trv)
(def-dec d-interval-cancel-plus interval-cancel-plus 2 'trv)
(def-dec d-interval-abs-rev interval-abs-rev 2 'trv)
(def-dec d-interval-sqr-rev interval-sqr-rev 2 'trv)
(def-dec d-interval-cosh-rev interval-cosh-rev 2 'trv)
(def-dec d-interval-sin-rev interval-sin-rev 2 'trv)
(def-dec d-interval-cos-rev interval-cos-rev 2 'trv)
(def-dec d-interval-tan-rev interval-tan-rev 2 'trv)
(def-dec d-interval-mul-rev interval-mul-rev 3 'trv)
(def-dec d-interval-pow-rev1 interval-pow-rev1 3 'trv)
(def-dec d-interval-pow-rev2 interval-pow-rev2 3 'trv)

(defun d-interval-pown-rev (c x n)
  "Decorated pownRev(C, X, n) (the integer last, as in the standard)."
  (d-call (lambda (c1 c2 a b) (interval-pown-rev c1 c2 n a b)) 'trv (list c x) nil))

(defun d-interval-mul-rev-to-pair (b c)
  "Decorated mulRevToPair: when 0 is not in B this is the division C / B
(decorated as division) and an empty trv second part; otherwise two trv
intervals.  NaI in gives NaI NaI."
  (cond
    ((or (nai-p b) (nai-p c)) (list (nai) (nai)))
    ((and (first b) (not (and (x<= (first b) 0) (x<= 0 (second b)))))
     (list (d-interval-div c b) (list nil nil 'trv)))
    (t
     (mapcar (lambda (r) (if r (list (first r) (second r) 'trv) (list nil nil 'trv)))
              (interval-mul-rev-to-pair (first b) (second b) (first c) (second c))))))

;;; Text to interval (1788 section 9.7.2)

(defun clamped-expt (base k)
  "base^k, with k cut off at +-100000, far outside the doubles, so that text
such as 1e999999999 does not build a gigantic number."
  (expt base (max -100000 (min 100000 k))))

(defun digits-p (s &optional (radix 10) dot)
  "Is S one or more digits (with at most one point among them, if DOT)?"
  (let ((ds (if dot (remove #\. s :count 1) s)))
    (and (plusp (length ds)) (every (lambda (c) (digit-char-p c radix)) ds))))

(defun parse-real-text (s)
  "An exact rational (or inf / minf) from text: decimal (1.5e-3, 1.e2),
hexadecimal (0x1.8p3), a ratio of integers (-1/10), or inf / infinity.
Nil if it is not a number."
  (let* ((s (string-trim " " s))
         (neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (body (string-left-trim "+-" s)))
    (when (and (plusp (length body)) (<= (- (length s) (length body)) 1)
               (not (find #\Space body)))
      (cond ((member body '("inf" "infinity") :test #'string-equal) (if neg 'minf 'inf))
            ((and (> (length body) 2) (string-equal (subseq body 0 2) "0x"))
             (let ((p (position #\p body :test #'char-equal)))
               (when (digits-p (subseq body 2 p) 16 t)
                (ignore-errors
                (let* ((digits (subseq body 2 p))
                       (dot (position #\. digits))
                       (mant (parse-integer (remove #\. digits) :radix 16))
                       (places (if dot (- (length digits) dot 1) 0))
                       (ex (if p (parse-integer body :start (1+ p)) 0)))
                  (* (if neg -1 1) mant (expt 16 (- places)) (clamped-expt 2 ex)))))))
            ((find #\/ body)
             (let ((k (position #\/ body)))
               (when (and (digits-p (subseq body 0 k)) (digits-p (subseq body (1+ k))))
                 (let ((n (parse-integer body :end k)) (d (parse-integer body :start (1+ k))))
                   (and (not (zerop d)) (* (if neg -1 1) (/ n d)))))))
            (t (let* ((e (position-if (lambda (c) (char-equal c #\e)) body))
                      (mant (subseq body 0 e))
                      (dot (position #\. mant))
                      (digits (remove #\. mant)))
                 (when (digits-p mant 10 t)
                   (let ((ex (if e (ignore-errors (parse-integer body :start (1+ e))) 0)))
                     (when ex
                       (* (if neg -1 1) (parse-integer digits)
                          (clamped-expt 10 (- ex (if dot (- (length mant) dot 1) 0)))))))))))))

(defun parse-uncertain (s)
  "The uncertain form  m?r[u|d][e<exp>]  (or m??...): m plus or minus r
units in the last decimal place of m.  Returns (lo hi bounded-p) exact, or nil."
  (let ((q (position #\? s)))
    (when q
      (let* ((m-text (subseq s 0 q))
             (rest (subseq s (1+ q)))
             (inf-rad (and (plusp (length rest)) (char= (char rest 0) #\?)))
             (rest (if inf-rad (subseq rest 1) rest))
             (rdigits (subseq rest 0 (or (position-if-not #'digit-char-p rest) (length rest))))
             (rest (subseq rest (length rdigits)))
             (dir (and (plusp (length rest)) (member (char-downcase (char rest 0)) '(#\u #\d))
                       (char-downcase (char rest 0))))
             (rest (if dir (subseq rest 1) rest))
             (ex (cond ((zerop (length rest)) 0)
                       ((char-equal (char rest 0) #\e) (ignore-errors (parse-integer rest :start 1)))
                       (t nil)))
             (m (and (digits-p (string-left-trim "+-" m-text) 10 t) (parse-real-text m-text))))
        (when (and ex (rationalp m) (not (and inf-rad (plusp (length rdigits)))))
          (let* ((dot (position #\. m-text))
                 (ulp (expt 10 (- (if dot (- (length m-text) dot 1) 0))))
                 (r (cond (inf-rad nil)
                          ((zerop (length rdigits)) (/ ulp 2))
                          (t (* ulp (parse-integer rdigits)))))
                 (scale (clamped-expt 10 ex))
                 (mm (* m scale)))
            (if inf-rad
                (list (if (eql dir #\u) mm 'minf) (if (eql dir #\d) mm 'inf) nil)
                (let ((rr (* r scale)))
                  (list (if (eql dir #\u) mm (- mm rr)) (if (eql dir #\d) mm (+ mm rr)) t)))))))))

(defun text-interval-parts (text)
  "Parse interval text: returns (lo hi dec bounded-p) with exact ends, or
:empty (with dec), :nai, or nil when it is not valid."
  (let* ((s (string-trim " " text))
         (us (position #\_ s :from-end t))
         (dec-text (and us (> us (or (position #\] s :from-end t) -1)) (subseq s (1+ us))))
         (s (if dec-text (subseq s 0 us) s))
         (dec (and dec-text (find dec-text '("com" "dac" "def" "trv" "ill") :test #'string-equal))))
    (when (and dec-text (null dec)) (return-from text-interval-parts nil))
    (let ((dec (and dec (intern (string-upcase dec) (symbol-package 'com)))))
      (cond
        ((and (plusp (length s)) (char= (char s 0) #\[))
         (let ((close (position #\] s)))
           (unless (and close (= close (1- (length s)))) (return-from text-interval-parts nil))
           (let ((inner (string-trim " " (subseq s 1 close))))
             (cond ((or (string= inner "") (string-equal inner "empty")) (list :empty dec))
                   ((string-equal inner "entire") (list 'minf 'inf dec nil))
                   ((string-equal inner "nai") (list :nai dec))
                   (t (let ((c (position #\, inner)))
                        (if (null c)
                            (let ((v (parse-real-text inner)))
                              (and (rationalp v) (list v v dec t)))
                            (let* ((lt (string-trim " " (subseq inner 0 c)))
                                   (ht (string-trim " " (subseq inner (1+ c))))
                                   (lo (if (string= lt "") 'minf (parse-real-text lt)))
                                   (hi (if (string= ht "") 'inf (parse-real-text ht))))
                              (and lo hi (not (eq lo 'inf)) (not (eq hi 'minf))
                                   (list lo hi dec (and (rationalp lo) (rationalp hi))))))))))))
        (t (let ((u (parse-uncertain s)))
             (and u (list (first u) (second u) dec (third u)))))))))

(defun round-text-ends (lo hi)
  "Exact ends -> the tightest doubles outside them; nil if they are reversed
after rounding.  Ends reversed in exact value but not after rounding signal
PossiblyUndefinedOperation (the value is kept, as ITF1788 expects)."
  (let ((l (if (symbolp lo) lo (rat-double lo 'down)))
        (h (if (symbolp hi) hi (rat-double hi 'up))))
    (when (and (x<= l h) (not (x<= lo hi)))
      (raise-interval-exception 'possibly-undefined-operation "textToInterval"
             "the ends are reversed, but round to an interval"))
    (and (x<= l h) (list l h))))

(defun text-to-interval (text)
  "1788 textToInterval, bare: (lo hi) in doubles; nil (empty) for the empty
interval, and nil with UndefinedOperation when the text is not valid.  A
decoration suffix is not allowed here."
  (let ((p (text-interval-parts text)))
    (flet ((bad (why) (raise-interval-exception 'undefined-operation "textToInterval"
                             (format nil "~s: ~a" text why))))
      (cond ((null p) (bad "not an interval"))
            ((eq (first p) :nai) (bad "NaI is not a bare interval"))
            ((second (and (eq (first p) :empty) p)) (bad "a decoration on a bare interval"))
            ((eq (first p) :empty) nil)
            ((third p) (bad "a decoration on a bare interval"))
            (t (or (round-text-ends (first p) (second p))
                   (bad "the ends are reversed")))))))

(defun d-text-to-interval (text)
  "1788 textToInterval, decorated: (lo hi dec), or NaI when not valid or when
the decoration does not fit (empty must be trv; an unbounded value cannot be
com; ill is never allowed)."
  (let ((p (text-interval-parts text)))
    (flet ((bad (why) (raise-interval-exception 'undefined-operation "textToInterval"
                             (format nil "~s: ~a" text why))
             (nai)))
      (cond ((null p) (bad "not an interval"))
            ((eq (first p) :nai)              ; "[nai]" itself is fine
             (if (second p) (bad "NaI takes no decoration") (nai)))
            ((eq (first p) :empty)
             (if (member (second p) '(nil trv)) (list nil nil 'trv)
                 (bad "the empty interval is only trv")))
            (t (destructuring-bind (lo hi dec bounded) p
                 (cond ((eq dec 'ill) (bad "decoration ill"))
                       ((and (eq dec 'com) (not bounded)) (bad "an unbounded interval is not com"))
                       (t (let ((r (round-text-ends lo hi)))
                            (cond ((null r) (bad "the ends are reversed"))
                                  (dec (set-dec (first r) (second r) dec))
                                  (t (new-dec (first r) (second r)))))))))))))

;;; ------------------------------------------------------------------
;;; 6. Formats: interval to text, exact text, interchange encoding
;;;    (1788 sections 13.4 and 14.4)
;;; ------------------------------------------------------------------

(defun pow10-exponent (q)
  "The integer e with 10^e <= |q| < 10^(e+1), for a rational q /= 0 (exact)."
  (let* ((q (abs q))
         (e (floor (* (- (integer-length (numerator q)) (integer-length (denominator q)))
                      0.30103d0))))
    (loop while (< q (expt 10 e)) do (decf e))
    (loop while (>= q (expt 10 (1+ e))) do (incf e))
    e))

(defun decimal-text (q digits dir)
  "Text for the rational Q rounded to DIGITS significant decimal digits, down
(toward minus infinity) or up, so that reading it back gives a value on the
right side of Q.  Plain notation for moderate sizes, else 1.234e56."
  (if (zerop q)
      "0"
      (let* ((e (pow10-exponent q))
             (scale (expt 10 (- e (1- digits))))
             (m (if (eq dir 'down) (floor q scale) (ceiling q scale)))
             (neg (minusp m))
             (ds (format nil "~d" (abs m))))
        ;; rounding up can carry into a new digit (9.99 -> 10.0)
        (when (> (length ds) digits)
          (setf ds (subseq ds 0 digits)) (incf e))
        (let* ((ds (string-right-trim "0" ds))
               (ds (if (string= ds "") "0" ds))
               (sign (if neg "-" "")))
          (cond ((<= 0 e 20)
                 (let ((int-len (1+ e)))
                   (if (<= (length ds) int-len)
                       (format nil "~a~a~v,,,'0a" sign ds (- int-len (length ds)) "")
                       (format nil "~a~a.~a" sign (subseq ds 0 int-len) (subseq ds int-len)))))
                ((<= -6 e -1)
                 (format nil "~a0.~v,,,'0a~a" sign (- (- e) 1) "" ds))
                (t (format nil "~a~a~@[.~a~]e~d" sign (subseq ds 0 1)
                           (and (> (length ds) 1) (subseq ds 1)) e)))))))

(defun end-text (v digits dir)
  "Text for one end V: Inf, -Inf, or V rounded to DIGITS significant digits in
direction DIR, as decimal-text gives it."
  (cond ((eq v 'inf) "Inf")
        ((eq v 'minf) "-Inf")
        (t (decimal-text (rational v) digits dir))))

(defun interval-to-text (lo hi &key (digits 17) (form :inf-sup) dec)
  "1788 intervalToText: decimal text for [lo, hi] that, read back by
text-to-interval, gives an interval containing it (the low end is rounded
down, the high end up, to DIGITS significant digits).  FORM :inf-sup gives
\"[l, u]\"; :uncertain gives \"m?r\" (m plus or minus r units in its last
place).  DEC, a decoration, is added as a suffix (\"_com\").  The empty
interval is \"[empty]\", the whole line \"[entire]\", NaI \"[nai]\"."
  (let ((body
          (cond ((eq dec 'ill) "[nai]")
                ((null lo) "[empty]")
                ((and (eq lo 'minf) (eq hi 'inf)) "[entire]")
                ((and (eq form :uncertain) (numberp lo) (numberp hi))
                 (uncertain-text (rational lo) (rational hi) digits))
                (t (format nil "[~a, ~a]" (end-text lo digits 'down) (end-text hi digits 'up))))))
    (if (and dec (not (eq dec 'ill)))
        (format nil "~a_~(~a~)" body dec)
        body)))

(defun uncertain-text (lo hi digits)
  "\"m?r\" with [m - r u, m + r u] containing [lo, hi], u the unit in the
last place of m; m has DIGITS significant digits at most, and fewer when the
interval is wide (so that r stays below 100)."
  (let* ((mid (/ (+ lo hi) 2))
         (big (max (abs lo) (abs hi)))
         (e (if (zerop big) 0 (pow10-exponent big))))
    (loop for places from (- digits 1 e) downto (- -400 e) do
      (let* ((u (expt 10 (- places)))
             (m (round mid u))                 ; m * u: mid on the grid
             (r (ceiling (max (- (* m u) lo) (- hi (* m u))) u)))
        (when (< r 100)
          ;; an exact midpoint needs no trailing zeros: 2.000?0 is 2?0
          (when (zerop r)
            (loop while (and (> places 0) (not (zerop m)) (zerop (mod m 10)))
                  do (setf m (/ m 10)) (decf places))
            (when (zerop m) (setf places 0)))
          (let* ((neg (minusp m))
                 (ds (format nil "~d" (abs m)))
                 (mant (cond ((<= places 0) (format nil "~a" ds))
                             (t (let ((ds (if (<= (length ds) places)
                                              (format nil "~v,,,'0a~a" (- (1+ places) (length ds)) "" ds)
                                              ds)))
                                  (format nil "~a.~a" (subseq ds 0 (- (length ds) places))
                                          (subseq ds (- (length ds) places)))))))
                 (exp-part (if (minusp places) (format nil "e~d" (- places)) "")))
            (return-from uncertain-text
              (format nil "~a~a?~d~a" (if neg "-" "") mant r exp-part))))))))

;;; Exact text: hexadecimal for doubles, a ratio for other rationals.  It
;;; reads back with exact-to-interval to the very same interval.

(defun rational-exact-text (q)
  "Exact text for Q: Inf, -Inf, a double in hexadecimal (0x1.8p+1), an integer,
or a fraction n/d."
  (cond ((eq q 'inf) "Inf")
        ((eq q 'minf) "-Inf")
        ((floatp q)
         (if (zerop q)
             "0x0p+0"
             (multiple-value-bind (m e s) (integer-decode-float q)
               ;; m * 2^e, m with 53 bits: write as 0x1.hhh...p+E
               (let* ((len (integer-length m))
                      (frac (- m (ash 1 (1- len))))
                      (hex-digits (ceiling (1- len) 4))
                      (frac (ash frac (- (* 4 hex-digits) (1- len)))))
                 (format nil "~a0x1~@[.~a~]p~@d" (if (minusp s) "-" "")
                         (let ((h (if (plusp hex-digits)
                                      (string-right-trim "0" (format nil "~(~v,'0x~)" hex-digits frac))
                                      "")))
                           (and (plusp (length h)) h))
                         (+ e (1- len)))))))
        ((integerp q) (format nil "~d" q))
        (t (format nil "~d/~d" (numerator q) (denominator q)))))

(defun interval-to-exact (lo hi &optional dec)
  "1788 intervalToExact: text that exact-to-interval reads back as exactly
this interval (double ends in hexadecimal, rationals as ratios)."
  (let ((body (cond ((eq dec 'ill) "[nai]")
                    ((null lo) "[empty]")
                    (t (format nil "[~a,~a]" (rational-exact-text lo) (rational-exact-text hi))))))
    (if (and dec (not (eq dec 'ill))) (format nil "~a_~(~a~)" body dec) body)))

(defun exact-to-interval (text)
  "1788 exactToInterval: the interval written by interval-to-exact, with no
rounding (hex ends come back as doubles, ratios as ratios).  Returns (lo hi)
or, for decorated text, (lo hi dec).  Text that is not bracketed, has its ends
reversed, or has a decoration that does not fit gives nil (NaI for decorated
text), signalling UndefinedOperation."
  (let* ((text (string-trim " " text))
         (p (and (eql 0 (position #\[ text)) (text-interval-parts text))))
    (or (cond ((null p) nil)
              ((eq (first p) :empty)
               (case (second p)
                 ((nil) (return-from exact-to-interval nil))
                 (trv (list nil nil 'trv))))
              ((eq (first p) :nai) (and (null (second p)) (nai)))
              (t (destructuring-bind (lo hi dec bounded) p
                   (and (x<= lo hi) (not (eq dec 'ill)) (or bounded (not (eq dec 'com)))
                        (exact-ends text lo hi dec)))))
        (progn (raise-interval-exception 'undefined-operation "exactToInterval" (format nil "~s" text))
               (if (search "_" text) (nai) nil)))))

(defun exact-ends (text lo hi dec)
  "LO, HI as TEXT wrote them: a hex end that is a double becomes one."
  (let* ((inner (subseq text 1 (position #\] text)))
         (c (position #\, inner))
         (texts (if c (list (subseq inner 0 c) (subseq inner (1+ c))) (list inner inner))))
    (flet ((as-written (v tx)
             (let ((x (and (rationalp v) (search "0x" tx :test #'char-equal)
                           (rat-double v 'down))))
               (if (and x (floatp x) (= (rational x) v)) x v))))
      (list* (as-written lo (first texts)) (as-written hi (second texts))
             (and dec (list dec))))))

;;; Interchange encoding (1788 section 14.4): a bare interval of binary64 is
;;; 16 octets, the IEEE 754 binary64 encodings of the low end and then the
;;; high end, each most significant octet first.  The empty interval is
;;; written as [+inf, -inf].  A decorated interval adds one octet after them:
;;; ill 0, trv 4, def 8, dac 12, com 16.  (Octet order, the empty interval's
;;; encoding and the decoration values follow my reading of 1788; they have
;;; not been checked against the text.)

(defun double-bits (x)
  "The 64-bit IEEE 754 encoding of the double X (or inf / minf) as an integer."
  (cond ((eq x 'inf) #x7FF0000000000000)
        ((eq x 'minf) #xFFF0000000000000)
        (t (let ((x (cl:float x 1d0)))
             (if (zerop x)
                 (if (minusp (float-sign x)) (ash 1 63) 0)
                 (multiple-value-bind (m e s) (integer-decode-float x)
                   (let* ((sign (if (minusp s) 1 0))
                          (len (integer-length m))
                          (exp (+ e len -1 1023)))
                     (if (<= exp 0)                        ; subnormal
                         (logior (ash sign 63) (ash m (+ e 1074)))
                         (logior (ash sign 63) (ash exp 52)
                                 (ldb (byte 52 0) (ash m (- 53 len))))))))))))

(defun bits-double (b)
  "The double (or inf / minf) with IEEE 754 encoding B."
  (let ((sign (if (logbitp 63 b) -1 1))
        (exp (ldb (byte 11 52) b))
        (frac (ldb (byte 52 0) b)))
    (cond ((= exp 2047) (if (zerop frac) (if (= sign 1) 'inf 'minf) :nan))
          ((zerop exp) (* sign (scale-float (cl:float frac 1d0) -1074)))
          (t (* sign (scale-float (cl:float (+ frac (ash 1 52)) 1d0) (- exp 1075)))))))

(defun octets (n count)
  "The COUNT low bytes of the integer N, most significant first."
  (loop for i from (1- count) downto 0 collect (ldb (byte 8 (* 8 i)) n)))

(defparameter *dec-octets* '((ill . 0) (trv . 4) (def . 8) (dac . 12) (com . 16)))

(defun interval-encode (lo hi &optional dec)
  "The interchange octets (a list of 16, or 17 with a decoration) for the
interval; ends that are not doubles are first rounded outward to doubles."
  (let* ((l (cond ((null lo) 'inf) ((symbolp lo) lo) ((floatp lo) lo) (t (rat-double lo 'down))))
         (h (cond ((null lo) 'minf) ((symbolp hi) hi) ((floatp hi) hi) (t (rat-double hi 'up))))
         (bare (append (octets (double-bits l) 8) (octets (double-bits h) 8))))
    (if dec (append bare (list (cdr (assoc dec *dec-octets*)))) bare)))

(defun interval-decode (octets)
  "The interval from interchange octets: (lo hi) from 16, (lo hi dec) from
17; the empty interval is nil (or (nil nil trv)).  Octets that encode no
interval (wrong length, a NaN, reversed ends, a decoration that is unknown or
does not fit) give nil, or NaI from 17, signalling UndefinedOperation."
  (flet ((word (start) (reduce (lambda (acc o) (+ (* acc 256) o)) (subseq octets start (+ start 8))))
         (bad () (raise-interval-exception 'undefined-operation "decode" "not an encoded interval")
           (return-from interval-decode (if (= (length octets) 17) (nai) nil))))
    (unless (member (length octets) '(16 17)) (bad))
    (let* ((l (bits-double (word 0)))
           (h (bits-double (word 8)))
           (dec (and (= (length octets) 17) (car (rassoc (nth 16 octets) *dec-octets*))))
           (empty (and (eq l 'inf) (eq h 'minf))))
      (cond ((eq dec 'ill) (nai))
            ((and (= (length octets) 17) (null dec)) (bad))
            (empty (cond ((null dec) nil) ((eq dec 'trv) (list nil nil 'trv)) (t (bad))))
            ((or (eq l :nan) (eq h :nan) (not (valid-ends-p l h))) (bad))
            ((and (eq dec 'com) (inf-p l h)) (bad))
            (dec (list l h dec))
            (t (list l h))))))
