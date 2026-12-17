;;;; intervalsC.lisp -- an experiment extending the interval library.
;;;;
;;;; Contents, in order:
;;;;   1. enclosures of the constants pi and e
;;;;   2. tight X^Y: integer-root, expt-i-tight, interval-interval-tight,
;;;;      interval-expt-frac
;;;;   3. interval-sqrt, interval-abs, interval-exp, interval-log
;;;;   4. interval-sin, interval-cos, interval-tan
;;;;
;;;; Load with  (load "intervalsC.lisp")  or  sbcl --script intervalsC.lisp.
;;;; It loads lisp-h.lsp and intervals.lsp from its own folder, unless the
;;;; library is already loaded (inside Maxima, intervalA-maxima-2.lisp loads
;;;; this file after the library).  Maxima's package has its own float, exp,
;;;; tan and gcd, so those four are written cl:float, cl:exp, cl:tan, cl:gcd.
;;;;
;;;; Conventions (same as intervals.lsp)
;;;;   An interval goes in as two arguments, lo hi, and comes back as the list
;;;;   (lo hi).  The empty interval is nil.  Endpoints may be integers, ratios,
;;;;   floats, or the symbols inf / minf.  Exact rational endpoints stay exact
;;;;   when the answer is exact.  A float answer is an ENCLOSURE: the low end is
;;;;   <= the true lower value and the high end is >= the true upper value.
;;;;
;;;; How float enclosures are made here (read this once, it is used everywhere)
;;;;   1. An endpoint that is not a double (a ratio, a single) is first
;;;;      bracketed by two doubles, double-down <= x <= double-up.
;;;;   2. The function is evaluated on those doubles with SBCL's double-float
;;;;      exp / log / sin / cos / tan / expt, which call the C math library.
;;;;   3. The result is moved outward by *libm-ulps* units in the last place
;;;;      (down-ulps / up-ulps).  The C library is documented to be accurate
;;;;      to within 1 ulp; 4 is a safety factor, not a proof.  Measured worst
;;;;      error here (40000 random points each): sin/cos 0.83, exp/log/pow 0.51
;;;;      ulps, but tan 2.6 ulps, so tan uses *tan-ulps* = 8.
;;;;      square root is correctly rounded by the hardware, so it only uses 1.
;;;;   intervals.lsp's round-up / round-down add about 1 ulp (widen-by is
;;;;   2*epsilon*|q|), which is too little for library functions, so the
;;;;   functions here step by whole ulps instead.
;;;;
;;;; Overflow: a float overflow raises a Lisp error in this library (known open
;;;; item, not fixed here).  The functions below avoid it: an overflowing high
;;;; end is returned as inf, an overflowing low end as a safe finite value.
;;;; Rationals outside the double range are not converted: they give loose but
;;;; valid ends (inf / minf / 0), noted at each function.
;;;;
;;;; Ideas from MPFI (C, LGPL; read for ideas only, no code used): the "does the
;;;; interval contain a maximum or minimum" test for sin/cos, the rule that tan
;;;; is the whole line if a pole is inside, and the rule that an infinite end
;;;; gives [-1,1] for sin/cos.

;; Skip these when the library is already loaded (inside Maxima it is).
(unless (fboundp 'interval-expt)
  (load (merge-pathnames "lisp-h.lsp" *load-truename*))
  (load (merge-pathnames "intervals.lsp" *load-truename*)))

;;; ------------------------------------------------------------------
;;; Helpers: stepping doubles and rounding a rational to a double bracket
;;; ------------------------------------------------------------------

(defparameter *libm-ulps* 4
  "How many ulps (units in the last place) a C-library result is moved outward.")

(defparameter *tan-ulps* 8
  "Margin for tan.  The C library's tan was measured at up to 2.6 ulps off here
(sin, cos, exp, log and pow: under 1 ulp), so tan gets 8.")

(defparameter *max-double-rational* (rational most-positive-double-float))

(declaim (ftype function next-down))   ; next-up and next-down call each other

(defun next-up (f)
  "The next double above the double F.  Returns inf above the largest double."
  (cond ((zerop f) least-positive-double-float)
        ((minusp f) (- (next-down (- f))))
        ((= f most-positive-double-float) 'inf)
        (t (multiple-value-bind (m e) (integer-decode-float f)
             ;; f = m * 2^e, so the next double is (m+1) * 2^e
             (scale-float (cl:float (1+ m) 1d0) e)))))

(defun next-down (f)
  "The next double below the double F.  Returns minf below the smallest double."
  (cond ((zerop f) (- least-positive-double-float))
        ((minusp f) (let ((u (next-up (- f)))) (if (eq u 'inf) 'minf (- u))))
        (t (multiple-value-bind (m e) (integer-decode-float f)
             (scale-float (cl:float (1- m) 1d0) e)))))

(defun up-ulps (f n)
  "F (a double, or inf) moved up by N ulps."
  (loop repeat n do (when (eq f 'inf) (return)) (setf f (next-up f)))
  f)

(defun down-ulps (f n)
  "F (a double, or minf) moved down by N ulps."
  (loop repeat n do (when (eq f 'minf) (return)) (setf f (next-down f)))
  f)

(defun double-up (q)
  "Smallest double >= the real number Q, or inf if Q is above the doubles."
  (cond ((> q *max-double-rational*) 'inf)
        ((< q (- *max-double-rational*)) (- most-positive-double-float))
        (t (let ((f (cl:float q 1d0)))   ; nearest double, may be below q
             (if (< (rational f) q) (next-up f) f)))))

(defun double-down (q)
  "Largest double <= the real number Q, or minf if Q is below the doubles."
  (cond ((> q *max-double-rational*) most-positive-double-float)
        ((< q (- *max-double-rational*)) 'minf)
        (t (let ((f (cl:float q 1d0)))
             (if (> (rational f) q) (next-down f) f)))))

(defun to-nonneg (x)
  "X, or 0 if X is negative (used to clip results that must be >= 0)."
  (if (and (numberp x) (minusp x)) 0 x))

;;; ------------------------------------------------------------------
;;; 1. Constants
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
  (list (double-down *pi-lo*) (double-up *pi-hi*)))

(defun interval-e-double ()
  "Interval of two adjacent doubles containing e."
  (list (double-down *e-lo*) (double-up *e-hi*)))

;;; ------------------------------------------------------------------
;;; 2. Tight X^Y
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

(defun exact-power (x y)
  "x^y as an exact rational for rational x > 0 and rational y, or nil if it is
not rational, or too big to form.  (4 1/2) -> 2, (8 -2/3) -> 1/4, (2 1/2) -> nil."
  (let ((n (numerator x)) (d (denominator x))
        (p (numerator y)) (q (denominator y)))
    (cond ((= x 1) 1)
          ((> (* (abs p) (+ (integer-length n) (integer-length d))) *exact-bit-limit*) nil)
          ((= q 1) (expt x p))
          ;; a rational q-th root of n/d other than 1 needs n or d >= 2^q
          ((> q (max (integer-length n) (integer-length d))) nil)
          (t (let ((r (exact-root x q)))
               (and r (expt r p)))))))

(defun safe-pow (x y)
  "(expt x y) for doubles x > 0: a double, or inf if it overflows."
  (handler-case (expt x y)
    (floating-point-overflow () 'inf)))

(defun pow-bracket (x y)
  "Enclosure (lo hi) of x^y for finite x > 0 and finite y that is NOT done
exactly.  x and y are bracketed by doubles (the exact values can lie anywhere
in the brackets), x^y = exp(y ln x) is monotone in each variable, so its
extremes over the little box are at the 4 corners.  That is what keeps ratio
exponents inside: rounding y alone moves the answer by about |y ln x| ulps,
and the box covers it.  The corners are then moved out by *libm-ulps*.
If an input is outside the double range the answer is the loose (0 inf)."
  (let ((xl (double-down x)) (xh (double-up x))
        (yl (double-down y)) (yh (double-up y)))
    (if (or (symbolp xl) (symbolp xh) (symbolp yl) (symbolp yh) (zerop xl))
        (list 0 'inf)
        (let* ((corners (list (safe-pow xl yl) (safe-pow xl yh)
                              (safe-pow xh yl) (safe-pow xh yh)))
               (lo (reduce #'min-i corners))
               (hi (reduce #'max-i corners)))
          (list
           ;; lo is inf only if every corner overflowed; then the true value is
           ;; certainly above 0.99 * the largest double
           (if (eq lo 'inf)
               (* 0.99d0 most-positive-double-float)
               (to-nonneg (down-ulps lo *libm-ulps*)))
           (if (eq hi 'inf) 'inf (up-ulps hi *libm-ulps*)))))))

(defun expt-i-tight (x y)
  "Enclosure (lo hi) of x^y at a corner of interval-interval, for x >= 0.
X, Y: numbers or inf / minf, read as limits exactly as expt-i does
(those cases return a point such as (0 0) or (inf inf)).
Otherwise:
 - if x^y is rational and small enough to form (integer-root test), it is exact:
   a rational point (v v) when x is a rational, or the two doubles around v
   when x is a float;
 - else the double-bracketing of pow-bracket."
  (cond ((or (inf-p x y) (zero-p x))
         (let ((v (expt-i x y))) (list v v)))
        (t (let* ((rx (rational x)) (ry (rational y))
                  (v (exact-power rx ry)))
             (cond ((null v) (pow-bracket rx ry))
                   ((floatp x) (list (double-down v) (double-up v)))
                   (t (list v v)))))))

(def-interval-op interval-interval-tight (a b c d)
  "X^Y = { x^y : x in X, y in Y } like interval-interval, with tighter corners.
Same conventions: a whole-number point exponent goes to interval-expt;
a base wholly below 0 gives nil; a base reaching below 0 is clipped to start
at 0; {0}^negative is nil; infinities are limits.
The extremes of x^y are at the four corners; each corner is an enclosure from
expt-i-tight, so the answer is the lowest low and the highest high."
  (cond ((and (integerp c) (eql c d))
         ;; A float zero end is passed as the exact 0: interval-expt tests
         ;; for 0 with eq, and gives an error for (0.0 inf) with an even power.
         (interval-expt (if (zero-p a) 0 a) (if (zero-p b) 0 b) c))
        ((and (numberp b) (minusp b)) nil)
        ((or (eq a 'minf) (minusp a))
         (interval-interval-tight 0 b c d))
        ((and (zero-p b) (not (inf-p d)) (minusp d)) nil)
        (t (let ((boxes (loop for x in (list a b)
                              append (loop for y in (list c d)
                                           collect (expt-i-tight x y)))))
             (list (reduce #'min-i (mapcar #'first boxes))
                   (reduce #'max-i (mapcar #'second boxes)))))))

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
;;; 3. sqrt, abs, exp, log
;;; ------------------------------------------------------------------

(defun sqrt-lower (x)
  "Lower bound of sqrt(x), x >= 0 a number: exact if x is a perfect square."
  (let ((r (and (not (zerop x)) (exact-root (rational x) 2))))
    (cond ((zerop x) 0)
          (r r)
          ;; the hardware square root is correctly rounded (error <= 1/2 ulp)
          (t (to-nonneg (down-ulps (sqrt (double-down x)) 1))))))

(defun sqrt-upper (x)
  "Upper bound of sqrt(x), x >= 0 a number or inf."
  (cond ((eq x 'inf) 'inf)
        ((zerop x) 0)
        (t (or (exact-root (rational x) 2)
               (let ((u (double-up x)))
                 (if (eq u 'inf) 'inf (up-ulps (sqrt u) 1)))))))

(def-interval-op interval-sqrt (a b)
  "sqrt of the part of X at or above 0.  Wholly negative -> nil.
Perfect squares (integers, ratios, floats like 4.0) give exact rationals;
otherwise a double enclosure.  (minf 4) -> (0 2).  A rational above the
double range gives the loose high end inf."
  (if (and (numberp b) (minusp b))
      nil
      (list (sqrt-lower (if (and (numberp a) (minusp a)) 0 (if (eq a 'minf) 0 a)))
            (sqrt-upper b))))

(def-interval-op interval-abs (a b)
  "|x| for x in X.  Exact.  A crossing interval gets low end 0."
  (cond ((and (numberp a) (not (minusp a))) (list a b))          ; all >= 0
        ((and (numberp b) (not (plusp b)))                      ; all <= 0
         (list (flip-sign b) (flip-sign a)))
        (t (list 0 (max-i (flip-sign a) b)))))                  ; crosses 0

(defparameter *exp-max-arg* 709.7827128933839d0
  "A double just below log(most-positive-double-float) = 709.78271289338399...,
so exp of it is finite (checked in the test script).")

(defun exp-lower (x)
  "Lower bound of e^x.  x may be minf."
  (cond ((eq x 'minf) 0)
        ((zerop x) 1)
        (t (let ((d (double-down x)))
             (if (eq d 'minf)
                 0
                 ;; clamp: exp is increasing, so exp(min(d, max-arg)) is still a
                 ;; lower bound, and it cannot overflow
                 (to-nonneg (down-ulps (cl:exp (min d *exp-max-arg*)) *libm-ulps*)))))))

(defun exp-upper (x)
  "Upper bound of e^x.  x may be inf."
  (cond ((eq x 'inf) 'inf)
        ((zerop x) 1)
        (t (let ((d (double-up x)))
             (cond ((eq d 'inf) 'inf)
                   ((> d *exp-max-arg*) 'inf)   ; would overflow: loose but valid
                   ;; a very negative d underflows to 0; up-ulps then gives the
                   ;; smallest positive double, still an upper bound
                   (t (up-ulps (cl:exp d) *libm-ulps*)))))))

(def-interval-op interval-exp (a b)
  "e^X.  exp(minf) = 0, exp(inf) = inf, exp(0) = 1 exactly.
Increasing, so only the ends matter; each end is bracketed by doubles first,
because an input rounding of 1e-16 relative moves exp(x) by x*1e-16 relative
(up to 700 ulps for x near 700).  The high end is inf above about 709.78.
A low end above that is capped at about the largest double (a double cannot
be higher)."
  (list (exp-lower a) (exp-upper b)))

(defun log-lower (x)
  (cond ((or (eq x 'minf) (not (plusp x))) 'minf)
        ((= x 1) 0)
        (t (let ((d (double-down x)))
             (if (zerop d)
                 'minf        ; x below the doubles: loose but valid
                 (down-ulps (log d) *libm-ulps*))))))

(defun log-upper (x)
  (cond ((eq x 'inf) 'inf)
        ((= x 1) 0)
        (t (let ((d (double-up x)))
             (if (eq d 'inf)
                 'inf         ; x above the doubles: loose but valid
                 (up-ulps (log d) *libm-ulps*))))))

(def-interval-op interval-log (a b)
  "ln of the part of X above 0.  X wholly <= 0 -> nil.  A low end <= 0 gives
minf.  log(1) = 0 exactly, log(inf) = inf.  Increasing, ends bracketed first.
A rational above the double range gives the loose high end inf."
  (if (and (numberp b) (not (plusp b)))
      nil
      (list (log-lower a) (log-upper b))))

;;; ------------------------------------------------------------------
;;; 4. sin, cos, tan
;;; ------------------------------------------------------------------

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

(defun libm-at (fn x)
  "Enclosure (lo hi) of fn(x) for a double X, fn one of sin cos tan.
Exact at 0.  Otherwise the C-library value moved out by *libm-ulps*,
and kept inside [-1,1] for sin and cos."
  (if (zerop x)
      (let ((v (if (eq fn 'cos) 1 0))) (list v v))
      ;; cl:sin etc. spelled out: inside Maxima the package shadows tan and exp.
      (let* ((v (funcall (cond ((eq fn 'tan) #'cl:tan)
                               ((eq fn 'sin) #'cl:sin)
                               (t #'cl:cos))
                         x))
             (n (if (eq fn 'tan) *tan-ulps* *libm-ulps*))
             (lo (down-ulps v n))
             (hi (up-ulps v n)))
        (if (eq fn 'tan)
            (list lo hi)
            (list (max -1 lo) (min 1 hi))))))

(defun trig-bracket (a b)
  "The doubles (da db) around the ends A, B, or nil if an end is infinite or
beyond the doubles (then sin/cos answer [-1,1], tan the whole line)."
  (unless (inf-p a b)
    (let ((da (double-down a)) (db (double-up b)))
      (unless (or (symbolp da) (symbolp db))
        (list da db)))))

(defun sin-cos-enclosure (fn a b)
  "Shared by interval-sin and interval-cos.  fn is sin or cos.
1. no finite double bracket, or width >= 2 pi: [-1, 1].
2. a maximum (value 1) is at c*pi + 2 pi k: c = 1/2 for sin, 0 for cos.
   a minimum (value -1) is at c = -1/2 for sin, 1 for cos.
   If one might lie in the bracket the matching end is exactly 1 or -1.
3. otherwise the ends of the range come from the values at the two ends,
   because between extremes the function is monotone."
  (let ((br (trig-bracket a b)))
    (if (null br)
        (list -1 1)
        (let ((ra (rational (first br))) (rb (rational (second br))))
          (if (>= (- rb ra) (* 2 *pi-lo*))
              (list -1 1)
              (let* ((max-c (if (eq fn 'sin) 1/2 0))
                     (min-c (if (eq fn 'sin) -1/2 1))
                     (has-max (lattice-point-p ra rb max-c 2))
                     (has-min (lattice-point-p ra rb min-c 2))
                     (va (libm-at fn (first br)))
                     (vb (libm-at fn (second br))))
                (list (if has-min -1 (min (first va) (first vb)))
                      (if has-max 1 (max (second va) (second vb))))))))))

(def-interval-op interval-sin (a b)
  "sin of X.  Result always inside [-1,1]; exactly -1 or 1 when the interval
may contain a minimum or maximum (it errs toward including them).
An infinite end, or width >= 2 pi, gives (-1 1)."
  (sin-cos-enclosure 'sin a b))

(def-interval-op interval-cos (a b)
  "cos of X.  Same rules as interval-sin."
  (sin-cos-enclosure 'cos a b))

(def-interval-op interval-tan (a b)
  "tan of X.  CONVENTION: if X may contain a pole pi/2 + k pi (it errs toward
yes), or an end is infinite, the answer is the whole line (minf inf), as one
interval, not two pieces.  Otherwise tan is increasing and the ends decide.
Near a pole the result is a huge but finite pair of doubles."
  (let ((br (trig-bracket a b)))
    (if (or (null br)
            (lattice-point-p (rational (first br)) (rational (second br)) 1/2 1))
        (list 'minf 'inf)
        (list (first (libm-at 'tan (first br)))
              (second (libm-at 'tan (second br)))))))
