#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Tests for intervals.lsp (interval arithmetic following the IEEE standard,
by Stewart Breier).
Run from this directory:
  sbcl --noinform --non-interactive --load IA-tests.cld.lisp
|#

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))   ; the library (core migrated from intervals.lsp)

(defvar *ok* 0)
(defvar *bad* 0)

(defun check-result (name got want)
  "Count the check NAME as passed if GOT equals WANT, else as failed, and
report it."
  (if (equal got want) (incf *ok*) (incf *bad*))
  (format t "~A: ~A ~A~%" name (if (equal got want) "ok  " "FAIL") got))

(defmacro check (name got want)
  "An error while computing GOT is reported as a FAIL, and the run goes on."
  `(check-result ,name
                 (handler-case ,got (error (e) (format nil "ERROR: ~a" e)))
                 ,want))

(check "[-4, 5]"      (interval-sqr -4 5)       '(0 25))
(check "[-4, -2]"     (interval-sqr -4 -2)      '(4 16))
(check "[4, 5]"       (interval-sqr 4 5)        '(16 25))
(check "[-3, 0]"      (interval-sqr -3 0)       '(0 9))
(check "[0, 0]"       (interval-sqr 0 0)        '(0 0))
(check "[-1/2, 1/3]"  (interval-sqr -1/2 1/3)   '(0 1/4))
(check "[-inf, 5]"    (interval-sqr 'minf 5)    '(0 inf))
(check "[-inf, -2]"   (interval-sqr 'minf -2)   '(4 inf))
(check "[-inf, 0]"    (interval-sqr 'minf 0)    '(0 inf))
(check "[-inf, inf]"  (interval-sqr 'minf 'inf) '(0 inf))
(check "[3, inf]"     (interval-sqr 3 'inf)     '(9 inf))
(check "[0, inf]"     (interval-sqr 0 'inf)     '(0 inf))
(check "[-3, inf]"    (interval-sqr -3 'inf)    '(0 inf))
(check "empty"        (interval-sqr nil nil)    nil)
(check "reversed"     (interval-sqr 2 -3)       nil)
(check "infinity reversed" (interval-sqr 'inf 'minf) nil)
(check "[inf inf]" (interval-sqr 'inf 'inf) nil)
(check "[-inf -inf]" (interval-sqr 'minf 'minf) nil)

(check "add [1,2]+[3,4]"      (interval-add 1 2 3 4)       '(4 6))
(check "add [-1,2]+[-3,5]"    (interval-add -1 2 -3 5)     '(-4 7))
(check "mult [1,2]*[3,4]"     (interval-multiply 1 2 3 4)      '(3 8))
(check "mult [-1,2]*[3,4]"    (interval-multiply -1 2 3 4)     '(-4 8))
(check "mult [-2,-1]*[-4,3]"  (interval-multiply -2 -1 -4 3)   '(-6 8))
(check "mult [-1,2]*[-3,5]"   (interval-multiply -1 2 -3 5)    '(-6 10))
(check "mult [-1,2]*[-1,2]"   (interval-multiply -1 2 -1 2)    '(-2 4))
(check "square [-1,2]"        (interval-sqr -1 2)         '(0 4))

(check "mult [1,2]*[3,inf]"     (interval-multiply 1 2 3 'inf)       '(3 inf))
(check "mult [0,2]*[1,inf]"     (interval-multiply 0 2 1 'inf)       '(0 inf))
(check "mult [-2,-1]*[3,inf]"   (interval-multiply -2 -1 3 'inf)     '(minf -3))
(check "mult [-1,2]*[3,inf]"    (interval-multiply -1 2 3 'inf)      '(minf inf))
(check "mult [-inf,-1]*[2,3]"   (interval-multiply 'minf -1 2 3)     '(minf -2))
(check "mult [-inf,inf]*[-1,1]" (interval-multiply 'minf 'inf -1 1)  '(minf inf))
(check "mult [-inf,2]*[-inf,3]" (interval-multiply 'minf 2 'minf 3)  '(minf inf))

(check "add [1,inf]+[2,3]"       (interval-add 1 'inf 2 3)        '(3 inf))
(check "add [-inf,2]+[3,4]"      (interval-add 'minf 2 3 4)       '(minf 6))
(check "add [-inf,inf]+[1,2]"    (interval-add 'minf 'inf 1 2)    '(minf inf))
(check "add [-inf,2]+[-inf,3]"   (interval-add 'minf 2 'minf 3)   '(minf 5))

(check "neg 5"       (flip-sign 5)      -5)
(check "neg inf"     (flip-sign 'inf)   'minf)
(check "neg minf"    (flip-sign 'minf)  'inf)
(check "sub [5,7]-[1,2]"        (interval-sub 5 7 1 2)          '(3 6))
(check "sub [1,2]-[1,2]"        (interval-sub 1 2 1 2)          '(-1 1))
(check "sub [1,inf]-[2,3]"      (interval-sub 1 'inf 2 3)       '(-2 inf))
(check "sub [1,2]-[1,inf]"      (interval-sub 1 2 1 'inf)       '(minf 1))
(check "sub [-inf,2]-[-inf,3]"  (interval-sub 'minf 2 'minf 3)  '(minf inf))

(check "div [1,2]/[4,8]"  (interval-div 1 2 4 8)       '(1/8 1/2))
(check "div [-2,4]/[1,2]" (interval-div -2 4 1 2)      '(-2 4))
(check "div [1,2]/[0,1]"  (interval-div 1 2 0 1)       '(1 inf))
(check "div [1,2]/[-1,1]" (interval-div 1 2 -1 1)      '(minf inf))
(check "div [1,2]/[0,0]"  (interval-div 1 2 0 0)       nil)
(check "recip [1,inf]"    (interval-recip 1 'inf)      '(0 1))
(check "recip [-inf,-2]"  (interval-recip 'minf -2)    '(-1/2 0))
(check "recip [0,inf]"    (interval-recip 0 'inf)      '(0 inf))
(check "recip [-inf,0]"   (interval-recip 'minf 0)     '(minf 0))
(check "sub [3,3]-[3,3]"  (interval-sub 3 3 3 3)  '(0 0))
;;; intersect / hull
(check "int [1,3]^[2,5]"       (interval-intersect 1 3 2 5)         '(2 3))
(check "int disjoint"          (interval-intersect 1 2 3 4)         nil)
(check "int touching"          (interval-intersect 1 2 2 3)         '(2 2))
(check "int [minf,5]^[2,inf]"  (interval-intersect 'minf 5 2 'inf)  '(2 5))
(check "int [minf,5]^[minf,3]" (interval-intersect 'minf 5 'minf 3) '(minf 3))
(check "int [1,inf]^[2,inf]"   (interval-intersect 1 'inf 2 'inf)   '(2 inf))
(check "int [minf,inf]^[1,2]"  (interval-intersect 'minf 'inf 1 2)  '(1 2))
(check "int [minf,0]^[1,inf]"  (interval-intersect 'minf 0 1 'inf)  nil)
(check "hull [1,2],[5,6]"      (interval-hull 1 2 5 6)              '(1 6))
(check "hull [1,3],[2,5]"      (interval-hull 1 3 2 5)              '(1 5))
(check "hull [minf,0],[1,2]"   (interval-hull 'minf 0 1 2)          '(minf 2))
(check "hull [1,inf],[0,2]"    (interval-hull 1 'inf 0 2)           '(0 inf))

;;; rounding (since the migration to intervalsC.cld.lisp, 2026-12-18): ends are
;;; computed exactly and rounded outward once, to the nearest doubles
(check "exact double sum"  (interval-add 0.5d0 0.5d0 0.25d0 0.25d0) '(0.75d0 0.75d0))
(check "ratios stay exact" (interval-add 1/3 1/3 1/3 1/3)           '(2/3 2/3))
(check "inexact sum: neighbouring doubles"
       (let* ((r (interval-add 0.1d0 0.1d0 0.2d0 0.2d0))
              (x (+ (rational 0.1d0) (rational 0.2d0))))
         (list (= (rational (first r)) (rational (rat-double x 'down)))
               (= (rational (second r)) (rational (rat-double x 'up)))))
       '(t t))
;; type in, same type out (decided 2026-12-24), except that singles give
;; doubles: exact -> exact, singles or doubles -> doubles.  A single is exactly
;; a double, and the sum or product of two singles is exactly a double too.
(check "single floats give doubles" (interval-add 0.5 0.5 0.25 0.25) '(0.75d0 0.75d0))
(check "single sum is exact in doubles"
       (interval-add 0.1f0 0.1f0 0.2f0 0.2f0) '(0.30000000447034836d0 0.30000000447034836d0))
(check "single product is exact in doubles"
       (interval-multiply 0.1f0 0.1f0 0.1f0 0.1f0) '(0.010000000298023226d0 0.010000000298023226d0))
(check "ratio and single give neighbouring doubles"
       (interval-add 1/3 1/3 0.5f0 0.5f0) '(0.8333333333333333d0 0.8333333333333334d0))
(check "single and double give doubles" (interval-add 0.5f0 0.5f0 0.25d0 0.25d0) '(0.75d0 0.75d0))
(check "tiny single product is a double, not 0"
       (interval-multiply 1f-30 1f-30 1f-30 1f-30) '(1.0000000063421537d-60 1.0000000063421537d-60))

;;; rounding: results must contain the exact answer
(check "add contains"
       (let ((r (interval-add 0.1d0 0.1d0 0.2d0 0.2d0))
             (x (+ (rational 0.1d0) (rational 0.2d0))))
         (< (rational (first r)) x (rational (second r))))
       t)
(check "mult contains"
       (let ((r (interval-multiply 0.1d0 0.1d0 0.3d0 0.3d0))
             (x (* (rational 0.1d0) (rational 0.3d0))))
         (< (rational (first r)) x (rational (second r))))
       t)

;;; float zeros
(check "recip [0.0,2d0] upper"  (second (interval-recip 0d0 2d0))       'inf)
(check "recip [-2d0,0.0] lower" (first (interval-recip -2d0 0d0))       'minf)
(check "recip [0.0,0.0]"        (interval-recip 0d0 0d0)                nil)
(check "mult 0.0*inf"           (second (interval-multiply 0d0 0d0 1 'inf)) 0d0) ; float in, double out

;;; tiny (subnormal) floats are rounded outward too
(check "subnormal product contains"
       (let ((r (interval-multiply 1d-320 1d-320 0.3d0 0.3d0))
             (x (* (rational 1d-320) (rational 0.3d0))))
         (and (<= (rational (first r)) x) (<= x (rational (second r)))))
       t)
(check "subnormal product stays >= 0"
       (>= (first (interval-multiply 1d-320 1d-320 0.3d0 0.3d0)) 0) t)

;;; tightness: an exact float answer is not widened at all
(check "add 1d0 1d0 tight" (interval-add 1d0 1d0 1d0 1d0) '(2d0 2d0))

;;; overflow at the largest double
(check "mult past max"
       (interval-multiply most-positive-double-float most-positive-double-float 2d0 2d0)
       (list most-positive-double-float 'inf))
(check "mult past -max"
       (first (interval-multiply (- most-positive-double-float) 1d0 2d0 2d0))
       'minf)
(check "add past max"
       (second (interval-add 1d0 most-positive-double-float 3d0 4d0))
       'inf)

;;; empty inputs
(check "add empty"       (interval-add nil nil 1 2)        nil)
(check "sub empty"       (interval-sub 1 2 nil nil)        nil)
(check "mult empty"      (interval-multiply nil nil 1 2)       nil)
(check "div empty"       (interval-div 1 2 nil nil)        nil)
(check "recip empty"     (interval-recip nil nil)          nil)
(check "intersect empty" (interval-intersect 1 2 nil nil)  nil)

;;; hull with empty, and the half-empty guard
(check "hull empty first"  (interval-hull nil nil 1 2)     '(1 2))
(check "hull empty second" (interval-hull 1 2 nil nil)     '(1 2))
(check "hull both empty"   (interval-hull nil nil nil nil) nil)   ; was (nil nil)
(check "hull half empty"   (interval-hull 1 nil 3 4)   nil)
(check "hull reversed"     (interval-hull 2 1 5 6)     nil)
(check "hull bad second"   (interval-hull 1 2 6 5)     nil)
(check "hull inf low"      (interval-hull 'inf 'inf 1 2) nil)

;;; bad-interval-p: t for an impossible interval, nil for a good or empty one
(check "bad [1,2]"         (bad-interval-p 1 2)          nil)
(check "bad point"         (bad-interval-p 2 2)          nil)
(check "bad ratio/float"   (bad-interval-p 1/2 0.5d0)    nil)
(check "bad [minf,5]"      (bad-interval-p 'minf 5)      nil)
(check "bad [3,inf]"       (bad-interval-p 3 'inf)       nil)
(check "bad [minf,inf]"    (bad-interval-p 'minf 'inf)   nil)
(check "bad empty"         (bad-interval-p nil nil)      nil)
(check "bad reversed"      (bad-interval-p 2 1)          t)
(check "bad [inf,inf]"     (bad-interval-p 'inf 'inf)    t)
(check "bad [minf,minf]"   (bad-interval-p 'minf 'minf)  t)
(check "bad [inf,3]"       (bad-interval-p 'inf 3)       t)
(check "bad [3,minf]"      (bad-interval-p 3 'minf)      t)
(check "bad half empty lo" (bad-interval-p nil 5)        t)
(check "bad half empty hi" (bad-interval-p 5 nil)        t)

;;; the largest single float doubled: the answer is a double, so no overflow
(check "max single doubled"
       (interval-multiply most-positive-single-float most-positive-single-float 2.0 2.0)
       (let ((x (* 2 (rational most-positive-single-float)))) (list (cl:float x 1d0) (cl:float x 1d0))))

;;; the known errors from the 2026-12-17 review, fixed by the migration
(check "float 0 with inf, even power" (interval-expt 0.0d0 'inf 2) '(0d0 inf))
(check "square of [0.0,3.0] not below 0" (interval-expt 0.0d0 3.0d0 2) '(0d0 9d0))
(check "mixed ratio and float contains the true sum"
       (let ((r (interval-add 1/3 1/3 -0.3333333333333333d0 -0.3333333333333333d0))
             (x (+ 1/3 (rational -0.3333333333333333d0))))
         (and (<= (rational (first r)) x) (<= x (rational (second r))) (plusp (first r))))
       t)
(check "def-interval-op keeps the docstring"
       (stringp (documentation 'interval-add 'function)) t)

;;; constructor: nums-to-interval
(defun quiet-make (lo hi)          ; hide the warning text during checks
  (let ((*standard-output* (make-broadcast-stream)))
    (nums-to-interval lo hi)))
(check "make 1 3"          (quiet-make 1 3)         '(1 3))
(check "make point"        (quiet-make 2 2)         '(2 2))
(check "make ratio"        (quiet-make 1/3 1/2)     '(1/3 1/2))
(check "make float"        (quiet-make 0.5d0 1d0)   '(0.5d0 1d0))
(check "make minf 5"       (quiet-make 'minf 5)     '(minf 5))
(check "make 3 inf"        (quiet-make 3 'inf)      '(3 inf))
(check "make entire"       (quiet-make 'minf 'inf)  '(minf inf))
(check "make reversed"     (quiet-make 3 1)         nil)
(check "make inf low"      (quiet-make 'inf 'inf)   nil)
(check "make minf high"    (quiet-make 'minf 'minf) nil)
(check "make empty"        (quiet-make nil nil)     nil)
(check "make half empty"   (quiet-make nil 5)       nil)

;;; operations refuse reversed or impossible endpoints (empty result)
(defun quiet (thunk)                 ; hide any message while checking
  (let ((*standard-output* (make-broadcast-stream))) (funcall thunk)))
(check "add reversed first"    (quiet (lambda () (interval-add 2 1 3 4)))        nil)
(check "add reversed second"   (quiet (lambda () (interval-add 1 2 4 3)))        nil)
(check "add inf low"           (quiet (lambda () (interval-add 'inf 'inf 1 2)))  nil)
(check "sub minf high"         (quiet (lambda () (interval-sub 1 2 3 'minf)))    nil)
(check "mult reversed"         (quiet (lambda () (interval-multiply 2 1 3 4)))       nil)
(check "div reversed divisor"  (quiet (lambda () (interval-div 1 2 5 4)))        nil)
(check "recip reversed"        (quiet (lambda () (interval-recip 3 2)))          nil)
(check "intersect reversed"    (quiet (lambda () (interval-intersect 2 1 3 4)))  nil)
(check "add still works"       (interval-add 1 2 3 4)                            '(4 6))
(check "add unbounded works"   (interval-add 'minf 'inf 1 2)                     '(minf inf))

;;; interval-expt: whole-number powers. Expected values were cross-checked
;;; against an independent exact-rational reference (computed in SymPy) for every pair of endpoints
;;; from minf, -3 .. 3, inf and every exponent from -3 to 4.
(defun quiet-expt (lo hi e)
  (let ((*standard-output* (make-broadcast-stream))) (interval-expt lo hi e)))
(check "expt [-2,3]^3"      (quiet-expt -2 3 3)        '(-8 27))
(check "expt [-2,3]^4"      (quiet-expt -2 3 4)        '(0 81))
(check "expt [1,2]^-2"      (quiet-expt 1 2 -2)        '(1/4 1))
(check "expt [-2,3]^0"      (quiet-expt -2 3 0)        '(1 1))
(check "expt [-3,-2]^3"     (quiet-expt -3 -2 3)       '(-27 -8))
(check "expt [-3,-2]^2"     (quiet-expt -3 -2 2)       '(4 9))
(check "expt [-3,-2]^4"     (quiet-expt -3 -2 4)       '(16 81))
(check "expt [-5,0]^2"      (quiet-expt -5 0 2)        '(0 25))
(check "expt [0,3]^2"       (quiet-expt 0 3 2)         '(0 9))
(check "expt [1/2,2/3]^3"   (quiet-expt 1/2 2/3 3)     '(1/8 8/27))
(check "expt [-1,2]^-2"     (quiet-expt -1 2 -2)       '(1/4 inf))
(check "expt [0,0]^-2"      (quiet-expt 0 0 -2)        nil)
(check "expt [2,inf]^-3"    (quiet-expt 2 'inf -3)     '(0 1/8))
(check "expt [-inf,-2]^3"   (quiet-expt 'minf -2 3)    '(minf -8))
(check "expt [-3,inf]^3"    (quiet-expt -3 'inf 3)     '(-27 inf))
(check "expt [-inf,inf]^3"  (quiet-expt 'minf 'inf 3)  '(minf inf))
;; even power with an infinite end: the result is never negative
(check "expt [-inf,inf]^2"  (quiet-expt 'minf 'inf 2)  '(0 inf))
(check "expt [-inf,inf]^4"  (quiet-expt 'minf 'inf 4)  '(0 inf))
(check "expt [-inf,3]^4"    (quiet-expt 'minf 3 4)     '(0 inf))
(check "expt [-inf,0]^2"    (quiet-expt 'minf 0 2)     '(0 inf))
(check "expt [-inf,-3]^4"   (quiet-expt 'minf -3 4)    '(81 inf))
(check "expt [-3,inf]^4"    (quiet-expt -3 'inf 4)     '(0 inf))
(check "expt [0,inf]^2"     (quiet-expt 0 'inf 2)      '(0 inf))
(check "expt [2,inf]^2"     (quiet-expt 2 'inf 2)      '(4 inf))
(check "expt [2,inf]^4"     (quiet-expt 2 'inf 4)      '(16 inf))
;; bad input gives the empty interval
(check "expt reversed"      (quiet-expt 2 1 3)         nil)
(check "expt reversed inf"  (quiet-expt 'inf 'inf 2)   nil)
(check "expt empty"         (quiet-expt nil nil 2)     nil)
;; float endpoints must contain the exact rational power
(defun expt-contains-p (lo hi e)
  (let* ((r (quiet-expt lo hi e))
         (a (expt (rational lo) e)) (b (expt (rational hi) e))
         (low (if (and (evenp e) (<= lo 0 hi)) 0 (min a b)))
         (high (max a b)))
    (and (<= (rational (first r)) low) (>= (rational (second r)) high))))
(let ((state (sb-ext:seed-random-state 1788)) (bad 0))
  (dotimes (i 2000)
    (let* ((lo (- (random 4d0 state) 2))
           (hi (+ lo (random 3d0 state)))
           (e (1+ (random 12 state))))
      (unless (expt-contains-p lo hi e) (incf bad))))
  (check "expt float containment, 2000 random" bad 0))

;;; interval-interval: X^Y = { x^y : x in X, y in Y }.
;;; Negative bases are only real for whole-number exponents (IEEE 1788 pown):
;;; a whole-number point exponent goes to interval-expt, a base entirely below 0
;;; with any other exponent is empty, and a base crossing 0 is clipped to start at 0.
(defun quiet-ii (a b c d)
  (let ((*standard-output* (make-broadcast-stream))) (interval-interval a b c d)))

;; Exponents that are not whole numbers, or infinite ends, go through
;; exp(Y * log X), which gives float enclosures, even when the inputs are exact
;; (decided 2026-12-24: answers through log and exp have float accuracy). Those results must contain
;; the exact answer WANT and be within 1e-12 of it (relative): t or nil.
(defun encloses-tightly-p (got want)
  (flet ((near (g w) (or (eq g w)
                         (and (numberp g) (numberp w)
                              (<= (abs (- (rational g) w))
                                  (* 1/1000000000000 (max 1 (abs w))))))))
    (and got
         (or (eq (first got) 'minf) (eq (first want) 'inf)
             (and (numberp (first got)) (numberp (first want))
                  (<= (rational (first got)) (first want))))
         (or (eq (second got) 'inf) (eq (second want) 'minf)
             (and (numberp (second got)) (numberp (second want))
                  (>= (rational (second got)) (second want))))
         (near (first got) (first want))
         (near (second got) (second want)))))

(defun ii-near (a b c d want)
  "Does interval-interval of [a,b] and [c,d] (with its messages silenced)
enclose WANT tightly?"
  (encloses-tightly-p (quiet-ii a b c d) want))

;; point exponent
(check "ii [-2,3]^2"          (quiet-ii -2 3 2 2)          '(0 9))
(check "ii [-3,-2]^3"         (quiet-ii -3 -2 3 3)         '(-27 -8))
(check "ii [2,3]^0"           (quiet-ii 2 3 0 0)           '(1 1))
;; negative base
(check "ii [-3,-1]^[1,2]"     (quiet-ii -3 -1 1 2)         nil)
(check "ii [-inf,-1]^[1,2]"   (quiet-ii 'minf -1 1 2)      nil)
;; base crossing 0 is clipped to [0, b]
(check "ii [-2,3]^[1,2]"      (quiet-ii -2 3 1 2)          '(0 9))
(check "ii [-inf,3]^[1,2]"    (quiet-ii 'minf 3 1 2)       '(0 9))
(check "ii [-2,inf]^[1,2]"    (quiet-ii -2 'inf 1 2)       '(0 inf))
;; positive base, whole-number exponents (exact)
(check "ii [2,3]^[1,2]"       (quiet-ii 2 3 1 2)           '(2 9))
(check "ii [1/2,2]^[1,2]"     (quiet-ii 1/2 2 1 2)         '(1/4 4))
(check "ii [2,3]^[-2,-1]"     (quiet-ii 2 3 -2 -1)         '(1/9 1/2))
(check "ii [2,3]^[0,2]"       (quiet-ii 2 3 0 2)           '(1 9))
;; base reaching 0
(check "ii [0,3]^[1,2]"       (quiet-ii 0 3 1 2)           '(0 9))
(check "ii [0,3]^[-1,2]"      (quiet-ii 0 3 -1 2)          '(0 inf))
(check "ii [0,3]^[-2,-1]"     (quiet-ii 0 3 -2 -1)         '(1/9 inf))
(check "ii [0,0]^[1,2]"       (quiet-ii 0 0 1 2)           '(0 0))
;; {0}^y is 0 for y > 0; 0^0 and 0^negative are undefined (IEEE pow)
(check "ii [0,0]^[0,2]"       (quiet-ii 0 0 0 2)           '(0 0))
(check "ii [0,0]^[-2,0]"      (quiet-ii 0 0 -2 0)          nil)
(check "ii [0,0]^[-2,1]"      (quiet-ii 0 0 -2 1)          '(0 0))
(check "ii [0,0]^[-2,-1/2]"   (quiet-ii 0 0 -2 -1/2)       nil)
(check "ii [0,0]^[-inf,-1/2]" (quiet-ii 0 0 'minf -1/2)    nil)
(check "ii [0,0]^[-1,-1]"     (quiet-ii 0 0 -1 -1)         nil)
;; infinite high exponent: x^inf is 0, 1 or inf as x <, =, > 1
(check "ii [1,2]^[1,inf]"     (ii-near 1 2 1 'inf '(1 inf))  t)
(check "ii [2,3]^[1,inf]" (ii-near 2 3 1 'inf '(2 inf)) t)
(check "ii [1/2,9/10]^[1,inf]" (ii-near 1/2 9/10 1 'inf '(0 9/10)) t)
(check "ii [1/2,2]^[1,inf]"   (quiet-ii 1/2 2 1 'inf)      '(0 inf))
(check "ii [1,1]^[1,inf]"     (quiet-ii 1 1 1 'inf)        '(1 1))
(check "ii [0,0]^[1,inf]"     (quiet-ii 0 0 1 'inf)        '(0 0))
;; infinite low exponent: the reverse
(check "ii [2,3]^[-inf,1]" (ii-near 2 3 'minf 1 '(0 3)) t)
(check "ii [1/2,9/10]^[-inf,1]" (ii-near 1/2 9/10 'minf 1 '(1/2 inf)) t)
(check "ii [1/2,2]^[-inf,1]"  (quiet-ii 1/2 2 'minf 1)     '(0 inf))
(check "ii [1,1]^[-inf,1]"    (quiet-ii 1 1 'minf 1)       '(1 1))
(check "ii [2,3]^[-inf,-1]" (ii-near 2 3 'minf -1 '(0 1/2)) t)
(check "ii [2,3]^[-inf,0]"    (ii-near 2 3 'minf 0 '(0 1))   t)
;; both exponent ends infinite
(check "ii [2,3]^[-inf,inf]"  (quiet-ii 2 3 'minf 'inf)    '(0 inf))
(check "ii [1/2,2]^[-inf,inf]" (quiet-ii 1/2 2 'minf 'inf) '(0 inf))
(check "ii [0,3]^[-inf,inf]"  (quiet-ii 0 3 'minf 'inf)    '(0 inf))
(check "ii [-2,3]^[-inf,inf]" (quiet-ii -2 3 'minf 'inf)   '(0 inf))
(check "ii [1,1]^[-inf,inf]"  (quiet-ii 1 1 'minf 'inf)    '(1 1))
(check "ii [-3,-1]^[-inf,inf]" (quiet-ii -3 -1 'minf 'inf) nil)
;; infinite base
(check "ii [2,inf]^[1,2]" (ii-near 2 'inf 1 2 '(2 inf)) t)
(check "ii [2,inf]^[-2,-1]" (ii-near 2 'inf -2 -1 '(0 1/2)) t)
(check "ii [2,inf]^[0,2]"     (ii-near 2 'inf 0 2 '(1 inf))  t)
(check "ii [2,inf]^[-inf,1]"  (quiet-ii 2 'inf 'minf 1)    '(0 inf))
(check "ii [2,inf]^[1,inf]" (ii-near 2 'inf 1 'inf '(2 inf)) t)
(check "ii [2,inf]^[-inf,inf]" (quiet-ii 2 'inf 'minf 'inf) '(0 inf))
(check "ii [1,inf]^[1,inf]"   (quiet-ii 1 'inf 1 'inf)     '(1 inf))
(check "ii [0,inf]^[1,2]"     (quiet-ii 0 'inf 1 2)        '(0 inf))
(check "ii [0,inf]^[-1,1]"    (quiet-ii 0 'inf -1 1)       '(0 inf))
;; bad input gives the empty interval
(check "ii reversed base"     (quiet-ii 2 1 1 2)           nil)
(check "ii reversed exponent" (quiet-ii 1 2 2 1)           nil)
(check "ii empty base"        (quiet-ii nil nil 1 2)       nil)
(check "ii empty exponent"    (quiet-ii 1 2 nil nil)       nil)
(check "ii [inf,inf] base"    (quiet-ii 'inf 'inf 1 2)     nil)
(check "ii [inf,inf] exponent" (quiet-ii 1 2 'inf 'inf)    nil)

;; fractional exponents come back as (single-float) enclosures, so test
;; containment exactly: lo^2 <= 2 and hi^2 >= 27 for [2,3]^[1/2,3/2].
(let ((r (quiet-ii 2 3 1/2 3/2)))
  (check "ii [2,3]^[1/2,3/2] contains sqrt 2"
         (<= (* (rational (first r)) (rational (first r))) 2) t)
  (check "ii [2,3]^[1/2,3/2] contains 3^(3/2)"
         (>= (* (rational (second r)) (rational (second r))) 27) t))
(let ((r (quiet-ii 2 3 1/2 'inf)))
  (check "ii [2,3]^[1/2,inf] contains sqrt 2"
         (<= (* (rational (first r)) (rational (first r))) 2) t)
  (check "ii [2,3]^[1/2,inf] high end" (second r) 'inf))
;; a base starting at 0 and a positive exponent keeps an exact 0 low end
(check "ii [0,3]^[1/2,3/2] low end" (zerop (first (quiet-ii 0 3 1/2 3/2))) t)

;; random integer and ratio endpoints with whole-number exponents must equal
;; the hull of the exact corners
(let ((state (sb-ext:seed-random-state 1788)) (bad 0))
  (dotimes (i 500)
    (let* ((a (1+ (random 6 state))) (b (+ a (random 6 state)))
           (c (- (random 8 state) 3)) (d (+ c (random 5 state)))
           (corners (list (expt a c) (expt a d) (expt b c) (expt b d)))
           (want (list (reduce #'min corners) (reduce #'max corners))))
      (unless (equal (quiet-ii a b c d) want) (incf bad))))
  (check "ii exact corners, 500 random" bad 0))

(format t "~%~d ok, ~d FAIL~%" *ok* *bad*)
