#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Interval arithmetic based on the 1788 IEEE standard, by Stewart Breier
Claude was used as a guide through the math, IEEE standard,
suggested some of the code, and wrote most of the tests.
|#

(load (merge-pathnames "lisp-h.lsp" *load-truename*))

(defun bad-interval-p (lo hi)
  "True if exactly one end is nil, lo is 'inf, hi is 'minf,
  or they are reversed."  
  (cond ((not (eq (null lo) (null hi))) t)
  ((or  (eq lo 'inf) (eq hi 'minf)) t)
  ((and (numberp lo) (numberp hi) (> lo hi)) t)
  (t nil)))

(defun flatten-intervals (intervals)
  "Flattens intervals, which may contain lists."
  (cond ((null intervals) nil)
  ((listp (first intervals))
    (list* (first (first intervals)) (second (first intervals))
    (flatten-intervals (rest intervals))))
    ; non-list element
  (t (cons (first intervals) (flatten-intervals (rest intervals)))))) 

(defmacro def-interval-op (name args &body body)
  "Like defun, but returns nil if any argument is nil.
  Handles rounding.
  With strong input from Claude."

  `(defun ,name (&rest all)
      ; for function description.
     ,@(when (stringp (first body)) (list (first body)))
    ; For flattening interval lists
    (if (not (equal (length all) ,(length args)))  
    (setq all (flatten-intervals all)))
      (destructuring-bind ,args all
    (let ((*input-type* (typein (list ,@args)))
      ,@(mapcar (lambda (v) `(,v (exact ,v))) args))
     (unless (or (some #'null (list ,@args))
     (loop for (lo hi) on (list ,@args) by #'cddr
      thereis (and hi (bad-interval-p lo hi))))
           (let ((result (progn ,@body)))
     (when result (widen (first result) (second result)))))))))

;;; Constructors

(defun nums-to-interval (lo hi)

  (cond
  ((or (null lo) (null hi)) (format t "nil input.~%") nil)
  ((eq 'inf lo) (format t "infinity low.~%") nil)
  ((eq 'minf hi) (format t "-infinity high.~%") nil)
  ((and (numberp lo) (numberp hi)
    (< hi lo)) (format t "reversed interval.~%") nil)
  (t (list lo hi))))

;;; Rounding
;;; Type-in -> rational for working on -> Type-out same as type-in
(defvar *input-type* 0)

(defun type-rank (n)
(typecase n
(rational 0)
(single-float 2)
(double-float 2)
((satisfies bigfloat-p) 3)
(t 0)
))

(defun typein (data &optional (datatype 0))
  
  (cond ((null data) datatype)
  ((bigfloat-p (first data)) 3)
  ((< (type-rank (first data)) datatype) (typein (rest data) datatype))
  (t (typein (rest data) (type-rank (first data))))))

(defun exact (data)

  (let ((n (type-rank data)))
  (cond ((= n 3) (bigfloat-way-in data))
  ((>= n 1) (rational data))
  (t data))))

(defun round-up (q)
  
  (if (= *input-type* 2)
  (cond ((eq q 'inf) 'inf)
    ((eq q 'minf) 'minf)
    ((eql q 0) 0d0)
    ((< q 0) (- (round-down (- q)))) ; -
    ; close to 0
    ((and (> q 0) (< q least-positive-double-float))
      least-positive-double-float)
    ; greater than
    ((> q most-positive-double-float) 'inf)
    (t
      (let ((result (float q 1d0)))
      (cond ((>= result q) result)
        (t (incfloat result))))))
  q))

(defun round-down (q)
  
  (if (= *input-type* 2)
  (cond ((eq q 'minf) 'minf)
    ((eq q 'inf) 'inf)
    ((eql q 0) 0d0)
    ; below -max: nothing smaller but minf
    ((< q (- most-positive-double-float)) 'minf)    
    ((< q 0) (- (round-up (- q)))) ; -
    ; close to 0
    ((and (> q 0) (< q least-positive-double-float))
      0d0)
    ; less than
    ((> q most-positive-double-float) most-positive-double-float)
    (t
      (let ((result (float q 1d0)))
      (cond ((<= result q) result)
        (t (decfloat result))))))
  q))

(defun widen-by (q)
"Returns the margin that a rounding will be widened by."

(typecase q (single-float (max least-positive-single-float
              (* (abs q) 2 single-float-epsilon)))

(double-float (max least-positive-double-float
              (* (abs q) 2 double-float-epsilon)))))

(defun round-up-old (q)

"Note, Check for overflow: M - (q + margin) < 0; M - margin < q; 
M - margin > q, no overflow"

(let ((margin (widen-by q)) (M (typecase q 
  (double-float most-positive-double-float)
  (single-float most-positive-single-float)
  (t nil)))) ; Default case: M is nil if not a float

(cond 
((and (floatp q) (< q (- M))) (- M))
((and (floatp q) (< (- M margin) q)) 'inf)
((floatp q) (+ q margin))
(t q))
))

(defun round-down-old (q)

(let ((margin (widen-by q)) (M (typecase q 
  (double-float most-positive-double-float)
  (single-float most-positive-single-float)
  (t nil)))) ; Default case: M is nil if not a float

(cond 
((and (floatp q) (> q M)) M)
((and (floatp q) (< q (- margin M))) 'minf)
((floatp q) (- q margin))
(t q)
)))


(defun widen (lo hi)
"Utilized instead of (list a b) -> (widen a b)
For + - * /"
(list (round-down lo) (round-up hi)))

;;; bigfloats

(defun bigfloat-p (x)

(and (consp x) (consp (car x)) (eq (caar x) 'bigfloat)))

(defun bigfloat-way-in (bf)
;;; Converts a big float coming in from maxima.

  (let ((mantissa (second bf)) (exponent (third bf))
    (precision (third (first bf))))
(*   mantissa (expt 2 (- exponent precision)))))

(defun bigfloat-way-out (q  &optional (dr 'up) (precision 56))
;;; Converts into a big float going out to maxima.
;;; dr defaults 'up, otherwise 'down

(if (zero-p q) (return-from bigfloat-way-out
    (list (list 'bigfloat 'simp precision) 0 0)))

  (let ((e
    (- (integer-length (numerator (abs q))) (integer-length (denominator q))))
    )
; estimate e
    (if (>= (abs q) (expt 2 e)) (incf e))
    (let (( mantissa (* q (expt 2 (- precision e)))))
; estimate mantissa
    (if (equal dr 'up) (setf mantissa(ceiling mantissa))
      (setf mantissa(floor mantissa)))
; exactly 2^56; 
  (when (= (abs mantissa) (expt 2 precision))
     (setf mantissa (/ mantissa 2)) (incf e))

  (list (list 'bigfloat 'simp precision) mantissa e))))

;;; Helpers / utilities

(defun zero-p (n)
"Replaces zerop, because zerop and equal error on 'inf 'minf."
(and (numberp n) (zerop n)))

;;; Handling +/- infinity for min/max

(defun max-i (a b)

(cond ((eq a 'minf) b)
((eq b 'minf) a)
((member 'inf (list a b)) 'inf)
((> a b) a)
(t b)))

(defun min-i (a b)

(cond ((eq a 'inf) b)
((eq b 'inf) a)
((member 'minf (list a b)) 'minf)
((< a b) a)
(t b)))

;;; Interval Arithmetic

;; Interval Exponents

#|
(defun interval-sqr (n1 n2)
;;; Vestigial. Replaced by interval-expt.

(cond
((or (null n1) (null n2)) nil)
; infinity and - infinity cases
((or (eq n1 'inf) (eq n2 'minf)) (format t "Reversed endpoints.~%"))
((and (eq n1 'minf) (eq n2 'inf)) (list 0 'inf))
((and (eq n1 'minf) (minusp n2)) (widen (expt n2 2) 'inf))
((and (eq n1 'minf)) (list 0 'inf)) ; n2 is zero or positive
((and (minusp n1) (eq n2 'inf)) (list 0 'inf))
((and (plusp n1) (eq n2 'inf)) (widen (expt n1 2) 'inf))
((and (zero-p n1) (eq n2 'inf)) (list 0 'inf))
((< n2 n1) (format t "Reversed endpoints.~%"))

(t
(let ((r1 (expt n1 2)) (p2 (expt n2 2)))
(if (and (minusp n1) (plusp n2))
    (widen 0 (max r1 p2))
  (widen (min r1 p2) (max r1 p2)))
))))
|#
(def-interval-op interval-expt (n1 n2 e)

(cond
((or (null n1) (null n2)) nil)
((minusp e) (expt-minus n1 n2 e)) ;; negative e
;; even or odd - infinity cases
((bad-interval-p n1 n2) nil)
((eq e 0) (list 1 1))
;; even e
((evenp e)
;; infinity and - infinity cases
(let ((p1 (if (inf-p n1) n1 (expt n1 e)))
    (p2 (if (inf-p n2) n2 (expt n2 e))))
(if (eq n1 'minf) (setf p1 'inf))
(if (eq n2 'minf) (setf p2 'inf))

(cond
((and (eq n1 'minf) (eq n2 'inf)) (list 0 'inf))
((and (eq p1 0) (eq n2 'inf)) (list p1 p2))
((and (eq p1 0) (eq n2 'minf)) (list p1 n2))
((and (eq p2 0) (eq n1 'minf)) (list 0 'inf))
((and (eq p2 0) (eq n2 'inf)) (list 0'inf))
((and (eq n1 'minf) (minusp n2)) (widen p2 'inf))
((and (eq n2 'minf) (minusp n1)) (widen p1 'inf)) ;
((and (eq n1 'minf) (plusp n2)) (list 0 'inf))

((and (plusp n1) (eq n2 'inf)) (widen p1 'inf))
((and (minusp n1) (eq n2 'inf)) (list 0 'inf))
; non-infinite

(t 
(if (and (minusp n1) (plusp n2))
    (widen 0 (max p1 p2))
    (widen (min p1 p2) (max p1 p2)))))
))
;odd e
((oddp e) 
; infinity and - infinity cases
(let ((p1 (if (inf-p n1) n1 (expt n1 e)))
    (p2 (if (inf-p n2) n2 (expt n2 e))))

(cond
; non-infinite
(t (widen p1 p2))
(t nil)
)))))

(defun expt-minus (n1 n2 e)
"Negative exponent handler for interval-expt."

(let ((p1 (first (interval-expt n1 n2 (- e))))
      (p2 (second (interval-expt n1 n2 (- e)))))
  (interval-recip p1 p2)))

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
  "X^Y = { x^y : x in X, y in Y }
  [lo hi] from set."

  (cond ((and (integerp c) (eql c d))
    (interval-expt a b c)) ; point exponent
  ((and (numberp b) (minusp b)) nil) ; negative base
  ; base crossing / clip 0
  ((or (eq a 'minf) (minusp a))   (interval-interval 0 b c d)) 
  ((and (zero-p a) (zero-p b)) ; {0}^y is 0 for y > 0; 0^0 and 0^negative undefined
   (if (or (eq d 'inf) (plusp d)) (list 0 0) nil))

  ((and (rationalp a) (rationalp b) (integerp c) (integerp d))
     (let* ((powers (loop
        for x in (list a b)
                        append (loop for y in (list c d)
                                     collect (expt-i x y)))))
      (widen (reduce #'min-i powers) (reduce #'max-i powers))))
  (t ; exp(Y * log X)
    (let ((l (interval-log a b)))
  (when l
    (let ((m (interval-multiply c d (first l) (second l))))
      (when m (interval-exp (first m) (second m)))))))))

#|
"The complex approach, unfinished"

(def-interval-op interval-interval (a b c d)
  "X^Y = { x^y : x in X, y in Y }
  [lo hi] from set."

  (cond ((and (integerp c) (eql c d))
    (interval-expt a b c)) ; point exponent
  ((and (numberp b) (minusp b)) nil)
  ((and (or (eq a 'minf) (minusp a))) (interval-interval 0 b c d))
  ((and (not (inf-p a c d)) (not (minusp a)) (integerp c ) (integerp d))
    (let ((p1 (interval-expt a b c)) (p2 (interval-expt a b d)))
    (interval-hull (first p1) (second p1) (first p2) (second p2))))
((inf-p d)                      ; d = inf, finite c
  (let ((p1 (interval-expt a b c))
        (lo (cond ((< a 1) 0) ((= a 1) 1) (t 'inf)))
        (hi (cond ((or (eq b 'inf) (> b 1)) 'inf) ((= b 1) 1) (t 0))))
    (list (min-i (first p1) lo) (max-i (second p1) hi))))
((eq c 'minf)                   ; c = minf, finite d
  (let ((p1 (interval-expt a b d))
        (lo (cond ((or (eq b 'inf) (> b 1)) 0) ((= b 1) 1) (t 'inf)))
        (hi (cond ((< a 1) 'inf) ((= a 1) 1) (t 0))))
    (list (min-i (first p1) lo) (max-i (second p1) hi))))
(t (let* ((powers (loop
        for x in (list a b)
                        append (loop for y in (list c d)
                                     collect (expt x y)))))
      (widen (reduce #'min-i powers) (reduce #'max-i powers))))))
|#

(defun add-infinity (a b)

(cond ((member 'minf (list a b)) 'minf)
((member 'inf (list a b)) 'inf)
(t (+ a b))))

(def-interval-op interval-add (a b c d)    
" [a,b] + [c,d]"

(widen (add-infinity a c) (add-infinity b d)))

(defun flip-sign (a)

(cond ((eq a 'inf) 'minf)
((eq a 'minf) 'inf)
(t (- a))))

(def-interval-op interval-sub (a b c d)
(interval-add a b (flip-sign d) (flip-sign c)))

(defun sign-of (x)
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
(t (* a b))
))

(def-interval-op interval-multiply (a b c d)
; [a,b] * [c,d]
; compute a·c, a·d, b·c and b·d, then take their min and max.
(let* ((r1 (mult-infinity a c))
      (r2 (mult-infinity a d))
      (r3 (mult-infinity b c))
      (r4 (mult-infinity b d))
      (list-i (list r1 r2 r3 r4)) ;min / max won't work on 'inf & 'minf
      (list-r (remove 'inf (remove 'minf list-i))))
      (cond ((and (member 'inf list-i) (member 'minf list-i))
        (list 'minf 'inf))
      ((member 'inf list-i) (widen (apply #'min list-r) 'inf))
      ((member 'minf list-i) (widen 'minf (apply #'max list-r)))
      (t (widen (apply #'min list-r) (apply #'max list-r))))))


(defun inf-recip (q)
"returns the reciprocal of q, 0 if +- infinity."

(if (member q '(inf minf)) 0 (/ 1 q))
)


(def-interval-op interval-recip (c d)
"For interval-div."

(cond 
((and (zero-p c) (zero-p d)) nil)
((zero-p c) (widen (inf-recip d) 'inf))
((zero-p d) (widen 'minf (inf-recip c)))
((and (= (sign-of c) -1) (= (sign-of d) 1)) (list 'minf 'inf)) ; 0 inside
(t (widen (inf-recip d) (inf-recip c))))) ;0 outside

(def-interval-op interval-div (a b c d)
  (let ((recip (interval-recip c d)))
    (if (null recip)
        nil
        (interval-multiply a b (first recip) (second recip)))))

(defun interval-hull (a b c d)
"Returns the smaller of a c and the larger of b d;
considering 'inf & 'minf."

(cond
; guard
((bad-interval-p a b) nil)
((bad-interval-p c d) nil)
((and (null a) (null c)) nil)
((null a) (list c d))
((null c) (list a b))
(t (list (min-i a c) (max-i b d)))))

(defun point-simplify (a b)
  (cond ((inf-p a b) (list a b)) ;inf / minf?
  ((not (and (realp a) (realp b))) nil)
  ((= a b)
    (if (floatp b) b a))
  (t (list a b))))

(def-interval-op interval-intersect (a b c d)

(let ((lb (max-i a c)) (ub (min-i b d)))
(cond ((eq lb 'inf) nil)
((eq ub 'minf) nil)
((eq lb 'minf) (list lb ub))
((eq ub 'inf) (list lb ub))
((> lb ub) nil)
(t (list lb ub))
)))

(defun sqrt-low (a)

(let
((result (sqrt (float a 1d0))))
(cond ((> (sqr (rational result)) a) (decfloat result))
  (t result))))

(defun sqrt-high (a)

(if (eq a 'inf) 'inf
(let
((result (sqrt (float a 1d0))))
(cond ((< (sqr (rational result)) a) (incfloat result))
  (t result)))))

(defun exact-root-new (original result)
(if (inf-p result) result
(if (perfect-square-p original)
      (/ (isqrt (numerator original)) (isqrt (denominator original)))
   result)))

(def-interval-op interval-sqrt (a b)

; no imaginary handling.
(cond ((and (realp b) (< b 0)) (return-from interval-sqrt nil))
      ((eq a 'minf) (setf a 0))
      ((< a 0) (setf a 0)))
      (list (exact-root-new a (sqrt-low a))
        (exact-root-new b (sqrt-high b))))

;;; main - empty