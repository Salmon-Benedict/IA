#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Interval arithmetic based on the 1788 IEEE standard, by Stewart Breier
Claude was used as a guide through the math, IEEE standard,
suggested some of the code, and wrote most of the tests.

--Don't mix floats and ratios in one call: containment isn't guaranteed.

|#

(defun bad-interval-p (lo hi)
  "True if exactly one end is nil, lo is 'inf, hi is 'minf,
  or they are reversed."  
  (cond ((not (eq (null lo) (null hi))) t)
  ((or  (eq lo 'inf) (eq hi 'minf)) t)
  ((and (numberp lo) (numberp hi) (> lo hi)) t)
  (t nil)))

(defmacro def-interval-op (name args &body body)
  "Like defun, but returns nil if any argument is nil.
  Works with most functions. Some don't need it.
  By Claude."
  `(defun ,name ,args
     (unless (or (some #'null (list ,@args))
     (loop for (lo hi) on (list ,@args) by #'cddr
      thereis (bad-interval-p lo hi)))
       ,@body)))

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

(defun widen-by (q)
"Returns the margin that a rounding will be widened by."

(typecase q (single-float (max least-positive-single-float
              (* (abs q) 2 single-float-epsilon)))

(double-float (max least-positive-double-float
              (* (abs q) 2 double-float-epsilon)))))

(defun round-up (q)

"Note, Check for overflow: M - (q + margin) < 0; M - margin < q; 
M - margin > q, no overflow"


(let ((margin (widen-by q)) (M (typecase q 
  (double-float most-positive-double-float)
  (single-float most-positive-single-float)
  (t nil)))) ; Default case: M is nil if not a float

(cond 
((and (floatp q ) ; float
  (< (- M margin) q)) 'inf) ;overflow
((floatp q) (+ q margin)) ; no overflow
(t q))     ; exact integer or ratio, or 'minf
))

(defun round-down (q)

"Overflow: q - margin < -M; q < margin - M"

(let ((margin (widen-by q)) (M (typecase q 
  (double-float most-positive-double-float)
  (single-float most-positive-single-float)
  (t nil)))) ; Default case: M is nil if not a float

(cond 
((and (floatp q)
  (< q (- margin M))) 'minf) ;overflow
((floatp q) (- q margin)) ; no overflow
(t q))     ; exact integer or ratio, or 'inf
))

(defun widen (lo hi)
"Utilized instead of (list a b) -> (widen a b)
For + - * / expt"
(list (round-down lo) (round-up hi)))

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

(defun interval-sqr (n1 n2)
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
(let ((r1 (expt n1 2)) (r2 (expt n2 2)))
(if (and (minusp n1) (plusp n2))
    (widen 0 (max r1 r2))
  (widen (min r1 r2) (max r1 r2)))
))))

(defun add-infinity (a b)

(cond ((member 'minf (list a b)) 'minf)
((member 'inf (list a b)) 'inf)
(t (+ a b))))

(def-interval-op interval-add (a b c d)    
; [a,b] + [c,d]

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

(def-interval-op interval-mult (a b c d)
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
        (interval-mult a b (first recip) (second recip)))))




(defun interval-hull (a b c d)
"Returns the smaller of a c and the larger of b d;
considering 'inf & 'minf."


(cond
; guard
((bad-interval-p a b) nil)
((bad-interval-p c d) nil)
((null a) (list c d))
((null c) (list a b))
(t (list (min-i a c) (max-i b d)))))

(def-interval-op interval-intersect (a b c d)

(let ((lb (max-i a c)) (ub (min-i b d)))
(cond ((eq lb 'inf) nil)
((eq ub 'minf) nil)
((eq lb 'minf) (list lb ub))
((eq ub 'inf) (list lb ub))
((> lb ub) nil)
(t (list lb ub))
)))

;;; main - empty