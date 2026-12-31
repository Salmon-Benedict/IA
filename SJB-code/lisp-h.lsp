
  (defun inf-p (&rest n)
  "Returns T if any argument in n is 'inf or 'minf.
n: the values to check."
  (if (some (lambda (x) (or (eq x 'inf) (eq x 'minf))) n)
      t
      nil))

  (defun real-p (n)
    (or (inf-p n)
      (null n) ; empty set
      (realp n))
  )

  (defun any (c &rest args)
  "Returns t if any parameters match condition c, otherwise nil."
    (if (some (lambda (x) (equal x c)) args) t nil))

(defun flip-sign (a)

(cond ((null a) nil)
((eq a 'inf) 'minf)
((eq a 'minf) 'inf)
(t (- a))))

(defun incfloat (q)
    (if (zerop q) least-positive-double-float
    (if (minusp q) (flip-sign (decfloat (abs q)))
    (multiple-value-bind (m e s) (integer-decode-float q)
       (declare (ignore s))
       (if (= q most-positive-double-float) 'inf
        (scale-float (float (1+ m) 1d0) e))))))

(defun decfloat (q)
    (if (zerop q) (- least-positive-double-float)
    (if (minusp q) (flip-sign (incfloat (abs q)))
    (multiple-value-bind (m e s) (integer-decode-float q)
      (declare (ignore s))
      (cond ((and (= m  (expt 2 52)) (> e -1074)) ; lower bound
        (scale-float (float (1- (* 2 m)) 1d0) (1- e)))
        (t (scale-float (float (1- m) 1d0) e)))))))
  
(defun sqr (a) (expt a 2))

(defun perfect-square-p (a)
  (and (= (sqr (isqrt (numerator a))) (numerator a))
    (= (sqr (isqrt (denominator a))) (denominator a))))