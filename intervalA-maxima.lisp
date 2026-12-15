#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Claude wrote the converters and macros that migrate the CLisp code.


 |#

(in-package :maxima)
;(load "intervals.lsp")
(load (merge-pathnames "intervals.lsp" *load-truename*))


;;; Converting operands between Maxima and the library
(defun from-max (x)
  (cond ((eq x '$inf) 'inf)
        ((eq x '$minf) 'minf)
        ((and (consp x) (eq (caar x) 'rat)) (/ (second x) (third x)))
        (t x)))

(defun to-max (q)
  (cond ((eq q 'inf) '$inf)
        ((eq q 'minf) '$minf)
        ((typep q 'ratio) (list '(rat simp) (numerator q) (denominator q)))
        (t q)))

(defun to-mlist (interval)
  (cons '(mlist) (mapcar #'to-max interval)))

(defmacro def-wrapper (name fn)
  `(defun ,name (x y)
     (to-mlist (,fn (from-max (second x)) (from-max (third x))
                    (from-max (second y)) (from-max (third y))))))

(defmacro def-wrapper-unary (name fn)
  `(defun ,name (x)
     (to-mlist (,fn (from-max (second x)) (from-max (third x))))))

(def-wrapper $interval_add interval-add)
(def-wrapper $interval_sub interval-sub)
(def-wrapper $interval_mult interval-mult)
(def-wrapper $interval_div interval-div)
(def-wrapper $interval_hull interval-hull)
(def-wrapper $interval_intersect interval-intersect)
(def-wrapper-unary $interval_sqr interval-sqr)
(def-wrapper-unary $interval_recip interval-recip)