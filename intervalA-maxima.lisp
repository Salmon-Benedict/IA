#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Claude wrote the converters and macros that migrate the CLisp code.


 |#

(defvar $interval-empty_form '$interval_empty)

(in-package :maxima)
;(load "intervals.lsp")
(load (merge-pathnames "intervals.lsp" *load-truename*))


;;; How an empty interval is shown. The user sets it in Maxima:
;;;   interval_empty_form: interval_empty;  (default: interval(empty))
;;;   interval_empty_form: emptyset;
;;;   interval_empty_form: false;
(defvar $interval_empty_form '$interval_empty
  "How an empty interval is shown: interval_empty, emptyset or false.")

(defun empty-max ()
  "The Maxima expression for the empty interval, per $interval_empty_form."
  (cond ((eq $interval_empty_form '$emptyset) '$emptyset)
        ((null $interval_empty_form) nil)      ; Maxima false is Lisp nil
        (t (list '($interval simp) '$empty))))  ; default, and any bad value

;;; Converting operands between Maxima and the library
(defun from-max (x)
  (cond ((eq x '$inf) 'inf)
        ((or (eq x '$empty) (eq x '$emptyset)) nil)
        ((eq x '$minf) 'minf)
        ((and (consp x) (eq (caar x) 'rat)) (/ (second x) (third x)))
        (t x)))

(defun to-max (q)
  (cond ((eq q 'inf) '$inf)
        ((eq q 'minf) '$minf)
        ((typep q 'ratio) (list '(rat simp) (numerator q) (denominator q)))
        (t q)))

(defun to-mlist (interval)
  (if (null interval)
      (empty-max)
      (cons '(mlist) (mapcar #'to-max interval))))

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