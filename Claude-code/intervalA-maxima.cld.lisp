#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Claude wrote the converters and macros that migrate the CLisp code.


 |#

(defvar $interval-empty_form '$interval_empty)

(in-package :maxima)
;; The interval library, through ia.cld.lisp: intervalsC.cld.lisp (the core
;; library and the IEEE 1788 functions), then intervals.lsp, whose functions
;; replace the ones of the same name
(unless (fboundp 'interval-add-tight)
  (load (merge-pathnames "ia.cld.lisp" *load-truename*)))


;;; An interval object is the noun ((%ia simp) lo hi): a value, not a call
;;; to be evaluated again (suggested by Barton).  The function $ia, the verb,
;;; checks typed input and returns the noun.  reversealias makes it print as
;;; ia(1,2), without the quote Maxima puts before nouns, so that the printed
;;; form reads back in.
(defprop $ia %ia verb)
(defprop %ia $ia noun)
(defprop %ia $ia reversealias)

;;; An interval is real: realpart(ia(1,2)) is ia(1,2), imagpart(ia(1,2)) is 0,
;;; and conjugate leaves it alone.  So realpart(ia(1,2)+%i*ia(3,4)) is
;;; ia(1,2).  (risplit in rpart.lisp and conjugate.lisp read real-valued.)
(defprop %ia t real-valued)
(defprop $ia t real-valued)

;;; How an empty interval is shown. The user sets it in Maxima:
;;;   interval_empty_form: interval_empty;  (default: ia(empty))
;;;   interval_empty_form: emptyset;
;;;   interval_empty_form: false;
(defvar $interval_empty_form '$interval_empty
  "How an empty interval is shown: interval_empty, emptyset or false.")

(defun empty-max ()
  "The Maxima expression for the empty interval, per $interval_empty_form."
  (cond ((eq $interval_empty_form '$emptyset) '$emptyset)
        ((null $interval_empty_form) nil)      ; Maxima false is Lisp nil
        (t (list '(%ia simp) '$empty))))  ; default, and any bad value

;;; NaI, "Not an Interval" (IEEE 1788, decorated intervals): the result of
;;; making an interval that cannot exist, such as ia(3,1).  It is shown as
;;; ia(nai).  Unlike the empty interval, which is a valid answer (the set
;;; with no points), NaI marks an error, and it is never lost: every
;;; operation on it gives NaI again, also a union, where the empty interval
;;; would drop out.  Its numeric values (inf, mid, ...) are und, and every
;;; test on it is false.

(defun nai-max ()
  "The Maxima expression for NaI, ia(nai)."
  (list '(%ia simp) '$nai))

(defun nai-max-p (x)
  "Is the Maxima value X NaI, ia(nai)?"
  (and (consp x) (consp (car x)) (member (caar x) '(%ia $ia))
       (equal (cdr x) '($nai))))

;;; Bigfloats. A bigfloat end comes in as its exact rational value
;;; (bigfloat-way-in). If any input of an operation was a bigfloat, the result
;;; goes back out as bigfloats at Maxima's current precision (fpprec, in bits),
;;; the low end rounded down and the high end rounded up (bigfloat-way-out).
;;; *bigfloat-ends* is :off outside an operation, nil inside one until a
;;; bigfloat is seen, and t after.
(defvar *bigfloat-ends* :off)

(defmacro with-bigfloat-ends (&body body)
  "Run BODY as one operation: bigfloats seen in it make its results bigfloats.
An IEEE 1788 exception raised inside it (such as UndefinedOperation for a
reversed interval) is shown as a message; the operation still returns its
result."
  `(let ((*bigfloat-ends* nil))
     (handler-bind ((interval-exception
                      (lambda (c) (mtell "interval: ~a~%" c))))
       ,@body)))

;;; Converting operands between Maxima and the library
(defun negated-infinity (x)
  "minf for -inf, inf for -minf, else nil. Maxima keeps -inf as the product
-1 * inf, which is not the symbol minf."
  (when (and (consp x) (consp (car x)) (eq (caar x) 'mtimes)
             (eql (second x) -1) (null (cdddr x)))
    (case (third x)
      ($inf 'minf)
      ($minf 'inf))))

(defun from-max (x)
  "The Maxima value X as a library end: inf and minf (also -inf, -minf) as the
symbols inf and minf, empty or emptyset as nil, a rational ((rat) n d) as
the Lisp ratio n/d, a bigfloat as an exact rational (and bigfloat ends are
noted for the result). Anything else is returned as it is."
  (cond ((eq x '$inf) 'inf)
        ((or (eq x '$empty) (eq x '$emptyset)) nil)
        ((eq x '$minf) 'minf)
        ((negated-infinity x))
        ((and (consp x) (consp (car x)) (eq (caar x) 'rat)) (/ (second x) (third x)))
        ((bigfloat-p x)
         (unless (eq *bigfloat-ends* :off) (setf *bigfloat-ends* t))
         (bigfloat-way-in x))
        (t x)))

(defun to-max (q)
  "The library end Q as a Maxima value: inf and minf as $inf and $minf, a Lisp
ratio as Maxima's ((rat) n d)."
  (cond ((eq q 'inf) '$inf)
        ((eq q 'minf) '$minf)
        ((typep q 'ratio) (list '(rat simp) (numerator q) (denominator q)))
        (t q)))

(defun end-to-max (q dir)
  "One end of a result for Maxima. DIR is down for a low end, up for a high
end; it matters only when the result is given as a bigfloat."
  (if (and (eq *bigfloat-ends* t) (realp q))
      (bigfloat-way-out (rational q) dir fpprec)
      (to-max q)))

(defun to-interval (interval)
  "The library's (lo hi) as Maxima's ia(lo,hi), or the empty interval."
  (if (null interval)
      (empty-max)
      (list '(%ia simp) (end-to-max (first interval) 'down)
            (end-to-max (second interval) 'up))))

;;; The named functions need real numbers.  Anything else is an error with a
;;; message, not a Lisp error from inside the library.
(defun end-number-p (e)
  "Is the Maxima value E a real number, inf or minf?"
  (let ((v (from-max e))) (or (realp v) (and (member v '(inf minf)) t))))

(defun check-ends (name x)
  "Error unless X is ia(a,b) or [a,b] with numeric ends, or empty."
  (unless (or (eq x '$emptyset)
              (and (consp x) (consp (car x)) (member (caar x) '(%ia $ia mlist))
                   (or (equal (cdr x) '($empty))
                       (and (= (length (cdr x)) 2)
                            (every #'end-number-p (cdr x))))))
    (merror "~M: expected an interval whose ends are real numbers, inf or minf; found ~M"
            name x)))

(defun wrapper-end (x n)
  "End N (1 or 2) of X for the library; nil if X is empty."
  (if (or (atom x) (equal (cdr x) '($empty))) nil (from-max (nth n x))))

(defmacro def-wrapper (name fn)
  "Define the Maxima function NAME of two intervals, interval_add and the like:
it checks both arguments, calls the library function FN with their four
ends, and returns ia(lo,hi)."
  `(defun ,name (x y)
     (cond ((or (nai-max-p x) (nai-max-p y)) (nai-max))
           (t (check-ends ',name x)
              (check-ends ',name y)
              (with-bigfloat-ends
                (to-interval (,fn (wrapper-end x 1) (wrapper-end x 2)
                                  (wrapper-end y 1) (wrapper-end y 2))))))))

(defmacro def-wrapper-unary (name fn)
  "Define the Maxima function NAME of one interval, interval_sqr and the like:
it checks the argument, calls the library function FN with its two ends, and
returns ia(lo,hi)."
  `(defun ,name (x)
     (cond ((nai-max-p x) (nai-max))
           (t (check-ends ',name x)
              (with-bigfloat-ends
                (to-interval (,fn (wrapper-end x 1) (wrapper-end x 2))))))))

;; The arithmetic uses the tight (IEEE 1788) versions in intervalsC.cld.lisp.
(def-wrapper $interval_add interval-add-tight)
(def-wrapper $interval_sub interval-sub-tight)
(def-wrapper $interval_mult interval-mult-tight)
(def-wrapper $interval_div interval-div-tight)
(def-wrapper $interval_hull interval-hull)
(def-wrapper $interval_intersect interval-intersect)
(def-wrapper-unary $interval_sqr interval-sqr-tight)
(def-wrapper-unary $interval_recip interval-recip-tight)