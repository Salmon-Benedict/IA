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

(defvar *ia-deferred* nil
  "True in prototype 3 (ia-walk.cld.lisp): IA leaves + * ^ and the functions
to Maxima, and does the interval arithmetic only in simp_intervals.  Each
interval then carries a hidden tag, so that x - x is 0 for one interval x
but two intervals made separately do not cancel.")

(defun ia-tagged (form)
  "The interval FORM with a new hidden tag at its end while prototype 3 is in
use; otherwise FORM as it is.  A tag is a symbol made by gensym and marked
with the property ia-tag (Maxima makes symbols by gensym too, as limit does
for inf)."
  (if *ia-deferred*
      (let ((g (gensym "IA")))
        (setf (get g 'ia-tag) t)
        (append form (list g)))
      form))

(defun empty-max ()
  "The Maxima expression for the empty interval, per $interval_empty_form."
  (cond ((eq $interval_empty_form '$emptyset) '$emptyset)
        ((null $interval_empty_form) nil)      ; Maxima false is Lisp nil
        (t (ia-tagged (list '(%ia simp) '$empty)))))  ; default, and any bad value

;;; ------------------------------------------------------------------
;;; Decorations (IEEE 1788 section 8).  While ia_decorations is true (the
;;; default), a Maxima interval is a decorated interval: ia(lo, hi, dec), dec
;;; one of com, dac, def, trv.  ia(empty) is the empty interval, whose
;;; decoration is always trv, and ia(nai) is NaI, Not an Interval (decoration
;;; ill).  Each operation calls the library's decorated version (d-interval-add
;;; and the rest, in intervalsC.cld.lisp), so the result's decoration is the
;;; weakest of its inputs' and the operation's own.  A number counts as a com
;;; point, and an interval made while the switch was off (no decoration) as
;;; com, or dac if unbounded (1788 newDec).
;;;
;;; While ia_decorations is false, intervals are bare: ia(lo, hi), and an
;;; interval that cannot exist is ia(empty) with a message.  A decoration on
;;; an interval is then ignored, and NaI counts as the empty interval.
;;; ------------------------------------------------------------------

(defvar $ia_decorations t
  "If true, intervals carry IEEE 1788 decorations: ia(1,2,com).")

;;; The switch ia_hw_rounding (false by default; SBCL only).  While true,
;;; + - * / and sqrt of intervals with finite double ends use the hardware's
;;; directed rounding (intervalsC.cld.lisp, ia-hw-rounding): the same answers,
;;; faster.  Setting it true first checks the hardware against the exact way,
;;; and it stays false if they differ or the Lisp is not SBCL.

(defvar $ia_hw_rounding nil
  "If true, + - * / and sqrt of intervals with double ends use the hardware's
directed rounding.  The answers are the same as when false.")

(defun ia-hw-rounding-assign (var val)
  "The assign function of ia_hw_rounding: VAL must be true or false."
  (unless (member val '(t nil))
    (merror "~M must be true or false; found ~M" var val))
  (unless (eq val (ia-hw-rounding val))
    (merror "~M stays false (see the message above)." var)))

(setf (get '$ia_hw_rounding 'assign) 'ia-hw-rounding-assign)

(defparameter *max-decorations* '(($com . com) ($dac . dac) ($def . def) ($trv . trv))
  "The decorations an interval can show, as (Maxima symbol . library symbol).
ill is not among them: an interval decorated ill is NaI, ia(nai).")

(defun ia-form-p (x)
  "Is X an interval form, %ia or $ia, with any arguments?"
  (and (consp x) (consp (car x)) (member (caar x) '(%ia $ia)) t))

(defun ia-tag-p (x)
  "Is X the hidden tag of an interval (prototype 3, ia-walk.cld.lisp): a
symbol made by ia-tagged?"
  (and x (symbolp x) (get x 'ia-tag) t))

(defun ia-args (x)
  "The arguments of the interval form X, without its hidden tag, if any:
(a b), (a b dec), ($empty) or ($nai)."
  (let ((args (cdr x)))
    (if (and args (ia-tag-p (car (last args)))) (butlast args) args)))

(defun ia-tag (x)
  "The hidden tag of the interval form X, or nil if it has none."
  (let ((e (car (last x)))) (and (ia-tag-p e) e)))

(defun nai-form-p (x)
  "Is X the interval form ia(nai)?"
  (and (ia-form-p x) (equal (ia-args x) '($nai))))

(defun empty-form-p (x)
  "Is X the interval form ia(empty)?"
  (and (ia-form-p x) (equal (ia-args x) '($empty))))

(defun decorated-form-p (x)
  "Is X an interval form ia(a, b, dec) with one of the four decorations?"
  (and (ia-form-p x) (= (length (ia-args x)) 3)
       (assoc (fourth x) *max-decorations*) t))

(defun interval-ends (x)
  "The ends (a b) of the interval form ia(a, b) or ia(a, b, dec); for any
other form, its arguments as they are (without a hidden tag)."
  (if (decorated-form-p x) (list (second x) (third x)) (ia-args x)))

(defun form-dec (x)
  "The library decoration written on the interval form X: com, dac, def or
trv for ia(a, b, dec), ill for ia(nai), trv for ia(empty); nil for a bare
ia(a, b)."
  (cond ((nai-form-p x) 'ill)
        ((empty-form-p x) 'trv)
        ((decorated-form-p x) (cdr (assoc (fourth x) *max-decorations*)))))

(defun dec-to-max (dec)
  "The library decoration DEC as the Maxima symbol shown in ia(a, b, dec)."
  (car (rassoc dec *max-decorations*)))

(defun d-fn (fn)
  "The library's decorated version of FN: d-interval-add for interval-add-tight,
d-interval-sin for interval-sin, and so on."
  (let* ((name (symbol-name fn))
         (base (if (and (> (length name) 6)
                        (string= "-TIGHT" name :start2 (- (length name) 6)))
                   (subseq name 0 (- (length name) 6))
                   name))
         (d (find-symbol (concatenate 'string "D-" base) :maxima)))
    (if (and d (fboundp d))
        d
        (error "IA: no decorated version of ~a" fn))))

(defun ia-call (fn &rest args)
  "Call the library operation FN.  ARGS are operands as ia-operand gives them,
then any other arguments (such as the n of pown).  While ia_decorations is
true, FN's decorated version is called and the result is (lo hi dec);
otherwise FN on the ends, and the result is (lo hi), (nil nil) if empty."
  (if $ia_decorations
      (apply (d-fn fn) args)
      (let ((k (or (position-if-not #'listp args) (length args))))
        (or (apply fn (append (loop for a in (subseq args 0 k)
                                    append (list (first a) (second a)))
                              (nthcdr k args)))
            (list nil nil)))))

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
reversed interval) is recorded and handled as ia_exceptions says
(ia-exception)."
  `(let ((*bigfloat-ends* nil))
     (handler-bind ((interval-exception #'ia-exception))
       ,@body)))

;;; Exceptions (IEEE 1788 section 12.12) in Maxima.  The library signals an
;;; exception and goes on with the operation's result (empty or NaI, say).
;;; Each one signalled inside an operation is recorded, as IEEE 754 records
;;; its flags, and then shown as ia_exceptions says:
;;;   message  (the default) print "interval: <name> in <operation>: ..." and
;;;            go on with the result
;;;   silent   go on with the result, printing nothing
;;;   stop     stop with a Maxima error (errcatch catches it); not "error",
;;;            which is a Maxima variable (the last error message)
;;; interval_exceptions() gives the names recorded, in the order first met,
;;; such as [UndefinedOperation]; interval_clear_exceptions() forgets them.
(defvar $ia_exceptions '$message
  "How IA shows an IEEE 1788 exception: message, silent or stop.")

(defvar *ia-exceptions-raised* nil
  "The 1788 names (Maxima symbols, such as $UndefinedOperation) of the
exceptions met since interval_clear_exceptions(), in the order first met.")

(defvar *ia-last-exception* nil
  "The last exception condition handled, so that one signalled through
nested operations is recorded and shown once.")

(defun ia-exception (c)
  "Record the interval exception C and show it as ia_exceptions says."
  (unless (eq c *ia-last-exception*)
    (setf *ia-last-exception* c)
    (let ((name (intern (concatenate 'string "$" (exception-name c)) :maxima)))
      (unless (member name *ia-exceptions-raised*)
        (setf *ia-exceptions-raised* (append *ia-exceptions-raised* (list name)))))
    (case $ia_exceptions
      ($silent nil)
      ($stop (merror "interval: ~M" (princ-to-string c)))
      (t (mtell "interval: ~a~%" c)))))

(defun $interval_exceptions ()
  "The 1788 exceptions met since interval_clear_exceptions(), as a list."
  (cons '(mlist simp) (copy-list *ia-exceptions-raised*)))

(defun $interval_clear_exceptions ()
  "Forget the exceptions recorded; interval_exceptions() is then []."
  (setf *ia-exceptions-raised* nil)
  '$done)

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
  "Error unless X is ia(a,b) (or ia(a,b,dec)) or [a,b] with numeric ends,
or empty, or NaI."
  (unless (or (eq x '$emptyset)
              (and (consp x) (consp (car x)) (member (caar x) '(%ia $ia mlist))
                   (or (empty-form-p x)
                       (nai-form-p x)
                       (let ((e (if (ia-form-p x) (interval-ends x) (cdr x))))
                         (and (= (length e) 2)
                              (every #'end-number-p e))))))
    (merror "~M: expected an interval whose ends are real numbers, inf or minf; found ~M"
            name x)))

(defun wrapper-operand (x)
  "The argument X of a wrapper (an interval, [a,b], emptyset) as an operand
for ia-call."
  (ia-operand (cond ((eq x '$emptyset) (list '(%ia simp) '$empty))
                    ((eq (caar x) 'mlist) (cons '(%ia simp) (cdr x)))
                    (t x))))

(defmacro def-wrapper (name fn)
  "Define the Maxima function NAME of two intervals, interval_add and the like:
it checks both arguments, calls the library function FN on them (decorated
while ia_decorations is true), and returns the interval."
  `(defun ,name (x y)
     (check-ends ',name x)
     (check-ends ',name y)
     (with-bigfloat-ends
       (let ((r (ia-call ',fn (wrapper-operand x) (wrapper-operand y))))
         (make-interval (first r) (second r) (third r))))))

(defmacro def-wrapper-unary (name fn)
  "Define the Maxima function NAME of one interval, interval_sqr and the like:
it checks the argument, calls the library function FN on it, and returns the
interval."
  `(defun ,name (x)
     (check-ends ',name x)
     (with-bigfloat-ends
       (let ((r (ia-call ',fn (wrapper-operand x))))
         (make-interval (first r) (second r) (third r))))))

;; The arithmetic uses the tight (IEEE 1788) versions in intervalsC.cld.lisp.
(def-wrapper $interval_add interval-add-tight)
(def-wrapper $interval_sub interval-sub-tight)
(def-wrapper $interval_mult interval-mult-tight)
(def-wrapper $interval_div interval-div-tight)
(def-wrapper $interval_hull interval-hull)
(def-wrapper $interval_intersect interval-intersect)
(def-wrapper-unary $interval_sqr interval-sqr-tight)
(def-wrapper-unary $interval_recip interval-recip-tight)