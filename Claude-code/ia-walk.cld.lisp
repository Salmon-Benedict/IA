#|
ia-walk.cld.lisp: prototype 3, a way of joining IA to Maxima, loaded when
asked for.

Suggested by Barton Willis (email of 2026-12-30, item (i)): instead of
changing Maxima's simplifier, a stand-alone function does the interval
arithmetic, simp_intervals(expr).  The same idea is R. Fateman's IEVAL
(maxima-discuss, December 2007), and the hidden tag is Barton Willis's
(maxima-discuss, June 2009).  The code here is IA's own.

How it works:

- Maxima's own + * ^ and functions are left in place: IA puts no simplifier
  of its own on them, and does not replace Maxima's ":" or its top-level
  step.  An interval is to Maxima an unknown quantity, like a variable, so
  ia(1,2) + ia(3,4) stays a sum, and 2*ia(1,2) a product.

- Each interval carries a hidden tag, a symbol made by gensym, as its last
  argument: ia(1,2) is ((%ia simp) 1 2 $com #:IA548) inside, and is shown as
  ia(1,2,com).  Each ia() makes a new tag, so two intervals made separately
  are two quantities, and ia(1,2) - ia(1,2) stays as it is.  An assignment
  keeps the tag: after a: ia(1,2), each a is the same quantity, so Maxima's
  own simplifier makes a - a into 0 and a*a into a^2.

- simp_intervals(expr) does the interval arithmetic: it simplifies EXPR once
  more with IA's simplifiers on (the old way's + * ^, and IA's sin, exp, ...),
  then puts Maxima's own back.  Where an operation's arguments are numbers
  and intervals it is done by IA (IEEE 1788, tight, decorated); anything
  with a symbol in it stays.  Each result is a new interval, with a new tag.

Two pre-steps, where Maxima's own rule would act on an interval before
simp_intervals can (below): on ^ (ia-expt-zero), an empty base with a 0
exponent stays empty, since Maxima makes any x^0 into 1; on atan2
(ia-atan2-hold), atan2 of numbers and intervals is held for simp_intervals,
since Maxima's own decides by signs.

Why it is sound: an interval stands for one unknown real number in it.  What
Maxima does to an expression holds for every real number, so it holds for
that one; simp_intervals then encloses the expression's value (inclusion
monotonicity).  So x*(1-x) with x = ia(0,1) is enclosed, if more widely than
its true range, as with any interval arithmetic.

Limits:
- Set equality is interval_equal(x, y): is(x = y) is false for two intervals
  made separately, since their tags differ.
- Writing an expression out (string, save) and reading it back gives each
  interval a new tag, so x - x then no longer cancels.
- Lists as intervals ([1,2] + [3,4]) and named ranges are the old way's and
  prototype 2's: Maxima adds the lists as lists before simp_intervals sees
  them.  setrange(x, 1, 2) is here the assignment x: ia(1,2).

Loaded by intervalA-ops.cld.lisp (through IAstart.cld.lisp) when
cl-user::*ia-way* is :prototype-3:
    :lisp (defparameter cl-user::*ia-way* :prototype-3)
    load("IAstart.cld.lisp")$

Not the default: Maxima's own simplifier sees an interval before
simp_intervals does, and some of its rules are not IEEE 1788's (signum,
max and min lose decorations; ceiling(ia(minf,inf)) runs Maxima's
limit code out of stack).

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; The old way's simplifiers for + * ^ (ia-plus, ia-times, ia-expt-2) are
;;; the ones simp_intervals uses; loading it also undoes prototype 2's
;;; registration with Maxima, if that was in use.
(setf *ia-deferred* nil)
(load (merge-pathnames "old-way.cld.lisp" *load-truename*))

(defun ia-reciprocal-p (f)
  "Is the factor F an interval to the power -1, as Maxima writes x/y?"
  (and (consp f) (consp (car f)) (eq (caar f) 'mexpt)
       (eql (third f) -1) (numeric-ends-p (second f))))

(defun ia-unsimp (e)
  "E with Maxima's simp flags dropped, so that simplifying it again does every
step afresh: intervals (with their tags), numbers, bigfloats, CRE forms and
subscripted names are left as they are.  Maxima writes x/y as x*y^-1; when y
is an interval it is made a division again, so that IA divides in one
rounding (as typed x/y is in the old way), not a reciprocal and a product."
  (cond ((atom e) e)
        ((not (consp (car e))) e)
        ((ia-form-p e) e)
        ((member (caar e) '(rat bigfloat mrat)) e)
        ((member 'array (cdar e)) e)
        ((and (eq (caar e) 'mtimes) (= 1 (count-if #'ia-reciprocal-p (cdr e))))
         (let* ((r (find-if #'ia-reciprocal-p (cdr e)))
                (rest (mapcar #'ia-unsimp (remove r (cdr e) :count 1))))
           (list '(mquotient)
                 (if (rest rest) (cons '(mtimes) rest) (first rest))
                 (second r))))
        (t (cons (remove 'simp (car e)) (mapcar #'ia-unsimp (cdr e))))))

(defun $simp_intervals (e)
  "simp_intervals(expr): the interval arithmetic in EXPR done.  Where the
arguments of + * ^ or of a function (sin, exp, ...) are numbers and
intervals, IA computes the result (IEEE 1788, tight; decorated while
ia_decorations is true); the rest of EXPR stays.  Maxima's own simplifiers
are back in place afterwards."
  (with-ia-simplifiers
    (simplifya (ia-unsimp e) nil)))

;;; The one pre-step on Maxima's own ^.  Maxima's simpexpt makes any x^0
;;; into 1 as soon as it is simplified, before simp_intervals is even called,
;;; so neither simp_intervals nor a step inside it can see that the base was
;;; the empty interval (IEEE 1788: pown(empty, 0) is empty).  This check
;;; comes first: an empty (or NaI) base with a 0 exponent stays as it is; an
;;; interval to the power 0 is IA's pown, which keeps the decoration
;;; (pown(ia(minf,15,dac), 0) is ia(1,1,dac); a com result is the number 1).
;;; Everything else goes straight on to Maxima's own simpexpt.
(defun ia-expt-zero (x w z)
  "Maxima's simplifier for ^ in prototype 3: x^0 for an interval x by IEEE
1788, anything else by Maxima's own simpexpt."
  (let* ((args (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
         (base (first args))
         (pot (second args)))
    (cond ((and (zerop1 pot) (or (empty-form-p base) (nai-form-p base)))
           base)
          ((and (eql pot 0) (numeric-ends-p base))
           (ia-expt (list '(mexpt) base 0) w t))
          (t (simpexpt (cons (car x) args) w t)))))

;;; The pre-step on atan2.  Maxima's own atan2 decides by the signs of its
;;; arguments (IA gives Maxima an interval's sign), before simp_intervals is
;;; called: atan2(ia(0,0), ia(0,0)) is an error (IEEE 1788: empty), others
;;; become %pi, %pi/2 or atan(y/x) (rounded twice), and a decoration is lost
;;; where an interval holds 0.  So atan2 of numbers and intervals, at least
;;; one an interval, is held as it is, for simp_intervals to do in one step
;;; (IA's interval-atan2).  When y is x, or -x, Maxima's own rule is kept:
;;; it knows they are one quantity (atan2(x,x) is %pi/4 for x > 0), which
;;; IA's atan2 of two intervals cannot know.
(defun ia-atan2-hold (x w z)
  "Maxima's simplifier for atan2 in prototype 3: held for simp_intervals when
its arguments are numbers and intervals, else Maxima's own."
  (let* ((args (mapcar #'as-interval
                       (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
         (y (first args)) (xx (second args)))
    (if (and (= (length args) 2)
             (every #'usable-operand-p args)
             (some #'numeric-interval-p args)
             (not (alike1 y xx))
             (not (alike1 y (neg xx))))
        (list '(%atan2 simp) y xx)
        (funcall (get '%atan2 'ia-original-operators) (cons (car x) args) w t))))

(setf *ia-deferred-off* (list (cons '%atan2 'ia-atan2-hold)))

;;; In prototype 3, "Maxima's own" simplifier for ^ (what ia-switch puts back,
;;; and what simp_intervals puts back when it is done) is ia-expt-zero.
;;; Loading the old way or prototype 2 again puts simpexpt back.
(setf *ia-way-hooks*
      (mapcar (lambda (h) (if (eq (first h) 'mexpt) (list 'mexpt (second h) 'ia-expt-zero) h))
              *ia-way-hooks*))

(setf *ia-deferred* t
      $ia_way '$prototype_3)
(ia-switch $ia_ops)        ; Maxima's own simplifiers and top-level step,
                           ; with the pre-step on ^
