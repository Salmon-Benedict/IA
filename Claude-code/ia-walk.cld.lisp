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

Pre-steps, where Maxima's own rule would act on an interval before
simp_intervals can, are in prototype3-presteps.cld.lisp (loaded below): on
^, an empty base with a 0 exponent stays empty, since Maxima makes any x^0
into 1; on atan2, atan2 of numbers and intervals is held for simp_intervals,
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

;;; The pre-steps: small simplifiers that come before Maxima's own, where
;;; Maxima's rule would act on an interval before simp_intervals can (x^0,
;;; atan2).  They are in their own file, with what each does and why.
(load (merge-pathnames "prototype3-presteps.cld.lisp" *load-truename*))

(setf *ia-deferred* t
      $ia_way '$prototype_3)
(ia-switch $ia_ops)        ; Maxima's own simplifiers and top-level step,
                           ; with the pre-steps
