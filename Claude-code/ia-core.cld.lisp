#|
ia-core.cld.lisp: OPTIONAL.  Prototype 2 of the change to Maxima's core that
R. Fateman suggested (email of 2026-12-27): IA on a Maxima with a
"number-like" hook.  Not loaded by IAstart.cld.lisp.

Prototype 1, maxima-core-intervals.cld.lisp, added intervals to Maxima's
mnump, so that every use of mnump saw them; ia(1,2)^2 then gave 1/4.  Here
mnump is unchanged.  Instead a proposed change to Maxima's src/mutils.lisp
and src/simp.lisp (not part of any Maxima release) lets a package register an
operator whose forms Maxima's own simplifier then adds, multiplies and raises
to powers as it does numbers:

    (register-number-like '%ia :add f :times g :expt h)

That change exists as a patch to Maxima's source (about 150 lines, with
tests), which is to be proposed to the Maxima project on its mailing list;
it is not published here.  A link will be added once it is posted.

This file registers IA's intervals, ((%ia simp) lo hi), and turns off IA's
own versions of + * ^ (ia-plus, ia-times, ia-expt-2), so that Maxima's
simplus, simptimes and simpexpt do the work and call IA only for the
arithmetic.  The rest of IA (named ranges, sin, cos, ..., the checks in
ia(a, b)) is unchanged.

Use, from the IA folder, in a Maxima built with the hook:

    load("IAstart.cld.lisp")$
    load("Claude-code/ia-core.cld.lisp")$
    3 + ia(4,5) + 1/2 - 1.0b0 + 6.0;

In a Maxima without the hook it says so and changes nothing.

Tried on 2026-12-28 (Maxima built with the hook, SBCL): ia(1,2)^2 is
ia(1,4), %e^ia(0,1), 2^ia(1,2) and ia(4,9)^(1/2) are right, and 457 of the
482 tests in tests/rtest_ia.mac pass (with this file loaded again after the
test file's kill(all) and reload of IA).  The other 25 are things IA's own
hooks on + and * do and the core route does not: emptyset, %pi joined into
an interval, lists as intervals, and ia(1,1)*x as x.  Also, 0 times the
empty interval is 0 (IEEE 1788 says empty), because Maxima makes 0*x into 0
before it asks the hook; no test covers it.


Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

(defun ia-core-binary (fn identity x y)
  "The library operation FN on X and Y, as a Maxima value: decorated while
ia_decorations is true (ia-call).  Maxima also hands over a sum's or a
product's number part alone, as X + 0 or X * 1 (IDENTITY), so that a point
such as ia(1,1) can become the number 1; a lone interval with float ends,
such as ia(0.1,0.1), is kept, since as the number 0.1 later float arithmetic
would round it (as in the old way)."
  (cond ((and (eql x identity) (float-ends-p y)) y)
        ((and (eql y identity) (float-ends-p x)) x)
        (t (with-bigfloat-ends
             (let ((r (ia-call fn (ia-operand x) (ia-operand y))))
               (result-value (first r) (second r) (third r)))))))

(defun ia-core-add (x y)
  "X + Y, one an interval and the other an interval or a number, for Maxima's
simplifier (the add function registered for %ia)."
  (ia-core-binary 'interval-add-tight 0 x y))
(defun ia-core-times (x y)
  "X * Y, one an interval and the other an interval or a number, for Maxima's
simplifier (the times function registered for %ia)."
  (ia-core-binary 'interval-mult-tight 1 x y))

(defvar *ia-core-in-expt* nil
  "True while IA's power code runs, so that its own fallback to Maxima's
simpexpt is not handed back to IA.")

(defun ia-core-expt (base power)
  "BASE^POWER with an interval base or exponent, by IA's own power code
(ia-expt-2: pown, pow, exp, ...).  NIL inside that code's own fallback to
Maxima, so that Maxima then simplifies the power as usual."
  (unless *ia-core-in-expt*
    (let ((*ia-core-in-expt* t))
      (ia-expt-2 (list '(mexpt) base power) 1 t))))

;;; Called by name: a Maxima without the hook has no register-number-like.
(defun ia-core-register (on)
  (if on
      (funcall 'register-number-like '%ia :add 'ia-core-add
               :times 'ia-core-times :expt 'ia-core-expt
               :joins (mapcar #'car *constant-enclosures*))
      (funcall 'register-number-like '%ia)))

(cond
  ((not (fboundp 'register-number-like))
   (format t "~&ia-core: this Maxima has no number-like hook; nothing changed.~%"))
  (t
   ;; ia_ops switches the registration (*ia-way-switch*); + * ^ keep
   ;; Maxima's own simplifiers, also if the old way was loaded before.
   (setf (get 'mplus 'operators) 'simplus
         (get 'mtimes 'operators) 'simptimes
         (get 'mexpt 'operators) 'simpexpt)
   (setf *ia-way-hooks* nil
         *ia-way-switch* 'ia-core-register
         $ia_way '$prototype_2)
   (ia-switch $ia_ops)
   (format t "~&ia-core: + * ^ of intervals now done by Maxima's simplifier.~%")))
