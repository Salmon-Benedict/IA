#|
prototype3-presteps.cld.lisp: prototype 3's pre-steps.  Loaded by
ia-walk.cld.lisp (prototype 3); not meant to be loaded alone.

What a pre-step is.  In prototype 3, Maxima's own simplifier is left in
place, and simp_intervals(expr) does the interval arithmetic afterwards.
But Maxima simplifies an expression as soon as it is typed or evaluated,
which is before simp_intervals is even called (a function's arguments are
simplified first).  For most operations that does no harm: Maxima treats an
interval as one unknown real number, and what it does holds for every real
number.  For a few, though, Maxima's own rule gives an answer IEEE 1788 does
not: it uses a rule that fails for the empty interval (x^0 = 1), or decides
by an interval's sign (IA gives Maxima the sign of an interval, for is() and
the like) and so throws away what simp_intervals would need (atan2).
Once Maxima has done that, simp_intervals cannot undo it: it sees only the
answer.

So a pre-step is a small simplifier that comes before Maxima's own, on one
operator: it catches the cases Maxima would get wrong for intervals, and
hands everything else straight on to Maxima's own simplifier, unchanged.
Each pre-step either does the 1788 operation itself, or holds the expression
as typed, so that simp_intervals does it later.

How they are put in place.  ia-switch (intervalA-ops.cld.lisp) puts IA's
simplifiers on Maxima's operators, or takes them off; with-ia-simplifiers
puts them on while simp_intervals works.  In prototype 3, "off" means the
pre-step, not Maxima's own simplifier:
- for a function (atan2): the pair (op . pre-step) in *ia-deferred-off*;
- for ^: the pre-step in place of simpexpt in the old way's hook list,
  *ia-way-hooks* (prototype 3 uses the old way's + * ^ while simp_intervals
  works).
Loading the old way or prototype 2 again puts Maxima's own back, since
*ia-deferred* is then false.

To add a pre-step for another function (say max): write it as below, a
function of (x w z) like any Maxima simplifier, ending in Maxima's own
simplifier, (get 'op 'ia-original-operators); add (op . its-name) to
*ia-deferred-off* at the end of this file; add tests to
tests/rtest_ia_p3.mac.

The pre-steps so far:
  ia-expt-zero    ^      x^0 for an interval x by 1788 (empty stays empty)
  ia-atan2-hold   atan2  atan2 of numbers and intervals held for
                         simp_intervals

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; ------------------------------------------------------------------
;;; ^ : ia-expt-zero
;;;
;;; Maxima's simpexpt makes any x^0 into 1 as soon as it is simplified (its
;;; "retno" branch), so ia(empty)^0 became 1, and e^0 with e: ia(empty) too.
;;; IEEE 1788: pown(empty, 0) is empty.  This check comes first:
;;; - an empty (or NaI) base with a 0 exponent stays as it is;
;;; - an interval to the power 0 is IA's pown (ia-expt), which keeps the
;;;   decoration: ia(minf,15,dac)^0 is ia(1,1,dac), and a com result is the
;;;   number 1, as any com point is;
;;; - everything else goes straight on to Maxima's own simpexpt.
;;; ------------------------------------------------------------------

(defun ia-expt-zero (x w z)
  "Maxima's simplifier for ^ in prototype 3: x^0 for an interval x by IEEE
1788, anything else by Maxima's own simpexpt."
  (let* ((args (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
         (base (first args))
         (pot (second args)))
    (cond ((and (zerop1 pot) (or (empty-form-p base) (nai-form-p base)))
           base)                                   ; {empty}^0 = {empty}
          ((and (eql pot 0) (numeric-ends-p base))
           (ia-expt (list '(mexpt) base 0) w t))   ; pown(x, 0), decorated
          (t (simpexpt (cons (car x) args) w t)))))  ; Maxima's own

;;; ------------------------------------------------------------------
;;; atan2 : ia-atan2-hold
;;;
;;; Maxima's own atan2 (trigi.lisp) decides by the signs of its arguments:
;;; atan2(0,0) is an error, y = 0 gives %pi or 0, x = 0 gives %pi/2 or
;;; -%pi/2, and x > 0 gives atan(y/x).  On intervals that gave an error for
;;; atan2(ia(0,0), ia(0,0)) (IEEE 1788: empty), the symbols %pi and %pi/2
;;; where 1788 gives intervals, atan(y/x) rounded twice (wider), and lost
;;; decorations where an interval holds 0 (1788: trv, since atan2(0,0) is
;;; undefined).  So:
;;; - atan2 of numbers and intervals, at least one an interval, is held as
;;;   typed; simp_intervals then does it in one step by IA's interval-atan2;
;;; - when y is x, or -x, Maxima's own rule is kept: it knows the two are one
;;;   quantity (atan2(x,x) is %pi/4 for x > 0), which IA's atan2 of two
;;;   intervals cannot know;
;;; - anything with a symbol in it goes to Maxima's own, as before.
;;; ------------------------------------------------------------------

(defun ia-atan2-hold (x w z)
  "Maxima's simplifier for atan2 in prototype 3: held for simp_intervals when
its arguments are numbers and intervals, else Maxima's own."
  (let* ((args (mapcar #'as-interval
                       (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
         (y (first args)) (xx (second args)))
    (if (and (= (length args) 2)
             (every #'usable-operand-p args)       ; numbers, intervals, %pi, %e
             (some #'numeric-interval-p args)      ; at least one interval
             (not (alike1 y xx))                   ; not atan2(x, x)
             (not (alike1 y (neg xx))))            ; not atan2(-x, x)
        (list '(%atan2 simp) y xx)                 ; held for simp_intervals
        (funcall (get '%atan2 'ia-original-operators) (cons (car x) args) w t))))

;;; ------------------------------------------------------------------
;;; Putting the pre-steps in place (see "How they are put in place" above).
;;; ------------------------------------------------------------------

;;; The functions' pre-steps, used by ia-switch while IA's simplifiers are off.
(setf *ia-deferred-off* (list (cons '%atan2 'ia-atan2-hold)))

;;; ^ : in the old way's hook list, which prototype 3 uses, the "off"
;;; simplifier for mexpt is the pre-step, not simpexpt.
(setf *ia-way-hooks*
      (mapcar (lambda (h)
                (if (eq (first h) 'mexpt) (list 'mexpt (second h) 'ia-expt-zero) h))
              *ia-way-hooks*))
