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
- for a function (atan2, ...): the pair (op . pre-step) in
  *ia-deferred-off*;
- for + * ^: the pre-step in place of simplus, simptimes and simpexpt in
  the old way's hook list, *ia-way-hooks* (prototype 3 uses the old way's
  + * ^ while simp_intervals works).
Loading the old way or prototype 2 again puts Maxima's own back, since
*ia-deferred* is then false.

There are two kinds:

- Empty absorbs (on + * ^).  Maxima uses rules that hold for every real
  number: 0*x = 0, x - x = 0, x/x = 1, x^0 = 1.  An interval stands for one
  unknown real number in it, so for an interval they are safe, except for
  the empty interval, which holds no number: IEEE 1788 says that any
  operation with an empty operand is empty (and with NaI, NaI).  So these
  pre-steps give the empty interval (or NaI) as soon as one is among the
  arguments, before Maxima's rule can run.  They are the only things
  prototype 3 puts in front of Maxima's + and *: a check of the arguments,
  then Maxima's own simplus or simptimes, unchanged.

- Hold (on functions that Maxima decides by sign: atan2, max, min, floor,
  ceiling, signum).  Maxima's own simplifier uses the sign IA gives it for
  an interval, so it answers before simp_intervals can, losing decorations
  (signum(ia(-5,-2,trv)) was -1, a com point), and for ia(minf,inf) its
  sign code calls limit, which ran out of stack (ceiling, floor, max, min).
  So a function of numbers and intervals, at least one an interval, is held
  as typed, and simp_intervals does it by IEEE 1788 in one step.  Anything
  with a symbol in it goes to Maxima's own, as before.

To add a hold for another function: one line with def-ia-hold below, then
add the function to *ia-deferred-off* at the end, and tests to
tests/rtest_ia_p3.mac.

The pre-steps:
  ia-plus-empty    +       empty (or NaI) among the terms: the sum is it
  ia-times-empty   *       empty (or NaI) among the factors: the product is it
  ia-expt-zero     ^       empty (or NaI) base or exponent: the power is it;
                           x^0 for an interval x by 1788 pown
  ia-atan2-hold    atan2   held (but atan2(x,x) and atan2(-x,x) are
                           Maxima's exact rule)
  ia-max-hold      max     held
  ia-min-hold      min     held
  ia-floor-hold    floor   held
  ia-ceiling-hold  ceiling held
  ia-signum-hold   signum  held

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(defun ia-simplified-args (x z)
  "The arguments of X, simplified (Z true: they already are).  A pre-step
that hands on to Maxima's own simplifier passes it these with Z as it came:
Maxima's own then does its own step on the arguments, as it would have
(simpexpt applies ratsimpexpons to the exponent there), which is quick,
since they are already simplified."
  (if z (cdr x) (mapcar (lambda (a) (simplifya a nil)) (cdr x))))

(defun ia-absorbing-p (a)
  "Is A the empty interval (ia(empty), or emptyset while
interval_empty_form is emptyset) or NaI?"
  (or (empty-form-p a) (empty-symbol-p a) (nai-form-p a)))

(defun ia-absorbing (args)
  "What an operation on ARGS is when one of them is empty or NaI (IEEE 1788):
NaI if any is NaI, else the first empty one; nil if none is."
  (or (find-if #'nai-form-p args)
      (find-if #'ia-absorbing-p args)))

;;; ------------------------------------------------------------------
;;; Empty absorbs: + and *
;;;
;;; e: ia(empty) gave 0*e = 0, e - e = 0 and e/e = 1, from Maxima's rules
;;; for real numbers (e - e is e + (-1)*e, and e/e is e*e^-1).  With these,
;;; (-1)*e is e, e + e is e, e^-1 is e (below, on ^), and e*e is e: the
;;; empty interval, as IEEE 1788 says.  So is x + e and x*e for a symbol x:
;;; there is no value of x + e, whatever x is.
;;; ------------------------------------------------------------------

(defun ia-plus-empty (x w z)
  "Maxima's simplifier for + in prototype 3: the empty interval (or NaI) if
it is among the terms, else Maxima's own simplus."
  (let ((args (ia-simplified-args x z)))
    (or (ia-absorbing args)
        (simplus (cons (car x) args) w z))))

(defun ia-times-empty (x w z)
  "Maxima's simplifier for * in prototype 3: the empty interval (or NaI) if
it is among the factors, else Maxima's own simptimes."
  (let ((args (ia-simplified-args x z)))
    (or (ia-absorbing args)
        (simptimes (cons (car x) args) w z))))

;;; ------------------------------------------------------------------
;;; ^ : ia-expt-zero
;;;
;;; Maxima's simpexpt makes any x^0 into 1 as soon as it is simplified (its
;;; "retno" branch), so ia(empty)^0 became 1, and e^0 with e: ia(empty) too.
;;; IEEE 1788: pown(empty, 0) is empty.  This check comes first:
;;; - an empty (or NaI) base or exponent: the power is it, whatever the
;;;   other is (pown and pow of empty are empty);
;;; - an interval to the power 0 is IA's pown (ia-expt), which keeps the
;;;   decoration: ia(minf,15,dac)^0 is ia(1,1,dac), and a com result is the
;;;   number 1, as any com point is;
;;; - everything else goes straight on to Maxima's own simpexpt.
;;; ------------------------------------------------------------------

(defun ia-expt-zero (x w z)
  "Maxima's simplifier for ^ in prototype 3: empty (or NaI) absorbs, x^0 for
an interval x by IEEE 1788, anything else by Maxima's own simpexpt."
  (let* ((args (ia-simplified-args x z))
         (base (first args))
         (pot (second args)))
    (cond ((ia-absorbing args))                      ; {empty}^n = {empty}
          ((and (eql pot 0) (numeric-ends-p base))
           (ia-expt (list '(mexpt) base 0) w t))     ; pown(x, 0), decorated
          (t (simpexpt (cons (car x) args) w z)))))  ; Maxima's own

;;; ------------------------------------------------------------------
;;; Holds: atan2, max, min, floor, ceiling, signum
;;;
;;; Maxima's own simplifiers for these decide by the signs of their
;;; arguments (IA gives Maxima the sign of an interval):
;;; - atan2 (trigi.lisp): atan2(0,0) is an error, y = 0 gives %pi or 0,
;;;   x = 0 gives %pi/2 or -%pi/2, x > 0 gives atan(y/x).  On intervals:
;;;   an error for atan2(ia(0,0), ia(0,0)) (IEEE 1788: empty), the symbols
;;;   %pi and %pi/2 where 1788 gives intervals, atan(y/x) rounded twice,
;;;   and decorations lost where an interval holds 0;
;;; - max and min keep the argument that is surely larger (smaller), and
;;;   signum gives -1, 0 or 1 from the sign: the value is right, but the
;;;   decoration is lost (max(ia(-7,-5,trv), ia(2,4,def)) was ia(2,4,def);
;;;   1788: trv, the weakest);
;;; - for ia(minf,inf), the sign code of ceiling, floor, max and min calls
;;;   limit (anything with inf in it goes there), which ran out of stack.
;;; Held, these go to simp_intervals, which does them by IEEE 1788 (IA's
;;; interval-atan2, interval-max, ...).
;;; ------------------------------------------------------------------

(defmacro def-ia-hold (name op &optional also)
  "Define NAME, the pre-step on the Maxima function OP: OP of numbers and
intervals, at least one an interval, is held as typed for simp_intervals;
anything else goes to Maxima's own simplifier.  ALSO, if given, is a further
test on the arguments (a function of the list of them) for holding."
  `(defun ,name (x w z)
     ,(format nil "Maxima's simplifier for ~(~a~) in prototype 3: held for ~
simp_intervals when its arguments are numbers and intervals, else Maxima's own."
              (string-left-trim "$%" (symbol-name op)))
     (let ((args (mapcar #'as-interval (ia-simplified-args x z))))
       (if (and args
                (every #'usable-operand-p args)      ; numbers, intervals, %pi, %e
                (some #'numeric-interval-p args)     ; at least one interval
                ,@(and also `((funcall ,also args))))
           (cons (list (caar x) 'simp) args)         ; held for simp_intervals
           (funcall (get ',op 'ia-original-operators) (cons (car x) args) w z)))))

;;; atan2: when y is x, or -x, Maxima's own rule is kept: it knows the two are
;;; one quantity (atan2(x,x) is %pi/4 for x > 0), which IA's atan2 of two
;;; intervals cannot know.
(def-ia-hold ia-atan2-hold %atan2
  (lambda (args)
    (and (= (length args) 2)
         (not (alike1 (first args) (second args)))           ; not atan2(x, x)
         (not (alike1 (first args) (neg (second args)))))))  ; not atan2(-x, x)

(def-ia-hold ia-max-hold $max)
(def-ia-hold ia-min-hold $min)
(def-ia-hold ia-floor-hold $floor)
(def-ia-hold ia-ceiling-hold $ceiling)
(def-ia-hold ia-signum-hold %signum)

;;; ------------------------------------------------------------------
;;; Putting the pre-steps in place (see "How they are put in place" above).
;;; ------------------------------------------------------------------

;;; The functions' pre-steps, used by ia-switch while IA's simplifiers are off.
(setf *ia-deferred-off* '((%atan2 . ia-atan2-hold)
                          ($max . ia-max-hold)
                          ($min . ia-min-hold)
                          ($floor . ia-floor-hold)
                          ($ceiling . ia-ceiling-hold)
                          (%signum . ia-signum-hold)))

;;; + * ^ : in the old way's hook list, which prototype 3 uses, the "off"
;;; simplifier for each is its pre-step, not Maxima's simplus, simptimes or
;;; simpexpt.
(setf *ia-way-hooks*
      (mapcar (lambda (h)
                (let ((pre (cdr (assoc (first h) '((mplus . ia-plus-empty)
                                                   (mtimes . ia-times-empty)
                                                   (mexpt . ia-expt-zero))))))
                  (if pre (list (first h) (second h) pre) h)))
              *ia-way-hooks*))
