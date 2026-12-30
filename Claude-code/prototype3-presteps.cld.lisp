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

There are three kinds:

- Empty absorbs (on + * ^).  Maxima uses rules that hold for every real
  number: 0*x = 0, x - x = 0, x/x = 1, x^0 = 1.  An interval stands for one
  unknown real number in it, so for an interval they are safe, except for
  the empty interval, which holds no number: IEEE 1788 says that any
  operation with an empty operand is empty (and with NaI, NaI).  So these
  pre-steps give the empty interval (or NaI) as soon as one is among the
  arguments, before Maxima's rule can run.

- Hold (on functions that Maxima decides by sign: atan2, max, min, floor,
  ceiling, signum).  Maxima's own simplifier uses the sign IA gives it for
  an interval, so it answers before simp_intervals can, losing decorations
  (signum(ia(-5,-2,trv)) was -1, a com point), and for ia(minf,inf) its
  sign code calls limit, which ran out of stack (ceiling, floor, max, min).
  So a function of numbers and intervals, at least one an interval, is held
  as typed, and simp_intervals does it by IEEE 1788 in one step.  Anything
  with a symbol in it goes to Maxima's own, as before.

- Domains (on * ^ log sin cos cosh tanh).  Maxima cancels a function
  against its inverse (sqrt(x)^2 = x, exp(log(x)) = x, sin(asin(x)) = x,
  log(x^2) = 2*log(x)), which holds for complex numbers but drops the part
  of the real line where 1788's sqrt, log, asin, ... are not defined.  So
  where the rewrite would drop a restriction that the interval reaches, the
  expression is held for simp_intervals; where it drops none, Maxima's own
  rewrite stays (exact, and it knows x is one quantity).

Each pre-step checks the arguments of one operator, not the expression
below them, and then hands on to Maxima's own simplifier, unchanged.

To add a hold for another function: one line with def-ia-hold below, then
add the function to *ia-deferred-off* at the end, and tests to
tests/rtest_ia_p3.mac.

The pre-steps:
  ia-plus-empty    +       empty (or NaI) among the terms: the sum is it
  ia-times-empty   *       empty (or NaI) among the factors: the product is it;
                           held where x^a*x^b = x^(a+b) would lose a
                           restriction (sqrt(x)*sqrt(x), x/x)
  ia-expt-zero     ^       empty (or NaI) base or exponent: the power is it;
                           x^0 for an interval x by 1788 pown; held where
                           (x^a)^b = x^(a*b) or exp(log(z)) = z would lose
                           a restriction
  ia-atan2-hold    atan2   held (but atan2(x,x) and atan2(-x,x) are
                           Maxima's exact rule)
  ia-max-hold      max     held
  ia-min-hold      min     held
  ia-floor-hold    floor   held
  ia-ceiling-hold  ceiling held
  ia-signum-hold   signum  held
  ia-log-hold      log     held for log(x^2k) (Maxima: 2k*log(x)), and
                           for log of a product with logexpand all/super
  ia-sin-hold      sin     sin(asin(z)) held when z may leave [-1,1]
  ia-cos-hold      cos     cos(acos(z)) held when z may leave [-1,1]
  ia-cosh-hold     cosh    cosh(acosh(z)) held when z may leave [1,inf)
  ia-tanh-hold     tanh    tanh(atanh(z)) held when z may leave (-1,1)

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(defun ia-simplified-args (x z)
  "The arguments of X, simplified (Z true: they already are).  A pre-step
that hands on to Maxima's own simplifier tells it they are simplified (Z
true), so it does not simplify them again; but the pre-step on ^ passes Z as
it came, since simpexpt does more than simplify in that step (it applies
ratsimpexpons to the exponent)."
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
;;; Domains
;;;
;;; Maxima cancels a function against its inverse: sqrt(x)^2 is x,
;;; sqrt(x)*sqrt(x) is x, exp(log(x)) is x, sin(asin(x)) is x, and with
;;; logexpand (true by default) log(x^2) is 2*log(x).  These hold for complex
;;; numbers, which Maxima works with, but IEEE 1788 is real: sqrt, log, asin
;;; ... are defined only on part of the line, and an interval reaching out of
;;; that part is cut to it (decoration trv).  With x: ia(-1,4), sqrt(x)^2 by
;;; 1788 is ia(0,4,trv); Maxima's x is ia(-1,4,com), which encloses it but
;;; claims com.  log(w^2) with w: ia(-2,-1) was worse: 2*log(w) is empty,
;;; and log of [1,4] is not.  So where a rewrite would drop a restriction
;;; that matters for the interval in it, the expression is held as typed
;;; for simp_intervals, which works from the inside out by IEEE 1788.  Where
;;; it drops none (an interval that is all positive, x*x, x^y*x), Maxima's
;;; own rewrite stays, which knows x is one quantity and is often tighter.
;;;
;;; A restriction is kept as a list of what the real line loses: :neg (the
;;; negative numbers) and :zero.
;;; ------------------------------------------------------------------

(defun ia-inside-p (e)
  "Is there an interval with numeric ends anywhere in E?"
  (cond ((atom e) nil)
        ((not (consp (car e))) nil)
        ((numeric-interval-p e) t)
        ((member (caar e) '(rat bigfloat mrat)) nil)
        (t (some #'ia-inside-p (cdr e)))))

(defun ia-may-be (e)
  "Which of :neg and :zero the values of E may hold, as far as IA can tell:
from the ends for an interval; both for any other expression with an
interval in it; none for an expression with no interval (Maxima's own
rules are left alone there)."
  (cond ((or (empty-form-p e) (nai-form-p e)) nil)
        ((numeric-interval-p e)
         (destructuring-bind (lo hi) (interval-ends e)
           (let ((slo ($sign lo)) (shi ($sign hi)))
             (append (and (eq slo '$neg) (list :neg))
                     (and (member slo '($neg $zero))
                          (member shi '($pos $zero))
                          (list :zero))))))
        ((ia-inside-p e) (list :neg :zero))
        (t nil)))

(defun ia-excludes (p)
  "What x^p leaves out of the real line (IEEE 1788 pown for an integer P,
pow otherwise): nothing for an integer P >= 0; :zero for a negative integer;
:neg for a positive non-integer number; both for a negative one, and for a
symbol, an interval or an expression."
  (cond ((integerp p) (if (minusp p) (list :zero) nil))
        ((mnump p) (if (eq ($sign p) '$pos) (list :neg) (list :neg :zero)))
        (t (list :neg :zero))))

(defun ia-lost-p (before after possible)
  "Does a rewrite lose a restriction: one in BEFORE, not in AFTER, that the
values (POSSIBLE, from ia-may-be) can reach?"
  (set-difference (intersection before possible) after))

(defun ia-power-parts (f)
  "F as base and exponent: x^p is (x p), anything else (f 1)."
  (if (and (consp f) (consp (car f)) (eq (caar f) 'mexpt))
      (values (second f) (third f))
      (values f 1)))

(defun ia-held (x args)
  "X held as typed for simp_intervals, with its arguments ARGS."
  (cons (list (caar x) 'simp) args))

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
        (simplus (cons (car x) args) w t))))

(defun ia-times-loses-domain-p (args)
  "Would Maxima's x^a * x^b = x^(a+b) lose a restriction on an interval x
among the factors ARGS?  sqrt(x)*sqrt(x) = x loses x >= 0, and
x^-1 * x = 1 loses x # 0; x*x = x^2 and x^y * x = x^(y+1) lose none.  The
quick test first: some factor is a power with an exponent that is not an
integer >= 0, of a base with an interval in it."
  (and (some (lambda (f)
               (multiple-value-bind (b p) (ia-power-parts f)
                 (and (ia-excludes p) (ia-inside-p b))))
             args)
       (let ((groups nil))                 ; each (base exponent ...)
         (dolist (f args)
           (multiple-value-bind (b p) (ia-power-parts f)
             (unless (mnump b)
               (let ((g (assoc b groups :test #'alike1)))
                 (if g (push p (cdr g)) (push (list b p) groups))))))
         (some (lambda (g)
                 (let ((possible (and (cddr g) (ia-may-be (first g)))))
                   (and possible
                        (ia-lost-p (reduce #'union (mapcar #'ia-excludes (rest g)))
                                   (ia-excludes (addn (rest g) nil))
                                   possible))))
               groups))))

(defun ia-times-empty (x w z)
  "Maxima's simplifier for * in prototype 3: the empty interval (or NaI) if
it is among the factors; held for simp_intervals if Maxima's combining of
powers would lose a restriction (ia-times-loses-domain-p); else Maxima's own
simptimes."
  (let ((args (ia-simplified-args x z)))
    (or (ia-absorbing args)
        (and (ia-times-loses-domain-p args) (ia-held x args))
        (simptimes (cons (car x) args) w t))))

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
;;; - a power of a power, (x^a)^b, is held when Maxima's x^(a*b) would lose
;;;   a restriction (sqrt(x)^2 = x loses x >= 0), and so is %e^(...log(z)...)
;;;   with z an interval that may be 0 or negative (exp(log(z)) = z loses
;;;   z > 0); see "Domains" above;
;;; - everything else goes straight on to Maxima's own simpexpt.
;;; ------------------------------------------------------------------

(defun ia-expt-loses-domain-p (base pot)
  "Would Maxima's (x^a)^b = x^(a*b) lose a restriction on an interval x, for
BASE x^a and exponent POT b?  Before: x^a restricts x, and b restricts
x^a: a negative b leaves out x^a = 0 (x = 0), and a b that is not an integer
leaves out x^a < 0 (x < 0, unless a is an even integer)."
  (multiple-value-bind (b a) (ia-power-parts base)
    (and (not (eql a 1))
         (let ((possible (ia-may-be b)))
           (and possible
                (ia-lost-p (union (ia-excludes a)
                                  (union (and (member :zero (ia-excludes pot))
                                              (list :zero))
                                         (and (not (integerp pot))
                                              (not (and (integerp a) (evenp a)))
                                              (list :neg))))
                           (ia-excludes (mul a pot))
                           possible))))))

(defun ia-log-of-interval-p (e)
  "Is there a log(z) in E with z an expression with an interval in it whose
values may be 0 or negative (outside log's domain)?"
  (cond ((atom e) nil)
        ((not (consp (car e))) nil)
        ((eq (caar e) '%log) (or (ia-may-be (second e))
                                 (ia-log-of-interval-p (second e))))
        ((numeric-interval-p e) nil)
        ((member (caar e) '(rat bigfloat mrat)) nil)
        (t (some #'ia-log-of-interval-p (cdr e)))))

(defun ia-expt-zero (x w z)
  "Maxima's simplifier for ^ in prototype 3: empty (or NaI) absorbs, x^0 for
an interval x by IEEE 1788, held where Maxima's rewrite would lose a
restriction, anything else by Maxima's own simpexpt."
  (let* ((args (ia-simplified-args x z))
         (base (first args))
         (pot (second args)))
    (cond ((ia-absorbing args))                      ; {empty}^n = {empty}
          ((and (eql pot 0) (numeric-ends-p base))
           (ia-expt (list '(mexpt) base 0) w t))     ; pown(x, 0), decorated
          ((or (ia-expt-loses-domain-p base pot)      ; (x^a)^b
               (and (eq base '$%e) (ia-log-of-interval-p pot)))  ; exp(log(z))
           (ia-held x args))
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
                (some #'numeric-interval-p args)     ; at least one interval (quick)
                (every #'usable-operand-p args)      ; numbers, intervals, %pi, %e
                ,@(and also `((funcall ,also args))))
           (cons (list (caar x) 'simp) args)         ; held for simp_intervals
           (funcall (get ',op 'ia-original-operators) (cons (car x) args) w t)))))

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
;;; Domain holds on functions: log, and f(g(z)) with g the inverse of f
;;;
;;; - log: with logexpand true (the default) Maxima makes log(z^2) into
;;;   2*log(z), which for z: ia(-2,-1) is empty where log of [1,4] is not;
;;;   with logexpand all or super it also makes log(y*z) into
;;;   log(y) + log(z), wrong the same way when y and z are both negative.
;;;   So log of an even power of an interval that may be negative, and (for
;;;   logexpand all or super) log of a product with an interval in it, are
;;;   held.  log(z^3) = 3*log(z), log(sqrt(z)) = log(z)/2 and
;;;   log(1/z) = -log(z) keep the domain, and stay Maxima's.
;;; - sin(asin(z)), cos(acos(z)), cosh(acosh(z)) and tanh(atanh(z)) are z in
;;;   Maxima; held when z may reach out of the inverse's domain ([-1,1] for
;;;   asin and acos, [1,inf) for acosh, (-1,1) for atanh).
;;; ------------------------------------------------------------------

(defun ia-log-hold (x w z)
  "Maxima's simplifier for log in prototype 3: held for simp_intervals where
Maxima's log(z^2) = 2*log(z) (or, for logexpand all or super,
log(y*z) = log(y) + log(z)) would lose part of the domain; else Maxima's
own."
  (let* ((args (ia-simplified-args x z))
         (a (first args)))
    (if (and (= (length args) 1)
             (consp a) (consp (car a))
             (or (and (eq (caar a) 'mexpt)
                      (integerp (third a)) (evenp (third a))
                      (member :neg (ia-may-be (second a))))
                 (and (eq (caar a) 'mtimes)
                      (member $logexpand '($all $super))
                      (some #'ia-inside-p (cdr a)))))
        (ia-held x args)
        (funcall (get '%log 'ia-original-operators) (cons (car x) args) w t))))

(defun ia-may-leave-p (e lo hi open)
  "May the values of E reach out of [LO, HI] (LO or HI nil: no bound; OPEN:
the ends left out too)?  From the ends for an interval; yes for any other
expression with an interval in it."
  (cond ((or (empty-form-p e) (nai-form-p e)) nil)
        ((numeric-interval-p e)
         (destructuring-bind (l h) (interval-ends e)
           (flet ((below (a b) (member ($sign (sub a b))
                                       (if open '($neg $zero) '($neg)))))
             (or (and lo (below l lo))
                 (and hi (below hi h))))))
        (t (ia-inside-p e))))

(defmacro def-ia-inverse-hold (name op inverse lo hi &optional open)
  "Define NAME, the pre-step on OP: OP(INVERSE(z)) is held for simp_intervals
when z may reach out of INVERSE's domain [LO, HI] (OPEN: the ends left
out); anything else goes to Maxima's own simplifier."
  `(defun ,name (x w z)
     ,(format nil "Maxima's simplifier for ~(~a~) in prototype 3: ~(~a~)(~(~a~)(z)) ~
held for simp_intervals when z may reach out of ~(~a~)'s domain, else Maxima's own."
              (string-left-trim "$%" (symbol-name op))
              (string-left-trim "$%" (symbol-name op))
              (string-left-trim "$%" (symbol-name inverse))
              (string-left-trim "$%" (symbol-name inverse)))
     (let* ((args (ia-simplified-args x z))
            (a (first args)))
       (if (and (= (length args) 1)
                (consp a) (consp (car a)) (eq (caar a) ',inverse)
                (ia-may-leave-p (second a) ,lo ,hi ,open))
           (ia-held x args)
           (funcall (get ',op 'ia-original-operators) (cons (car x) args) w t)))))

(def-ia-inverse-hold ia-sin-hold %sin %asin -1 1)
(def-ia-inverse-hold ia-cos-hold %cos %acos -1 1)
(def-ia-inverse-hold ia-cosh-hold %cosh %acosh 1 nil)
(def-ia-inverse-hold ia-tanh-hold %tanh %atanh -1 1 t)

;;; ------------------------------------------------------------------
;;; Putting the pre-steps in place (see "How they are put in place" above).
;;; ------------------------------------------------------------------

;;; The functions' pre-steps, used by ia-switch while IA's simplifiers are off.
(setf *ia-deferred-off* '((%atan2 . ia-atan2-hold)
                          ($max . ia-max-hold)
                          ($min . ia-min-hold)
                          ($floor . ia-floor-hold)
                          ($ceiling . ia-ceiling-hold)
                          (%signum . ia-signum-hold)
                          (%log . ia-log-hold)
                          (%sin . ia-sin-hold)
                          (%cos . ia-cos-hold)
                          (%cosh . ia-cosh-hold)
                          (%tanh . ia-tanh-hold)))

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
