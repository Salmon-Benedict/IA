#|
ia-walk-3b.cld.lisp: prototype 3b, the default way of joining IA to Maxima:
load("IAstart.cld.lisp")$ loads it unless cl-user::*ia-way* asks for
another way (see IAstart.cld.lisp).

How it differs from prototype 3 (ia-walk.cld.lisp).  Prototype 3 lets
Maxima's own simplifier work on an interval, and puts pre-steps in front of
the rules that are not IEEE 1788's (prototype3-presteps.cld.lisp): a list of
what to block, which grows as more such rules are found.  Prototype 3b
blocks everything instead: anything with an interval in it is held, as
typed, and anything without one goes through Maxima as usual.  A number and
an interval are not combined either (1 + ia(1,2) stays); simp_intervals(expr)
then does all the interval arithmetic, by IEEE 1788.

So that an interval used twice is still one quantity, simp_intervals uses
the hidden tag on each interval (Barton Willis's idea, as in prototype 3):
before computing, terms or factors with the same tag are combined, by rules
that are exact for one real number and keep IEEE 1788's domains:
- sums: x - x = 0, x + x = 2*x, a*x + b*x = (a+b)*x for numbers a, b;
- products: x*x = x^2 (1788 pown: tight), x^a * x^b = x^(a+b) when that
  drops no restriction (sqrt(x)*sqrt(x) is not combined when x reaches
  below 0); x/x = 1, and 1 with decoration trv when x holds 0 (x/x is not
  defined at 0).
"Same" here is the whole term: x, x^2, x*y, (x+1)^2 (anything built from
intervals and numbers by +, * and powers that are whole numbers >= 0, so
defined everywhere), compared as written.  Two intervals typed separately
have different tags, so ia(1,2) - ia(1,2) is ia(-1,1).

How the holds work: R. Fateman's partition (his note of 2026-12-30, and
"Partitioning of Algebraic Subexpressions in Computer Algebra Systems",
2014): one pass over the arguments of + or * splits them into those with no
interval, which Maxima's own simplus or simptimes combines as usual, and
those with one, which are held as they are.  Each call looks only at its own
arguments, not at the expression below them.  Powers and functions (sin,
log, atan2, max, ...) with an interval in an argument are held.  The empty
interval and NaI still absorb in + * ^ (prototype 3's pre-steps).

What no hold can reach (as in prototype 3): ratsimp, radcan and factor work
in Maxima's polynomial form, outside the simplifier; subst into an
expression made before the interval was put in; Lisp code that calls a
simplifier directly.

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; Prototype 3 first: the old way's simplifiers (used by simp_intervals),
;;; ia-unsimp, simp_intervals, the tags, and the pre-steps' helpers
;;; (ia-simplified-args, ia-absorbing, ia-inside-p, ia-may-be, ia-excludes,
;;; ia-lost-p, ia-held).  Its pre-steps are then replaced below.
(load (merge-pathnames "ia-walk.cld.lisp" *load-truename*))

;;; ------------------------------------------------------------------
;;; The holds
;;; ------------------------------------------------------------------

(defun ia-3b-splice (op args)
  "ARGS with each argument that is itself an OP form replaced by its own
arguments: (a + b) + c is a + b + c, as Maxima's own simplus makes it."
  (mapcan (lambda (a)
            (if (and (consp a) (consp (car a)) (eq (caar a) op))
                (copy-list (cdr a))
                (list a)))
          args))

(defun ia-3b-nary (x w z op own identity)
  "The hold on the n-ary operator OP (mplus or mtimes) for X: the empty
interval (or NaI) absorbs; with no interval among the arguments, Maxima's
own simplifier OWN; otherwise the arguments with no interval are combined by
OWN, and the ones with an interval are held beside them, as they are."
  (let ((args (ia-simplified-args x z)))
    (or (ia-absorbing args)
        (let ((yes (remove-if-not #'ia-inside-p args)))
          (if (null yes)
              (funcall own (cons (car x) args) w t)
              (let* ((no (remove-if #'ia-inside-p args))
                     (no-value (if no (funcall own (cons (list op) no) 1 t) identity))
                     (terms (append (unless (eql no-value identity)
                                      (ia-3b-splice op (list no-value)))
                                    (ia-3b-splice op yes))))
                (if (rest terms)
                    (cons (list op 'simp) terms)
                    (first terms))))))))

(defun ia-3b-plus (x w z)
  "Maxima's simplifier for + in prototype 3b: terms with an interval held,
the others added by Maxima's own simplus."
  (ia-3b-nary x w z 'mplus #'simplus 0))

(defun ia-3b-times (x w z)
  "Maxima's simplifier for * in prototype 3b: factors with an interval held,
the others multiplied by Maxima's own simptimes."
  (ia-3b-nary x w z 'mtimes #'simptimes 1))

(defun ia-3b-expt (x w z)
  "Maxima's simplifier for ^ in prototype 3b: empty (or NaI) absorbs; a power
with an interval in its base or exponent is held (x^0 too); anything else by
Maxima's own simpexpt."
  (let ((args (ia-simplified-args x z)))
    (cond ((ia-absorbing args))
          ((some #'ia-inside-p args) (ia-held x args))
          (t (simpexpt (cons (car x) args) w z)))))

(defun ia-3b-hold (x w z)
  "Maxima's simplifier for a function IA knows (sin, log, atan2, max, ...) in
prototype 3b: held when an argument has an interval in it, else Maxima's
own."
  (let ((args (ia-simplified-args x z)))
    (if (some #'ia-inside-p args)
        (ia-held x args)
        (funcall (get (caar x) 'ia-original-operators) (cons (car x) args) w t))))

;;; ------------------------------------------------------------------
;;; The tag in simp_intervals
;;; ------------------------------------------------------------------

(defun ia-plain-p (e)
  "Is E an interval with numeric ends (not empty, not NaI)?"
  (and (numeric-interval-p e) (not (empty-form-p e)) (not (nai-form-p e))))

(defun ia-total-p (e)
  "Is E built from intervals and numbers by +, * and powers that are whole
numbers >= 0, so defined for every value of its intervals, with an interval
in it?"
  (labels ((total (e)
             (cond ((mnump e) t)
                   ((ia-plain-p e) t)
                   ((atom e) nil)
                   ((not (consp (car e))) nil)
                   ((member (caar e) '(mplus mtimes)) (every #'total (cdr e)))
                   ((eq (caar e) 'mexpt)
                    (and (integerp (third e)) (>= (third e) 0) (total (second e))))
                   (t nil))))
    (and (total e) (ia-inside-p e))))

(defun ia-term-parts (a)
  "A term of a sum as (number . quantity), for a quantity that ia-total-p
accepts: x is (1 . x), 3*x is (3 . x), -x*y (held as (-1)*x*y) is
(-1 . x*y); nil for anything else."
  (cond ((and (consp a) (consp (car a)) (eq (caar a) 'mtimes)
              (mnump (second a)) (cddr a))
         (let ((q (if (cdddr a) (cons '(mtimes) (cddr a)) (third a))))
           (and (ia-total-p q) (cons (second a) q))))
        ((ia-total-p a) (cons 1 a))
        (t nil)))

(defun ia-tag-sum (args)
  "The terms ARGS of a sum with the same quantity (same tags, as written)
collected: x - x = 0, x + x = 2*x, a*x + b*x = (a+b)*x."
  (let ((groups nil) (order nil))            ; groups: (quantity coefficient)
    (dolist (a args)
      (let ((p (ia-term-parts a)))
        (if p
            (let ((g (assoc (cdr p) groups :test #'alike1)))
              (if g
                  (setf (second g) (add (second g) (car p)))
                  (let ((new (list (cdr p) (car p))))
                    (push new groups)
                    (push new order))))
            (push a order))))
    (let ((terms (loop for o in (reverse order)
                       for coef = (and (consp o) (member o groups :test #'eq) (second o))
                       append (cond ((not (and (consp o) (member o groups :test #'eq)))
                                     (list o))
                                    ((eql coef 0) nil)
                                    ((eql coef 1) (list (first o)))
                                    (t (list (list '(mtimes) coef (first o))))))))
      (cond ((null terms) 0)
            ((rest terms) (cons '(mplus) terms))
            (t (first terms))))))

(defun ia-factor-parts (f)
  "A factor of a product as (quantity . exponent), for a quantity that
ia-total-p accepts and a number exponent: x is (x . 1), x^-1 is (x . -1);
nil for anything else."
  (cond ((and (consp f) (consp (car f)) (eq (caar f) 'mexpt)
              (mnump (third f)) (ia-total-p (second f)))
         (cons (second f) (third f)))
        ((ia-total-p f) (cons f 1))
        (t nil)))

(defun ia-one-trv ()
  "x/x where x holds 0: 1 with decoration trv (IEEE 1788: x/x is not defined
at 0); the number 1 while ia_decorations is false."
  (if $ia_decorations (mfuncall '$ia 1 1 '$trv) 1))

(defun ia-tag-product (args)
  "The factors ARGS of a product with the same quantity (same tags, as
written) combined: x*x = x^2, x^a * x^b = x^(a+b) when that drops no
restriction (ia-lost-p), x/x = 1 (1 with decoration trv when x holds 0).
Otherwise the factors stay apart and are computed one by one."
  (let ((groups nil) (order nil))            ; groups: (quantity f e f e ...)
    (dolist (f args)
      (let ((p (ia-factor-parts f)))
        (if p
            (let ((g (assoc (car p) groups :test #'alike1)))
              (if g
                  (nconc g (list f (cdr p)))
                  (let ((new (list (car p) f (cdr p))))
                    (push new groups)
                    (push new order))))
            (push f order))))
    (let ((factors
            (loop for o in (reverse order)
                  append
                  (if (not (and (consp o) (member o groups :test #'eq)))
                      (list o)
                      (let* ((q (first o))
                             (pairs (loop for (f e) on (rest o) by #'cddr
                                          collect (cons f e)))
                             (exps (mapcar #'cdr pairs)))
                        (if (null (rest pairs))
                            (list (car (first pairs)))      ; one factor: as it was
                            (let* ((sum (reduce #'add exps))
                                   (lost (ia-lost-p (reduce #'union
                                                            (mapcar #'ia-excludes exps))
                                                    (ia-excludes sum)
                                                    (ia-may-be q))))
                              (cond ((not lost)
                                     (cond ((eql sum 0) nil)
                                           ((eql sum 1) (list q))
                                           (t (list (list '(mexpt) q sum)))))
                                    ((and (eql sum 0)
                                          (every #'integerp exps)
                                          (not (equal (interval-ends q) '(0 0))))
                                     (list (ia-one-trv)))
                                    (t (mapcar #'car pairs))))))))))
      (cond ((null factors) 1)
            ((rest factors) (cons '(mtimes) factors))
            (t (first factors))))))

(defun ia-tag-combine (e)
  "E with terms and factors of the same quantity combined (ia-tag-sum,
ia-tag-product), from the inside out; Maxima's simp flags dropped on the
way, as ia-unsimp drops them."
  (cond ((atom e) e)
        ((not (consp (car e))) e)
        ((ia-form-p e) e)
        ((member (caar e) '(rat bigfloat mrat)) e)
        ((member 'array (cdar e)) e)
        (t (let ((args (mapcar #'ia-tag-combine (cdr e))))
             (case (caar e)
               (mplus (ia-tag-sum args))
               (mtimes (ia-tag-product args))
               (t (cons (remove 'simp (car e)) args)))))))

(defun $simp_intervals (e)
  "simp_intervals(expr): the interval arithmetic in EXPR done.  In prototype
3b, terms and factors with the same intervals (the same hidden tags) are
first combined as one quantity (ia-tag-combine); then, where the arguments of
+ * ^ or of a function are numbers and intervals, IA computes the result
(IEEE 1788, tight; decorated while ia_decorations is true); the rest of EXPR
stays.  Maxima's own simplifiers are back in place afterwards."
  (let ((combined (ia-tag-combine e)))
    (with-ia-simplifiers
      (simplifya (ia-unsimp combined) nil))))

;;; ------------------------------------------------------------------
;;; Putting the holds in place (as prototype 3's pre-steps are put)
;;; ------------------------------------------------------------------

;;; Every function IA knows: held when an argument has an interval in it.
;;; Division is left to Maxima's own, which makes x/y into x*y^-1, held by
;;; the holds on * and ^ (simp_intervals makes it a division again).
(setf *ia-deferred-off*
      (loop for p in *ia-hooked-functions*
            unless (eq (car p) 'mquotient)
              collect (cons (car p) 'ia-3b-hold)))

(setf *ia-way-hooks* (list (list 'mplus 'ia-plus 'ia-3b-plus)
                           (list 'mtimes 'ia-times 'ia-3b-times)
                           (list 'mexpt 'ia-expt-2 'ia-3b-expt)))

(setf *ia-deferred* t
      $ia_way '$prototype_3b)
(ia-switch $ia_ops)
