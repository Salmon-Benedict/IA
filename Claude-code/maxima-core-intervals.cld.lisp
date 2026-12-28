#|
maxima-core-intervals.cld.lisp: OPTIONAL.  Prototype 1 of the change to
Maxima's core that R. Fateman suggested (email of 2026-12-27): make
intervals "number-like", so that Maxima's own simplifier adds and multiplies
them, instead of IA's hooks on + and * (ia-plus, ia-times).

Not loaded by IAstart.cld.lisp or by any other file.  Not part of IA's normal
use; an experiment, to see what a core change would involve.

Superseded by prototype 2, ia-core.cld.lisp, which leaves mnump alone: this
file's result for ia(1,2)^2 (below) is why.

The idea, in Fateman's words: Maxima's test for a number-like object is
mnump (src/mutils.lisp):

    (member (caar x) '(rat bigfloat))

Add the interval to that list, and simplus, simptimes, ... treat an interval
as they treat 1/2 or 1.0b0: they collect the number-like terms of a sum and
add them with addk, and the factors of a product with timesk.  So addk and
timesk must also add and multiply intervals.

What a real core change would be (in Maxima's source, then rebuild):
  1. mutils.lisp, mnump:  '(rat bigfloat %ia)
  2. simp.lisp, addk and timesk: a first clause for an interval, as below
  3. simp.lisp, exptrl (number^number), for X^n: not done here
  4. a review of the other uses of mnump (216 in src/), each of which would
     now see intervals: comparisons, sign, numberp, sorting, ...

Why a loadable file cannot do it properly: mnump is declared inline, so its
code is copied into every function that uses it when Maxima is built.
Redefining mnump afterwards changes none of them.  This prototype therefore
reloads Maxima's own src/simp.lisp after redefining mnump, so that simplus,
simptimes and the rest are rebuilt with the new mnump.  The other files that
use mnump are not rebuilt.

Use, in a fresh Maxima, from the IA folder:

    load("IAstart.cld.lisp")$
    ia_ops: false$                 /* IA's own hooks off */
    load("Claude-code/maxima-core-intervals.cld.lisp")$
    3 + ia(4,5) + 1/2 - 1.0b0 + 6.0;

Reloading simp.lisp also resets the option variables it defines to their
defaults.  Do not turn ia_ops on again afterwards.

Tried on 2026-12-27 (Maxima 5.50.0, SBCL):
  3 + ia(4,5) + 1/2 - 1.0b0 + 6.0   ->  ia(1.25b1,1.35b1)          right
  ia(1,2) - ia(1,2)                 ->  ia(-1,1)                   right
  2*ia(1,2), ia(1,2)*ia(-3,4)       ->  ia(2,4), ia(-6,8)          right
  ia(1,2) + x + 1                   ->  x+ia(2,3)                  right
  ia(0.1,0.2) + ia(0.3,0.4)         ->  rounded outward            right
  expand((a+b)^2), integrate(x^2,x) ->  as in plain Maxima
  ia(1,2)^2                         ->  1/4                        WRONG
The last shows the risk in step 4: exptrl, not changed here, takes
((%ia) 1 2) for the rational ((rat) 1 2), that is 1/2, and squares it.
Every other use of mnump could go wrong the same way.

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

;;; 1. mnump, no longer inline, with the interval added.
(declaim (notinline mnump))
(defun mnump (x)
  "T if X is a Lisp number, a Maxima rational or bigfloat, or (here) an
interval ((%ia simp) lo hi)."
  (or (numberp x)
      (and (not (atom x)) (not (atom (car x)))
           (member (caar x) '(rat bigfloat %ia)) t)))

;;; Rebuild Maxima's simplifier with the new mnump, from Maxima's own source.
(let ((src (probe-file (merge-pathnames "simp.lisp"
                                        (concatenate 'string *maxima-srcdir* "/")))))
  (if src
      (handler-bind ((warning #'muffle-warning))
        (load src))
      (merror "maxima-core-intervals: Maxima's src/simp.lisp was not found")))

;;; 2. addk and timesk, with an interval clause first.  Saved Maxima versions
;;; handle everything else.
(defvar *core-addk* #'addk)
(defvar *core-timesk* #'timesk)

(defun core-interval-p (x)
  "Is X an interval ((%ia ...) lo hi)?"
  (and (consp x) (consp (car x)) (eq (caar x) '%ia)))

(defun addk (x y)
  "Maxima's ADDK (adds two numbers) with intervals added first: an interval
with an interval or a number is added by interval-add-tight; anything else
goes to Maxima's own ADDK, saved in *core-addk*."
  (if (or (core-interval-p x) (core-interval-p y))
      (with-bigfloat-ends
        (let ((r (apply #'interval-add-tight
                        (append (interval-pair x) (interval-pair y)))))
          (result-value (first r) (second r))))
      (funcall *core-addk* x y)))

(defun timesk (x y)
  "Maxima's TIMESK (multiplies two numbers) with intervals first: an interval
with an interval or a number is multiplied by interval-mult-tight; anything
else goes to Maxima's own TIMESK, saved in *core-timesk*."
  (if (or (core-interval-p x) (core-interval-p y))
      (with-bigfloat-ends
        (let ((r (apply #'interval-mult-tight
                        (append (interval-pair x) (interval-pair y)))))
          (result-value (first r) (second r))))
      (funcall *core-timesk* x y)))

(format t "~&maxima-core-intervals: mnump, simp.lisp, addk and timesk replaced (prototype).~%")
