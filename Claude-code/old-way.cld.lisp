#|
old-way.cld.lisp: the old way of joining IA to Maxima's + * ^.

IA's own simplifiers take the place of Maxima's for + and * (ia-plus,
ia-times, in place of simplus and simptimes) and ^ (ia-expt-2, in place of
simpexpt): each looks for intervals among its arguments, computes with them,
and hands anything else to Maxima's own simplifier.

IAstart.cld.lisp loads this file by default when Maxima has no number-like
hook (register-number-like, a proposed change to Maxima's source), and
always when cl-user::*ia-way* is :old-way.  Prototype 3 (ia-walk.cld.lisp)
loads it too, for simp_intervals, which puts these simplifiers on
only while it works.  The rest of IA
(ia(), named ranges, division, sin, cos, ..., the named functions) is the
same either way, in intervalA-ops.cld.lisp and the files it loads.

Part of Stewart Breier's interval package.  Written by Claude (an AI).
|#

(in-package :maxima)
(unless (fboundp 'ia-expt-2)
  (load (merge-pathnames "intervalA-ops.cld.lisp" *load-truename*)))

(defun combine-terms (ia-fn terms)
  "TERMS with the numbers and intervals among them combined into one by
IA-FN ('interval-add-tight or 'interval-mult-tight), put first, followed by
the other terms as they were."
  (let ((vars (remove-if #'operand-p terms))
        (consts (remove-if-not #'operand-p terms)))
    (cons (combine-consts ia-fn consts) vars)))

(defun combine-consts (ia-fn consts)
"Combines all constants and intervals.  A point result is a number, except
that a lone interval with float ends, such as ia(0.1,0.1) in ia(0.1,0.1)*x,
is kept: as the number 0.1, later float arithmetic would round it."
  ;; an empty partial result is nil; keep it as the pair (nil nil)
  (if (and (null (rest consts)) (float-ends-p (first consts)))
      (first consts)
      (let ((r (reduce (lambda (p q) (ia-call ia-fn p q))
                       (mapcar #'ia-operand consts))))
        (result-value (first r) (second r) (third r)))))

(defun opera (expr)
  "The terms of the sum or product EXPR, with its numbers and intervals
combined: by the tight (IEEE 1788) sum or product of intervalsC.cld.lisp."
  (let ((op (caar expr)) (terms (cdr expr)))
    (cond ((equal op 'mplus) (combine-terms 'interval-add-tight terms))
          ((equal op 'mtimes) (combine-terms 'interval-mult-tight terms)))))

;;; A sum whose terms include another sum, as in (ia(1,2)+x)+(ia(0,1)+y),
;;; is looked at as one flat sum, so that its intervals meet and combine;
;;; likewise a product of products.  Maxima's simplus and simptimes flatten
;;; these too, but only after the intervals have been looked for.
(defun flatten-args (op args)
  "ARGS, with the terms of any ARG that is itself an OP spliced in."
  (mapcan (lambda (a)
            (if (and (consp a) (consp (car a)) (eq (caar a) op))
                (copy-list (cdr a))
                (list a)))
          args))

;;; Like terms with interval coefficients are collected, as Maxima collects
;;; 2*x+3*x: %i*ia(3,4)+%i*ia(-1,1) is %i*ia(2,5), and x+ia(0,1)*x is
;;; ia(1,2)*x.  This is exact, because x (or %i) is one value in every term:
;;; a*x + b*x = (a+b)*x for each a in A and b in B.
(defun ia-arg-p (a)
  "A numeric interval, or emptyset standing for the empty interval."
  (or (numeric-ends-p a) (empty-symbol-p a)))

(defun ia-term-p (a)
  "A product with an interval among its factors, such as %i*ia(3,4)."
  (and (consp a) (consp (car a)) (eq (caar a) 'mtimes)
       (some #'ia-arg-p (cdr a))))

(defun fold-constant-product (term)
  "A product of only numbers, constants and intervals, with an interval among
them, as one interval: expand can hand over -1*ia(-4,4) without simplifying it."
  (if (and (ia-term-p term) (every #'operand-p (cdr term)))
      (combine-consts 'interval-mult-tight (cdr term))
      term))

(defun coefficient-and-rest (term)
  "TERM as (coefficient . rest): the coefficient is the product of its
numbers, constants and intervals (1 if none), rest the list of its other
factors."
  (let* ((factors (if (and (consp term) (consp (car term)) (eq (caar term) 'mtimes))
                      (cdr term)
                      (list term)))
         (coefs (remove-if-not #'operand-p factors))
         (rest (remove-if #'operand-p factors)))
    (cons (cond ((null coefs) 1)
                ((null (rest coefs)) (first coefs))
                (t (combine-consts 'interval-mult-tight coefs)))
          rest)))

(defun collect-interval-terms (terms)
  "TERMS, with the terms that differ only in their coefficient added
together, when one of those coefficients is an interval.  Constant terms
and groups with no interval are left as they were."
  (let ((groups '()))                   ; each (rest coefficients terms)
    (dolist (term terms)
      (if (operand-p term)
          (push (list nil nil (list term)) groups)
          (let* ((cr (coefficient-and-rest term))
                 (g (find-if (lambda (g)
                               (and (first g)
                                    (= (length (first g)) (length (cdr cr)))
                                    (every #'alike1 (first g) (cdr cr))))
                             groups)))
            (if g
                (progn (push (car cr) (second g)) (push term (third g)))
                (push (list (cdr cr) (list (car cr)) (list term)) groups)))))
    (loop for (rest coefs originals) in (reverse groups)
          if (and rest (rest coefs) (some #'ia-arg-p coefs))
            collect (simplifya (list* '(mtimes)
                                      (combine-consts 'interval-add-tight coefs)
                                      rest)
                               nil)
          else append (reverse originals))))

(defun ia-plus (x w z)
"Maxima's simplifier for + (in place of simplus) while IA is on.
- x is the sum ((mplus) ...); z says whether its arguments are already
  simplified; w is only passed on.
- Numbers and intervals are added as intervals (IEEE 1788, tight); terms
  that differ only in an interval coefficient are collected.  A sum with no
  interval goes to Maxima's simplus.
- The hook is set below: (setf (get 'mplus 'operators) 'ia-plus)."

  (with-bigfloat-ends
  (let ((args (mapcar #'fold-constant-product
               (lists-as-intervals
                (flatten-args 'mplus
                 (if z
                     (cdr x)
                     (mapcar (lambda (a) (simplifya a nil)) (cdr x))))))))
    (if (notany (lambda (a) (or (ia-arg-p a) (ia-term-p a))) args)
        (simplus x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (collect-interval-terms
                      (if (some #'ia-arg-p args)
                          (opera (cons (car x) args))
                          args))))
          (if (rest terms)
              (simplus (cons (car x) terms) 1 t)   ; variables left over
              (first terms)))))))                  ; just the interval


(defun ia-times (x w z)
"Maxima's simplifier for * (in place of simptimes) while IA is on.
- x is the product ((mtimes) ...); z says whether its arguments are already
  simplified; w is only passed on.
- Numbers and intervals are multiplied as intervals (IEEE 1788, tight).  A
  product with no interval goes to Maxima's simptimes.
- The hook is set below: (setf (get 'mtimes 'operators) 'ia-times)."
  (with-bigfloat-ends
  (let ((args (lists-as-intervals
               (flatten-args 'mtimes
                (if z
                    (cdr x)
                    (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))))
    (if (notany (lambda (a) (or (numeric-ends-p a) (empty-symbol-p a))) args)
        (simptimes x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (opera (cons (car x) args))))
          (if (rest terms)
              (simptimes (cons (car x) terms) 1 t)   ; variables left over
              (first terms)))))))                  ; just the interval

;;; The hooks.  Loading this file after prototype 2 undoes its registration.
(when (fboundp 'register-number-like)
  (funcall 'register-number-like '%ia))
(setf $ia_way '$old_way)
(setf *ia-way-switch* nil
      *ia-way-hooks* (list (list 'mplus 'ia-plus 'simplus)
                           (list 'mtimes 'ia-times 'simptimes)
                           (list 'mexpt 'ia-expt-2 'simpexpt)))
(ia-switch $ia_ops)
