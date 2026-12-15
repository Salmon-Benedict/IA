#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Operator support for interval arithmetic in Maxima: + - * / on interval(a,b).
Part of Stewart Breier's interval package.
Starter skeleton written by Claude (an AI).
|#

(in-package :maxima)
(load "intervalA-maxima.lisp")   ; also loads intervals.lsp

(defvar *ranges* nil)

(defun $setrange (v lo hi)
"Side effect: the new item stays in the list.
Returns: the newly added interval list [v, lo, hi], or nil."

  (let ((result (nums-to-interval (from-max lo) (from-max hi))))
  (cond ((null result) nil)
  (t (push (list '(mequal simp) v 
    (make-interval (first result) (second result))) *ranges*)
     (list '(mlist simp) v lo hi)
     '$done))))

(defun $ival (e)
 "e: an expression that may contain intervals as variables
 *ranges*: our list of intervals with the variable names.
 substitute looks up variables in the substitute dictionary
 for evaluation.
 ($substitute EQUATIONS EXPRESSIONS)
 "
  ($substitute  (cons '(mlist simp) *ranges*) e))

" Apply the named ranges after Maxima has simplified the whole input.
 calling one of Maxima's internal functions!"

(defvar *orig-toplevel* #'toplevel-macsyma-eval)
" Apply the named ranges after Maxima has simplified the whole input.
 calling one of Maxima's internal functions!
 Claude!"

(defun toplevel-macsyma-eval (x)
  ($ival (funcall *orig-toplevel* x)))

(defun interval-p (x)
"Interval? t / nil"
(and (consp x) (eq (caar x) '$interval)))

(defun make-interval (a b)
(list '($interval simp) (to-max a) (to-max b)))

(defun interval-pair (x)
(if (interval-p x)
      (mapcar #'from-max (cdr x))
      (list (from-max x) (from-max x))))

(defun operand-p (e)
"Is it an interval or a number?"
  (or (interval-p e) (numberp (from-max e))))

(defun combine-terms (ia-fn terms)

  (let ((vars (remove-if #'operand-p terms))
    (consts (remove-if-not #'operand-p terms)))
(cons (combine-consts ia-fn consts) vars)))

(defun combine-consts (ia-fn consts)
"Combines all constants and intervals."
  (let ((r (reduce (lambda (p q) (apply ia-fn (append p q)))
                   (mapcar #'interval-pair consts))))
    (make-interval (first r) (second r))))

(defun opera (expr)

  (let ((op (caar expr)) (terms (cdr expr)))
  (cond ((equal op 'mplus) (combine-terms #'interval-add terms))
    ((equal op 'mtimes) (combine-terms #'interval-mult terms))
  ))
)

(defun ia-plus (x w z)
"
- x is the expression Maxima hands you.
- z says whether its arguments are already simplified. w is only passed on.
- The last line is the hook: it tells Maxima to use ia-plus for +.
Pure Claude
"

  (let ((args (if z
                  (cdr x)
                  (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
    (if (notany #'interval-p args)
        (simplus x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (opera (cons (car x) args))))
          (if (rest terms)
              (simplus (cons (car x) terms) 1 t)   ; variables left over
              (first terms))))))                   ; just the interval


(defun ia-times (x w z)
"
- x is the expression Maxima hands you.
- z indicates whether the arguments are already simplified; w is only passed on.
- This function implements interval multiplication for Maxima, following IEEE 1788 guidelines.
- The last line is the hook: it tells Maxima to use ia-times for *.
Pure Claude
"
  (let ((args (if z
                  (cdr x)
                  (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))
    (if (notany #'interval-p args)
        (simptimes x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (opera (cons (car x) args))))
          (if (rest terms)
              (simptimes (cons (car x) terms) 1 t)   ; variables left over
              (first terms))))))                   ; just the interval

(setf (get 'mplus 'operators) 'ia-plus)
(setf (get 'mtimes 'operators) 'ia-times)