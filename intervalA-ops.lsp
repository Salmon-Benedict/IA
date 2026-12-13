#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Operator support for interval arithmetic in Maxima: + - * / on interval(a,b).
Part of Stewart Breier's interval package.
Starter skeleton written by Claude (an AI).
|#

(in-package :maxima)
(load "intervalA-maxima.lisp")   ; also loads intervals.lsp


(defun interval-p (x)
"Interval? t / nil"
(and (consp x) (eq (caar x) '$interval)))

(defun make-interval (a b)
(list '($interval simp) a b))

(defun interval-pair (x)
(if (interval-p x) (cdr x)
  (list x x)))

;; Put our own function in front of Maxima's simplifier for OP.
;; IA-FN is a library function such as #'interval-add.
;; ORIGINAL is Maxima's own simplifier for OP.
(defun ia-hook (op ia-fn original)
  (setf (get op 'operators)
        (lambda (x w z)
          ;; TODO 1. simplify the arguments (cdr x), unless z says they already are
          ;; TODO 2. if one is an interval and the rest are intervals or numbers,
          ;;         combine them with ia-fn
          ;; 3. otherwise let Maxima do what it always did
          (funcall original x w z))))

;; Start with + only.
(ia-hook 'mplus #'interval-add #'simplus)
