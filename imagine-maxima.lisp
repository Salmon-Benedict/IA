;;; imagine-maxima.lisp -- connects the complex rectangles of imagine.lsp
;;; (Stewart Breier's) to Maxima.  Written by Claude (an AI).
;;; Loaded by intervalA-ops.lisp.
;;;
;;; In Maxima a complex rectangle is written ia(a,b) + %i*ia(c,d): the real
;;; part, then the imaginary part.  A number or a real interval is a
;;; rectangle too, with the missing part 0.
;;;
;;;   rect_add(A, B), rect_sub(A, B), rect_mult(A, B), rect_div(A, B)
;;;
;;;   rect_div(ia(1,2)+%i*ia(3,4), 1+%i);   /* ia(2,3)+%i*ia(1/2,3/2) */
;;;
;;; Maxima's own + - * (with expand or rectform) also work on such
;;; expressions; these functions use the rectangle code of imagine.lsp
;;; instead, which matters most for division.

(in-package :maxima)

;; imagine.lsp starts by loading intervalsC.lisp, which Maxima has loaded
;; already; its other forms are read and evaluated here, so the library is
;; not loaded twice.
(unless (fboundp 'rect-add)
  (with-open-file (in (merge-pathnames "imagine.lsp" *load-truename*))
    (let ((*package* (find-package :maxima)))
      (loop for form = (read in nil in)
            until (eq form in)
            unless (and (consp form) (eq (car form) 'load))
              do (eval form)))))

(defun max-to-rect (e)
  "The Maxima expression E, such as ia(1,2)+%i*ia(3,4), as a cpx-rectangle;
nil if a part is empty.  Anything that is not a number, a constant or an
interval in each part is an error."
  (let ((re ($realpart e))
        (im ($imagpart e)))
    (unless (and (operand-p re) (operand-p im))
      (merror "~M is not a complex interval ia(a,b) + %i*ia(c,d)." e))
    (let ((r (interval-pair re))
          (i (interval-pair im)))
      (unless (or (null (first r)) (null (first i)))
        (make-cpx-rectangle :n1 (first r) :n2 (second r)
                            :n1i (first i) :n2i (second i))))))

(defun rect-to-max (r)
  "The cpx-rectangle R as the Maxima expression ia(a,b) + %i*ia(c,d).  A part
that is a single point is a number, and an imaginary part of 0 drops out.
nil (empty) is the empty interval."
  (if (null r)
      (make-interval nil nil)
      (add (result-value (cpx-rectangle-n1 r) (cpx-rectangle-n2 r))
           (mul '$%i (result-value (cpx-rectangle-n1i r) (cpx-rectangle-n2i r))))))

(defmacro def-rect-function (name fn)
  `(defun ,name (a b)
     (with-bigfloat-ends
       (rect-to-max (,fn (max-to-rect a) (max-to-rect b))))))

(def-rect-function $rect_add rect-add)
(def-rect-function $rect_sub rect-sub)
(def-rect-function $rect_mult rect-mult)
(def-rect-function $rect_div rect-div)
