;;; imagine-maxima.cld.lisp -- connects the complex rectangles and circles
;;; (disks) of imagine.lsp (Stewart Breier's) to Maxima.  Written by Claude (an AI).
;;; Loaded by intervalA-ops.cld.lisp.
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

;; imagine.lsp loads intervalsC.cld.lisp only if it is not loaded already.
(unless (fboundp 'rect-add)
  (load (merge-pathnames "../SJB-code/imagine.lsp" *load-truename*)))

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
  "Define the Maxima function NAME of two complex rectangles, ia(a,b) +
%i*ia(c,d): it converts both to cpx-rectangles, applies imagine.lsp's FN,
and converts the result back."
  `(defun ,name (a b)
     (with-bigfloat-ends
       (rect-to-max (,fn (max-to-rect a) (max-to-rect b))))))

(def-rect-function $rect_add rect-add)
(def-rect-function $rect_sub rect-sub)
(def-rect-function $rect_mult rect-mult)
(def-rect-function $rect_div rect-div)

;;; ---------------------------------------------------------------------------
;;; Complex circles (disks) of imagine.lsp in Maxima.
;;;
;;; A disk is written disk(c, r): its center c, a real or complex number such
;;; as 2, 1/2 or 1+%i, and its radius r, a real number >= 0.  It stands for
;;; every z with |z - c| <= r.  A plain number, real or complex, is a disk of
;;; radius 0.  disk(c, r) checks its arguments and stays as typed: it is a
;;; value (the noun %disk), as ia(a,b) is.
;;;
;;;   disk_add(A, B), disk_sub(A, B), disk_mult(A, B), disk_div(A, B),
;;;   disk_recip(A)
;;;
;;;   disk_add(disk(1+%i, 1/2), disk(2, 1/4));  /* disk(%i+3,3/4) */
;;;   disk_sub(disk(1+%i, 1/2), 1);             /* disk(%i,1/2) */
;;;   disk_recip(disk(2, 1));                   /* disk(2/3,1/3) */
;;;   disk_mult(disk(1, 1/2), disk(%i, 1/2));   /* disk(%i,1.25) */
;;;   disk_div(1, disk(1/2, 1/2));              /* ia(empty): 0 is in it */
;;;
;;; The result is always a disk, even one of radius 0.  When there is none
;;; (dividing by a disk that contains or touches 0), the result is the empty
;;; interval, as for rect_div: ia(empty), or as interval_empty_form says.  The
;;; empty interval given back to these functions passes through as empty.
;;;
;;; Exact numbers stay exact.  Where imagine.lsp takes |c| (disk_mult,
;;; disk_div), |c| is rounded up (abs-up): exact when it is a rational, as
;;; |3+4i| = 5, else a double, so the radius may be a double.  A center with
;;; float parts is not yet handled by disk_mult.  The center and radius must be
;;; integers, rationals or floats; bigfloats and constants such as %pi are an
;;; error.
;;;
;;; The Maxima name "disk" is set once, in *disk-name*; the noun, the verb and
;;; the five function names are made from it.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *disk-name* "disk"
    "The Maxima name of a disk; the functions are <name>_add and so on."))

(defun disk-symbol (prefix &optional (suffix ""))
  "The Lisp symbol for the Maxima name PREFIX, *disk-name*, SUFFIX, as
\"$\" \"_add\" gives $disk_add."
  (intern (string-upcase (concatenate 'string prefix *disk-name* suffix))
          :maxima))

(defparameter *disk-verb* (disk-symbol "$"))
(defparameter *disk-noun* (disk-symbol "%"))

;;; As for %ia: disk(...) typed is the verb, which checks and returns the
;;; noun; reversealias prints the noun as disk(...), so it reads back in.
(setf (get *disk-verb* 'verb) *disk-noun*
      (get *disk-noun* 'noun) *disk-verb*
      (get *disk-noun* 'reversealias) *disk-verb*)

(defun disk-p (x)
  "Is X a Maxima disk, the noun disk(c, r)?"
  (and (consp x) (consp (car x)) (eq (caar x) *disk-noun*)))

(defun empty-value-p (x)
  "The empty interval, ia(empty) (or emptyset while interval_empty_form is
emptyset): no disk."
  (or (and (interval-p x) (equal (cdr x) '($empty)))
      (empty-symbol-p x)))

(defun disk-real (x)
  "The Maxima real number X (integer, rational or float) as a Lisp number,
else nil."
  (cond ((and (consp x) (consp (car x)) (eq (caar x) 'rat))
         (/ (second x) (third x)))
        ((realp x) x)))

(defun disk-center (c)
  "The real and imaginary parts of the Maxima number C, as a list of two Lisp
numbers, else nil."
  (let ((re (disk-real ($realpart c)))
        (im (disk-real ($imagpart c))))
    (and re im (list re im))))

(defun make-max-disk (c r)
  "The disk noun with center C and radius R (Maxima values), after checking
them: C a real or complex number, R a real number >= 0."
  (unless (disk-center c)
    (merror "~M: the center must be a real or complex number (integer, rational or float parts), such as 1+%i; found ~M"
            *disk-verb* c))
  (let ((rr (disk-real r)))
    (unless (and rr (>= rr 0))
      (merror "~M: the radius must be a real number >= 0 (integer, rational or float); found ~M"
              *disk-verb* r)))
  (list (list *disk-noun* 'simp) c r))

;;; disk(c, r) typed.  $disk under the default name.
(setf (symbol-function *disk-verb*)
      (lambda (&rest args)
        (unless (= (length args) 2)
          (merror "~M: expected ~M(center, radius), but got ~M arguments"
                  *disk-verb* *disk-verb* (length args)))
        (make-max-disk (first args) (second args))))

(defun max-to-circle (e)
  "The Maxima disk, or number, E as a cpx-circle; the empty interval is nil.
Anything else is an error."
  (cond ((empty-value-p e) nil)
        ((disk-p e)
         (let ((c (disk-center (second e)))
               (r (disk-real (third e))))
           (unless (and c r (>= r 0) (null (cdddr e)))
             (merror "~M is not a disk ~M(center, radius)." e *disk-verb*))
           (make-cpx-circle :c (first c) :ci (second c) :r r)))
        ((disk-center e)
         (let ((c (disk-center e)))
           (make-cpx-circle :c (first c) :ci (second c) :r 0)))
        (t (merror "~M is not a disk ~M(center, radius) or a number." e *disk-verb*))))

(defun circle-number-to-max (x)
  "A number from imagine.lsp for Maxima.  A single-float (from abs on a complex
rational) becomes the same value as a double, which Maxima uses."
  (to-max (if (typep x 'single-float) (coerce x 'double-float) x)))

(defun circle-to-max (circle)
  "The cpx-circle CIRCLE as a Maxima disk; nil (no circle) is the empty
interval."
  (if (null circle)
      (empty-max)
      (list (list *disk-noun* 'simp)
            (add (circle-number-to-max (cpx-circle-c circle))
                 (mul '$%i (circle-number-to-max (cpx-circle-ci circle))))
            (circle-number-to-max (cpx-circle-r circle)))))

;;; disk_add, disk_sub, disk_mult, disk_div (two arguments) and disk_recip
;;; (one), under the default name.
(dolist (f '(("_add" circle-add 2) ("_sub" circle-sub 2) ("_mult" circle-mult 2)
             ("_div" circle-div 2) ("_recip" circle-recip 1)))
  (destructuring-bind (suffix fn n) f
    (setf (symbol-function (disk-symbol "$" suffix))
          (if (= n 2)
              (lambda (a b)
                (circle-to-max (funcall fn (max-to-circle a) (max-to-circle b))))
              (lambda (a)
                (circle-to-max (funcall fn (max-to-circle a))))))))
