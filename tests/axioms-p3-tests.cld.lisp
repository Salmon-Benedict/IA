#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Stewart Breier's axiom checks (SJB-code/axioms.lsp) on prototype 3, in
Maxima: each interval is made as Maxima makes it (with its hidden tag),
Maxima's own simplifier simplifies the expression, and simp_intervals does
the interval arithmetic.  The results are then judged with the checks of
axioms.lsp (interval?, equal-int?, the subset test of
inclusion-monotonicity?), on random intervals of several kinds, and compared
with the library's tight sum (interval-add-tight), which is what
axioms-tests.cld.lisp tests.

Run from the IA folder (bare intervals, ia_decorations false):
  maxima --very-quiet --batch-string=':lisp (defparameter cl-user::*ia-way* :prototype-3)
    load("IAstart.cld.lisp")$
    load("tests/axioms-p3-tests.cld.lisp")$'
Written by Claude (an AI) for Stewart Breier's interval package.
|#

(in-package :maxima)

(unless (member $ia_way '($prototype_3 $prototype_3b))
  (error "axioms-p3-tests: load IAstart.cld.lisp with prototype 3 or 3b first (ia_way is ~a)"
         $ia_way))

(let ((*package* (find-package :maxima)))
  (load (merge-pathnames "../SJB-code/axioms.lsp" *load-truename*)))

(setf $ia_decorations nil)              ; bare intervals: (lo hi) to compare

(defparameter *p3-cases* 1000 "Random cases for each law and each kind.")
(defvar *p3-state* (sb-ext:seed-random-state 1788))

;;; Random intervals, as the library's (lo hi), or nil for the empty interval.
(defun p3-rational ()
  (/ (- (random 481 *p3-state*) 240) (1+ (random 12 *p3-state*))))
(defun p3-double () (/ (- (random 2001 *p3-state*) 1000) 100d0))
(defun p3-sorted (a b) (if (< a b) (list a b) (list b a)))

(defun p3-interval (kind)
  (ecase kind
    (:integers (p3-sorted (- (random 41 *p3-state*) 20) (- (random 41 *p3-state*) 20)))
    (:rationals (p3-sorted (p3-rational) (p3-rational)))
    (:doubles (p3-sorted (p3-double) (p3-double)))
    (:unbounded (case (random 3 *p3-state*)
                  (0 (list 'minf (p3-rational)))
                  (1 (list (p3-rational) 'inf))
                  (2 (list 'minf 'inf))))
    (:points (let ((x (p3-rational))) (list x x)))
    (:empty nil)))

(defun p3-operands (kind n)
  "N random intervals of KIND; for :empty, one of them (at random) is empty
and the others have integer ends."
  (if (eq kind :empty)
      (let ((e (random n *p3-state*)))
        (loop for i below n collect (if (= i e) nil (p3-interval :integers))))
      (loop repeat n collect (p3-interval kind))))

;;; Maxima's side.
(defun mx (p)
  "The library interval P as a Maxima interval, made as ia() makes one: with
a new hidden tag."
  (make-interval (first p) (second p)))

(defun m+ (x y) (list '(mplus) x y))
(defun m- (x y) (list '(mplus) x (list '(mtimes) -1 y)))

(defun p3 (e)
  "E as a user gets it: simplified by Maxima's own simplifier (as typed
input is), then simp_intervals.  The result as the library's (lo hi), nil for
the empty interval, or :not-an-interval."
  (let ((r ($simp_intervals (simplifya e nil))))
    (cond ((empty-form-p r) nil)
          ((or (interval-p r) (numberp (from-max r)))
           (let ((p (interval-pair r))) (if (first p) p nil)))
          (t :not-an-interval))))

(defun tight-sum (p q)
  "The library's tight sum of P and Q (nil for empty)."
  (let ((r (ia-call 'interval-add-tight (or p (list nil nil)) (or q (list nil nil)))))
    (if (first r) (list (first r) (second r)) nil)))

(defun same (p q)
  "Stewart's equal-int? on two results."
  (equal-int? p q))

(defun closed (p)
  "Stewart's interval? on a result: empty, or valid ends."
  (or (null p) (and (consp p) (interval? (first p) (second p)))))

(defun subset (small big)
  "small ⊆ big, as in Stewart's inclusion-monotonicity?: big low ≤ small low
and small high ≤ big high; the empty interval is a subset of everything."
  (or (null small)
      (and big (x<= (first big) (first small)) (x<= (second small) (second big)))))

(defun inside (big)
  "A random interval inside BIG (BIG bounded); nil for empty BIG."
  (when big
    (let* ((lo (first big)) (hi (second big)) (w (- hi lo))
           (u (+ lo (* w (/ (random 101 *p3-state*) 100))))
           (v (+ lo (* w (/ (random 101 *p3-state*) 100)))))
      ;; rounding can put a double end just outside BIG: keep it inside
      (flet ((in (e) (min hi (max lo (if (floatp lo) (float e 1d0) e)))))
        (p3-sorted (in u) (in v))))))

(defun zero-p (p)
  "Is the result the point 0?  Compared with =, since x - y for double
points gives 0.0, which equal-int? (equal) does not count as 0."
  (and (consp p) (realp (first p)) (= 0 (first p) (second p))))

;;; The laws: (name n test may-fail-kinds note).  TEST takes the random
;;; operands and gives true when the law holds for them.
(defparameter *p3-laws*
  (list
   (list "agrees w/ lib" 2 (lambda (x y) (equal (p3 (m+ (mx x) (mx y))) (tight-sum x y))) nil)
   (list "closure" 2 (lambda (x y) (closed (p3 (m+ (mx x) (mx y))))) nil)
   (list "commutativity" 2
         (lambda (x y) (let ((a (mx x)) (b (mx y))) (same (p3 (m+ a b)) (p3 (m+ b a))))) nil)
   (list "associativity" 3
         (lambda (x y z)
           ;; done in two steps, so that Maxima cannot make both one flat sum
           (let ((a (mx x)) (b (mx y)) (c (mx z)))
             (same (p3 (m+ (mx (p3 (m+ a b))) c)) (p3 (m+ a (mx (p3 (m+ b c))))))))
         '(:doubles))
   (list "identity" 1 (lambda (x) (same (p3 (m+ (mx x) 0)) x)) nil)
   (list "inverse, x-x" 1
         (lambda (x) (let ((a (mx x))) (zero-p (p3 (m- a a)))))
         '(:empty) "x - x is 0 for one interval x; empty gives 0 too (Maxima)")
   (list "inverse, x-y" 1
         (lambda (x) (zero-p (p3 (m- (mx x) (mx x)))))
         :points-only "two intervals made separately: 0 only for points")
   (list "inclusion" 2
         (lambda (big c)
           (let ((small (if (notevery #'realp big) big (inside big))))
             (subset (p3 (m+ (mx small) (mx c))) (p3 (m+ (mx big) (mx c))))))
         nil))
  "The laws checked on prototype 3.")

(defvar *p3-unexpected* 0)

(defun p3-run (law)
  (destructuring-bind (name n test rule &optional note) law
    (declare (ignore n))
    (when note (format t "~&  (~a: ~a)~%" name note))
    (dolist (kind '(:integers :rationals :doubles :unbounded :points :empty))
      (let ((pass 0) (fail 0) (bad nil))
        (dotimes (i *p3-cases*)
          (let* ((xs (p3-operands kind (second law)))
                 (ok (handler-case (apply test xs)
                       (error (e) (format nil "ERROR: ~a" e))))
                 (expected
                   (cond ((stringp ok) nil)
                         ((eq rule :points-only)
                          (let ((x (first xs)))
                            (eq (and ok t) (and x (equal (first x) (second x))
                                                (realp (first x)) t))))
                         ((member kind rule) t)
                         (t ok))))
            (if (and ok (not (stringp ok))) (incf pass) (incf fail))
            (unless expected (setf bad (or bad (list xs ok))))))
        (format t "~&~14a ~10a ~5d pass ~5d fail  ~a~@[  e.g. ~a~]~%"
                name kind pass fail (if bad "UNEXPECTED" "as expected")
                (and bad (let ((*print-pretty* nil)) (prin1-to-string bad))))
        (when bad (incf *p3-unexpected*))))))

(format t "~&Stewart's axioms on prototype 3: ~d random cases per law and kind (seed 1788)~%~%"
        *p3-cases*)
(format t "~&~14a ~10a ~10a ~10a  ~a~%" "law" "kind" "passed" "failed" "result")
(format t "~&~a~%" (make-string 72 :initial-element #\-))
(dolist (law *p3-laws*) (p3-run law))
(format t "~%~d laws and kinds unexpected~%" *p3-unexpected*)
(setf $ia_decorations t)
