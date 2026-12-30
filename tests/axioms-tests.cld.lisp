#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Tests of Stewart Breier's axiom checks (SJB-code/axioms.lsp): each check is
run on many random intervals of several kinds, and the result compared with
what interval arithmetic says about that law (see Alefeld & Claudio 1998,
and Moore, Kearfott & Cloud 2009, ch. 4).
Run from this directory:
  sbcl --noinform --non-interactive --load axioms-tests.cld.lisp
Written by Claude (an AI) for Stewart Breier's interval package.
|#

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))
(load (merge-pathnames "../SJB-code/axioms.lsp" *load-truename*))

(defparameter *cases* 1000
  "Random cases for each law and each kind of interval.")

(defvar *state* (sb-ext:seed-random-state 1788)
  "A fixed seed, so that a failure can be run again exactly.")

;;; Random intervals, as lists (lo hi), or nil for the empty interval.

(defun random-rational ()
  "A rational between -20 and 20 with a denominator up to 12."
  (/ (- (random 481 *state*) 240) (1+ (random 12 *state*))))

(defun random-double ()
  "A double between -10 and 10, usually not exact in binary (such as 0.37)."
  (/ (- (random 2001 *state*) 1000) 100d0))

(defun sorted (a b)
  "The interval with ends A and B, the smaller first."
  (if (< a b) (list a b) (list b a)))

(defun random-interval (kind)
  "A random interval of KIND."
  (ecase kind
    (:integers (sorted (- (random 41 *state*) 20) (- (random 41 *state*) 20)))
    (:rationals (sorted (random-rational) (random-rational)))
    (:doubles (sorted (random-double) (random-double)))
    (:unbounded (case (random 3 *state*)
                  (0 (list 'minf (random-rational)))
                  (1 (list (random-rational) 'inf))
                  (2 (list 'minf 'inf))))
    (:points (let ((x (random-rational))) (list x x)))
    (:empty nil)))

(defun random-operands (kind n)
  "N random intervals of KIND.  For :empty, one of them (at random) is the
empty interval and the others have integer ends, so that each law is tried
with empty in every place."
  (if (eq kind :empty)
      (let ((e (random n *state*)))
        (loop for i below n collect (if (= i e) nil (random-interval :integers))))
      (loop repeat n collect (random-interval kind))))

(defun ends (intervals)
  "The ends of INTERVALS in one list, as the axiom checks take them; the empty
interval gives nil nil."
  (loop for x in intervals append (if x (list (first x) (second x)) (list nil nil))))

;;; The laws: the check, how many intervals it takes, and what interval
;;; arithmetic says for each kind: :holds (every case must pass) or :may-fail
;;; (rounding may break it; failures are counted, not errors).

(defparameter *kinds* '(:integers :rationals :doubles :unbounded :points :empty))

(defparameter *laws*
  '(("closure"       closure-int?           2 ())
    ("associativity" assoc-int?             3 (:doubles))
    ("commutativity" commut-int?            2 ())
    ("identity"      additive-identity-int? 1 ())
    ("inverse"       additive-inverse-int?  1 :inverse))
  "(name function operands may-fail-kinds).  For the inverse, :inverse means
it holds for points only, and fails for any other interval.")

(defvar *unexpected* 0)

(defun expected-p (law kind ok intervals)
  "Is the result OK (true or false) what interval arithmetic expects for LAW
on INTERVALS of KIND?"
  (let ((rule (fourth law)))
    (cond ((eq rule :inverse)
           ;; a + (-a) = 0 only when a is a point
           (let ((x (first intervals)))
             (eq (and ok t) (and x (equal (first x) (second x)) (realp (first x))))))
          ((member kind rule) t)        ; may fail: either answer is accepted
          (t ok))))

(defun run-law (law)
  "Run LAW on *CASES* random cases of each kind; print one line per kind."
  (destructuring-bind (name fn n rule) law
    (declare (ignore rule))
    (if (not (fboundp fn))
        (format t "~&~14a not defined in axioms.lsp (commented out?); skipped~%" name)
        (dolist (kind *kinds*)
          (let ((pass 0) (fail 0) (first-bad nil) (first-fail nil))
            (dotimes (i *cases*)
              (let* ((xs (random-operands kind n))
                     (ok (handler-case (apply fn (ends xs))
                           (error (e) (format nil "ERROR: ~a" e)))))
                (when (stringp ok)        ; an error is never expected
                  (setf first-bad (or first-bad (list xs ok)) ok nil))
                (if (eq ok nil) (incf fail) (incf pass))
                (when (and (not ok) (null first-fail)) (setf first-fail xs))
                (unless (and (not (stringp ok)) (expected-p law kind ok xs))
                  (setf first-bad (or first-bad (list xs ok))))))
            (format t "~&~14a ~10a ~5d pass ~5d fail  ~a~@[  e.g. ~a~]~%"
                    name kind pass fail
                    (if first-bad "UNEXPECTED" "as expected")
                    (let ((*print-pretty* nil))
                      (if first-bad (prin1-to-string first-bad)
                          (and (plusp fail) (prin1-to-string first-fail)))))
            (when first-bad (incf *unexpected*)))))))

;;; Each check must be able to say false: inputs it should reject.

(defvar *nil-ok* 0)
(defvar *nil-bad* 0)

(defmacro must-be-false (form)
  "FORM must give false; an error or a true result is reported."
  `(let ((r (handler-case ,form (error (e) (format nil "ERROR: ~a" e)))))
     (if (null r) (incf *nil-ok*) (incf *nil-bad*))
     (format t "~&  ~a ~s -> ~a~%" (if (null r) "ok  " "FAIL") ',form r)))

(format t "~&Axiom checks on ~d random cases per law and kind (seed 1788)~%~%" *cases*)
(format t "~&~14a ~10a ~10a ~10a  ~a~%" "law" "kind" "passed" "failed" "result")
(format t "~&~a~%" (make-string 72 :initial-element #\-))
(dolist (law *laws*) (run-law law))

(format t "~%Each check can say false:~%")
(must-be-false (interval? 3 1))
(must-be-false (interval? 'inf 'inf))
(must-be-false (interval? 'minf 'minf))
(must-be-false (equal-int? '(1 2) '(1 3)))
(must-be-false (assoc-int? 0.1d0 0.2d0 0.2d0 0.3d0 0.3d0 0.4d0))
(must-be-false (additive-identity-int? 3 1))
(must-be-false (additive-identity-int? 'x 'y))
(when (fboundp 'additive-inverse-int?)
  (must-be-false (additive-inverse-int? 1 2)))
;; Closure and commutativity cannot be made false with valid input: interval
;; addition is closed and commutative.  Only a wrong interval-add could.

(format t "~%~d laws and kinds unexpected; ~d of ~d false checks ok~%"
        *unexpected* *nil-ok* (+ *nil-ok* *nil-bad*))
