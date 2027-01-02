;;; Tests for the hardware rounding switch in intervalsC.cld.lisp (SBCL only).
;;; Written by Claude (an AI).
;;; Run from this folder:  sbcl --script hw-rounding-tests.cld.lisp [n]
;;; n: random cases per operation (default 200000).
;;;
;;; 1. the switch turns on (its self-test passes)
;;; 2. off and on give the same ends for add, sub, mult, div and sqrt on
;;;    random intervals: finite doubles of every size, plus ends that must
;;;    take the exact path (rationals, inf, minf, 0 in a divisor)
;;; 3. the compiled hardware functions have no negated or fused multiply
;;;    (FNMUL, FNMADD, FNMSUB, FMADD, FMSUB) and no FNEG, which would round
;;;    the low end the wrong way (see the note in intervalsC.cld.lisp)
;;; 4. the caller's rounding mode comes back, also after an error
;;; 5. with the switch on, the hardware path is used (it is much faster)

(load (merge-pathnames "../Claude-code/intervalsC.cld.lisp" *load-truename*))

(defvar *ok* 0)
(defvar *fail* 0)
(defun hw-report (name pass &optional detail)
  (if pass (incf *ok*) (incf *fail*))
  (format t "~&~:[FAIL~;ok  ~]  ~a~@[  ~s~]~%" pass name (unless pass detail)))

(defparameter *n* (let ((a (second sb-ext:*posix-argv*))) (if a (parse-integer a) 200000)))

;; 1
(hw-report "the switch turns on" (eq (ia-hw-rounding t) t))

;; 2
(defun rand-end ()
  (let ((x (case (random 10)
             ((0 1 2) (- (random 200d0) 100d0))
             ((3 4) (scale-float (random 1d0) (- (random 2098) 1074)))
             (5 (scale-float (+ 1d0 (random 1d0)) (+ 1000 (random 23))))
             (6 (scale-float (+ 1d0 (random 1d0)) (- (random 100) 1074)))
             (7 (float (- (random 21) 10) 1d0))             ; whole numbers, 0
             (8 (/ (- (random 2001) 1000) (+ 1 (random 99)))) ; exact path
             (t (case (random 3) (0 'inf) (1 'minf) (t 0d0))))))
    (if (and (realp x) (zerop (random 2))) (- x) x)))
(defun rand-interval ()
  (let ((x (rand-end)) (y (rand-end)))
    (cond ((eq x 'inf) (list y x))                     ; (y inf) may be bad: skipped
          ((or (eq y 'minf) (eq x 'minf)) (list 'minf (if (eq x 'minf) y x)))
          ((eq y 'inf) (list x y))
          ((<= x y) (list x y))
          (t (list y x)))))

(defun same (p q)
  (and (= (length p) (length q))
       (every (lambda (u v) (or (eq u v) (and (numberp u) (numberp v) (= u v)
                                              (eq (floatp u) (floatp v)))))
              p q)))

(let ((*random-state* (sb-ext:seed-random-state 1788)))
  (dolist (op '(interval-add interval-sub interval-multiply interval-div interval-sqrt))
    (let ((bad 0) (first-bad nil) (fast 0))
      (dotimes (i *n*)
        (let* ((x (rand-interval)) (y (rand-interval))
               (args (if (eq op 'interval-sqrt) x (append x y)))
               (off (let ((*ia-hw-rounding* nil)) (ignore-errors (apply op args))))
               (on (let ((*ia-hw-rounding* t)) (ignore-errors (apply op args)))))
          (when (let ((*ia-hw-rounding* t)) (apply #'hw-doubles-p args)) (incf fast))
          (unless (same off on)
            (incf bad)
            (unless first-bad (setf first-bad (list args off on))))))
      (hw-report (format nil "~a: off = on, ~d cases (~d all finite doubles)" op *n* fast)
              (zerop bad) (list bad first-bad)))))

;; 3
(dolist (f '(hw-add hw-mul hw-div hw-sqrt))
  (let* ((text (with-output-to-string (*standard-output*) (disassemble f)))
         (hit (find-if (lambda (w) (search w text))
                       '("FNMUL" "FNMADD" "FNMSUB" "FMADD" "FMSUB" "FNEG"))))
    (hw-report (format nil "~a: no negated or fused multiply, no FNEG" f) (null hit) hit)))

;; 4
(let ((before (sb-vm:floating-point-modes)))
  (interval-multiply 1.1d0 2.2d0 3.3d0 4.4d0)
  (interval-sqrt 2d0 3d0)
  (hw-report "the rounding mode comes back" (= before (sb-vm:floating-point-modes)))
  (ignore-errors (with-hw-mode (*hw-up*) (error "inside")))
  (hw-report "the rounding mode comes back after an error"
          (= before (sb-vm:floating-point-modes))))

;; 5
(flet ((time-it (on)
         (let ((*ia-hw-rounding* on) (t0 (get-internal-real-time)))
           (dotimes (i 20000) (interval-multiply 1.1d0 2.2d0 -3.3d0 4.4d0))
           (- (get-internal-real-time) t0))))
  (time-it t) (time-it nil)
  (let ((on (time-it t)) (off (time-it nil)))
    (hw-report (format nil "the hardware path is used (on ~,1fx faster)" (/ off (max on 1)))
            (> off (* 5 on)))))

(ia-hw-rounding nil)
(format t "~&~d ok, ~d FAIL~%" *ok* *fail*)
