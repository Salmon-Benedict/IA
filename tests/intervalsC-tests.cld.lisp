;;; Tests for intervalsC.cld.lisp beyond the ITF1788 suite (which itl-1788.cld.lisp
;;; runs): text output, exact text, and the interchange encoding.
;;; Run:  sbcl --script intervalsC-tests.cld.lisp
;;; Written by Claude (an AI).

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))

(defvar *ok* 0)
(defvar *bad* 0)
(defmacro check (name got want)
  "An error while computing GOT is reported as a FAIL, and the run goes on."
  `(check-result ,name
                 (handler-case ,got (error (e) (format nil "ERROR: ~a" e)))
                 ,want))

(defun check-result (name got want)
  "Count the check NAME as passed if GOT equals WANT, else as failed, and
report it."
  (if (equal got want)
      (incf *ok*)
      (progn (incf *bad*) (format t "FAIL ~a~%  got  ~s~%  want ~s~%" name got want))))

(defun contains-p (outer lo hi)
  "Does the interval OUTER (lo hi) contain [lo, hi]? (exact comparison)"
  (and outer (x<= (ex (first outer)) (ex lo)) (x<= (ex hi) (ex (second outer)))))

;;; interval to text
(check "text 1/3"        (interval-to-text 1/3 2/3 :digits 5) "[0.33333, 0.66667]")
(check "text ints"       (interval-to-text 1 200) "[1, 200]")
(check "text inf"        (interval-to-text 1 'inf) "[1, Inf]")
(check "text empty"      (interval-to-text nil nil) "[empty]")
(check "text entire"     (interval-to-text 'minf 'inf) "[entire]")
(check "text dec"        (interval-to-text 1 2 :dec 'com) "[1, 2]_com")
(check "text nai"        (interval-to-text nil nil :dec 'ill) "[nai]")
;; the double 2d300 is a little above 2*10^300, so rounding up gives 2.01e300
(check "text big"        (interval-to-text 1d300 2d300 :digits 3) "[1e300, 2.01e300]")
(check "text small"      (interval-to-text 1/3000000000 1/1000000000 :digits 3)
                         "[3.33e-10, 1e-9]")
(check "text carry"      (interval-to-text 9.996 9.996 :digits 3) "[9.99, 10]")
(check "text negative"   (interval-to-text -2/3 -1/3 :digits 4) "[-0.6667, -0.3333]")
(check "uncertain"       (interval-to-text 3.55d0 3.57d0 :form :uncertain :digits 3) "3.56?2")
(check "uncertain exact" (interval-to-text 2 2 :form :uncertain) "2?0")

;; outward: text-to-interval of the text contains the interval, for random
;; doubles and digit counts
(let ((state (sb-ext:seed-random-state 1788)) (bad 0))
  (dotimes (i 3000)
    (let* ((a (* (- (random 2d0 state) 1d0) (expt 10d0 (- (random 40 state) 20))))
           (b (+ a (abs (* a (random 1d-3 state)))))
           (digits (+ 1 (random 17 state)))
           (form (if (zerop (random 2 state)) :inf-sup :uncertain)))
      (unless (contains-p (text-to-interval (interval-to-text a b :digits digits :form form)) a b)
        (incf bad))))
  (check "text contains, 3000 random" bad 0))

;;; exact text: reads back to the very same interval
(check "exact double"    (interval-to-exact 1.2345d0 1.2345000000000002d0)
                         "[0x1.3c083126e978dp+0,0x1.3c083126e978ep+0]")
(check "exact ratio"     (interval-to-exact 1/3 2) "[1/3,2]")
(check "exact power of 2" (interval-to-exact 0.5d0 1d0) "[0x1p-1,0x1p+0]")
(check "exact back"      (exact-to-interval "[1/3,2]") '(1/3 2))
(check "exact dec"       (exact-to-interval "[0x1p-1,1]_def") '(0.5d0 1 def))
(check "exact empty"     (exact-to-interval "[empty]") nil)
(check "exact not text"  (exact-to-interval "3.56?1") nil)
(let ((state (sb-ext:seed-random-state 17)) (bad 0))
  (dotimes (i 3000)
    (let* ((a (case (random 4 state)
                (0 (* (- (random 2d0 state) 1d0) (expt 2d0 (- (random 2000 state) 1000))))
                (1 (scale-float (cl:float (random 1000 state) 1d0) -1074))   ; subnormal
                (2 (/ (- (random 2001 state) 1000) (1+ (random 999 state))))
                (t (random 100 state))))
           (b (if (rationalp a) (+ a 1/7) (+ (abs a) a 1d0)))
           (b (if (< (ex b) (ex a)) a b))
           (back (exact-to-interval (interval-to-exact a b))))
      (unless (and (eql (first back) a) (eql (second back) b)) (incf bad))))
  (check "exact round trip, 3000 random" bad 0))

;;; interchange encoding
(check "encode 1 2"      (interval-encode 1d0 2d0)
                         '(#x3F #xF0 0 0 0 0 0 0 #x40 0 0 0 0 0 0 0))
(check "encode empty"    (interval-encode nil nil)
                         '(#x7F #xF0 0 0 0 0 0 0 #xFF #xF0 0 0 0 0 0 0))
(check "encode dec"      (car (last (interval-encode 1d0 2d0 'dac))) 12)
(check "decode empty"    (interval-decode (interval-encode nil nil)) nil)
(check "decode dec"      (interval-decode (interval-encode 1d0 'inf 'dac)) '(1d0 inf dac))
(check "encode 1/3 out"  (interval-decode (interval-encode 1/3 1/3))
                         (list (rat-double 1/3 'down) (rat-double 1/3 'up)))
(let ((state (sb-ext:seed-random-state 64)) (bad 0))
  (dotimes (i 3000)
    (let* ((a (if (zerop (random 3 state))
                  (scale-float (cl:float (random 100000 state) 1d0) -1074)
                  (* (- (random 2d0 state) 1d0) (expt 2d0 (- (random 2040 state) 1020)))))
           (b (+ (abs a) 1d0)))
      (unless (equal (interval-decode (interval-encode a b)) (list a b)) (incf bad))))
  (check "encode round trip, 3000 random" bad 0))
;; the encoding agrees with SBCL's own bits for doubles
(let ((state (sb-ext:seed-random-state 5)) (bad 0))
  (dotimes (i 2000)
    (let* ((x (* (if (zerop (random 2 state)) 1 -1)
                 (scale-float (+ 1d0 (random 1d0 state)) (- (random 2097 state) 1074))))
           (sbcl (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits x)) 32)
                         (sb-kernel:double-float-low-bits x))))
      (unless (= (double-bits x) sbcl) (incf bad))))
  (check "bits agree with SBCL, 2000 random" bad 0))

;;; Found in the line-by-line review of 2026-12-18: one check per fixed error

(check "tan of an exact end near a pole" (first (interval-tan 1 (first (interval-pi-over-2 40))))
       (first (interval-tan 1 1)))
(check "rsqrt 1/9 is exactly 3" (interval-rsqrt 1/9 1/9) '(3 3))
(check "sqrt 4/9 is exactly 2/3" (interval-sqrt 4/9 4/9) '(2/3 2/3))
(check "exact double power" (interval-pow (expt 2d0 512) (expt 2d0 512) (/ 1023d0 512) (/ 1023d0 512))
       (list (expt 2d0 1023) (expt 2d0 1023)))
(check "sinRev at large x" (interval-sin-rev 1/2 1/2 1d30 2d30) '(1d30 2d30))
(check "cosRev at large x" (interval-cos-rev 0.5d0 0.6d0 1d30 2d30) '(1d30 2d30))
(check "pownRev: 0 only approached" (interval-pown-rev 1 'inf -2 0 0) nil)
(check "pownRev odd: 0 only approached" (interval-pown-rev 1 'inf -1 -5 0) nil)
(check "mulRev: 0 only approached" (interval-mul-rev 1 'inf 1 2 'minf 0) nil)
(check "mulRev: 0 attained" (interval-mul-rev 1 'inf 0 2 'minf 0) '(0 0))
(check "powRev1 below the doubles is not empty"
       (interval-pow-rev1 3/2 3/2 (expt 3 -2000) (expt 3 -2000) 0 (expt 2 -1500))
       (list 0d0 least-positive-double-float))
(check "{0}^[-1,0]" (interval-interval-tight 0 0 -1 0) nil)
(check "{0}^[-1,2]" (interval-interval-tight 0 0 -1 2) '(0 0))
(check "exact text: reversed" (exact-to-interval "[2,1]") nil)
(check "exact text: unbounded com" (exact-to-interval "[1,inf]_com") (nai))
(check "exact text: ill" (exact-to-interval "[1,2]_ill") (nai))
(check "exact text: hex wider than a double stays exact"
       (exact-to-interval "[0x1.00000000000001p0]")
       (let ((q (1+ (expt 2 -56)))) (list q q)))
(dolist (bad '("[0x-1p0]" "[1/-2]" "1/2?" "0x10?1" "[2,1]" "[0x.p1]"))
  (check (format nil "bad text ~a" bad) (text-to-interval bad) nil))
(check "enormous exponent" (text-to-interval "[1e99999999]")
       (list most-positive-double-float 'inf))
(check "decode NaN" (interval-decode (append (octets #x7FF8000000000000 8) (octets #x7FF8000000000000 8))) nil)
(check "decode reversed" (interval-decode (append (octets (double-bits 2d0) 8) (octets (double-bits 1d0) 8))) nil)
(check "decode bad decoration" (interval-decode (append (interval-encode 1d0 2d0) '(5))) (nai))
(check "decode wrong length" (interval-decode '(1 2 3)) nil)
(check "float infinity as an end" (interval-from-nums 1d0 sb-ext:double-float-positive-infinity) '(1d0 inf))
(check "float in, doubles out" (list (interval-abs -1d0 2d0) (first (interval-exp 'minf 1d0))) '((0d0 2d0) 0d0))
(check "dot of unequal lists" (interval-dot '(1 2) '(1)) 'nan)
(check "cancelMinus of reversed ends" (interval-cancel-minus 2 1 0 0) nil)
(check "powRev1, a point exponent, is quick"
       (let ((start (get-internal-real-time)))
         (interval-pow-rev1 3/2 3/2 2 2)
         (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))
       t)

;;; A reverse operation must give back x: for random x in X, with f(x) in C,
;;; fRev(C, X) contains x.  C is f(x) itself, or that widened on one side.

(defun random-x (state)
  "A random nonzero double for the tests: moderate, tiny or huge, of either
sign, or a whole number."
  (let ((x (case (random 4 state)
             (0 (- (random 20d0 state) 10))
             (1 (scale-float (- (random 2d0 state) 1) (- (random 120 state) 60)))
             (2 (float (- (random 41 state) 20) 1d0))
             (t (* (- (random 2d0 state) 1) (expt 10d0 (random 40 state)))))))
    (if (zerop x) 1d0 x)))

(let ((state (sb-ext:seed-random-state 1788)) (tried 0) (missed nil))
  (flet ((try (name x fwd rev)
           (let ((c (funcall fwd x)))
             (when c
               (destructuring-bind (lo hi) c
                 (when (zerop (random 2 state))
                   (if (zerop (random 2 state)) (setf lo 'minf) (setf hi 'inf)))
                 (let* ((w (abs (* x (random 1d0 state))))
                        (r (funcall rev lo hi (- x w) (+ x w))))
                   (incf tried)
                   (unless (and r (interval-member-p x (first r) (second r)))
                     (push (list name x lo hi r) missed))))))))
    (dotimes (i 60)
      (loop for (name fwd rev) in
            (list (list "sin" #'interval-sin #'interval-sin-rev)
                  (list "cos" #'interval-cos #'interval-cos-rev)
                  (list "tan" #'interval-tan #'interval-tan-rev)
                  (list "abs" #'interval-abs #'interval-abs-rev)
                  (list "sqr" #'interval-sqr #'interval-sqr-rev)
                  (list "cosh" #'interval-cosh #'interval-cosh-rev))
            do (try name (random-x state) (lambda (x) (funcall fwd x x)) rev))
      (let ((n (- (random 13 state) 6)) (x (random-x state)) (y (random-x state)))
        (try "pown" x (lambda (x) (interval-pown x x n))
             (lambda (c1 c2 a b) (interval-pown-rev c1 c2 n a b)))
        (try "mul" x (lambda (x) (interval-multiply x x y y))
             (lambda (c1 c2 a b) (interval-mul-rev y y c1 c2 a b)))
        (try "pow 1" (abs x) (lambda (x) (interval-pow x x y y))
             (lambda (c1 c2 a b) (interval-pow-rev1 y y c1 c2 a b)))
        (try "pow 2" x (lambda (x) (interval-pow (abs y) (abs y) x x))
             (lambda (c1 c2 a b) (interval-pow-rev2 (abs y) (abs y) c1 c2 a b))))))
  (check (format nil "reverse operations give back x (~a cases)" tried)
         (subseq missed 0 (min 3 (length missed))) nil))

;; point-simplify: the number for a single point (the float end, if any),
;; otherwise the interval (a b); empty stays nil.
(dolist (c '(((1 1) 1) ((-1 -1) -1) ((1/3 1/3) 1/3) ((0.5d0 0.5d0) 0.5d0)
             ((1 1.0d0) 1.0d0) ((1.0d0 1) 1.0d0) ((-0.0d0 0.0d0) 0.0d0)
             ((1 2) (1 2)) ((1/10 0.1d0) (1/10 0.1d0)) ((1 inf) (1 inf))
             ((minf inf) (minf inf)) ((nil nil) nil)))
  (check (format nil "point-simplify ~s" (first c))
         (apply #'point-simplify (first c)) (second c)))

;; The interval ops take intervals as ends or as lists, with the same answer;
;; nil in the list form is empty.
(dolist (c '((interval-add (1 2) (3 4)) (interval-sub (0.1d0 0.1d0) (0.2d0 0.3d0))
             (interval-multiply (-1 2) (3 inf)) (interval-div (1 2) (-1 4))
             (interval-sqrt (1 4)) (interval-sin (0 1)) (interval-fma (1 2) (3 4) (5 6))
             (interval-add nil (3 4)) (interval-add (2 1) (3 4))))
  (check (format nil "list form ~s" c)
         (apply (first c) (rest c))
         (apply (first c) (loop for x in (rest c)
                                append (if x x (list nil nil))))))
(check "list form: wrong argument is an error"
       (handler-case (progn (interval-add 1 2) :no-error) (error () :error))
       :error)

(format t "~d ok, ~d FAIL~%" *ok* *bad*)
