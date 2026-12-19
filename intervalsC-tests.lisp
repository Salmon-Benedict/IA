;;; Tests for intervalsC.lisp beyond the ITF1788 suite (which itl-1788.lisp
;;; runs): text output, exact text, and the interchange encoding.
;;; Run:  sbcl --script intervalsC-tests.lisp
;;; Written by Claude (an AI).

(load (merge-pathnames "intervalsC.lisp" *load-truename*))

(defvar *ok* 0)
(defvar *bad* 0)
(defun check (name got want)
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

(format t "~d ok, ~d FAIL~%" *ok* *bad*)
