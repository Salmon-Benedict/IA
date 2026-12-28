;;; Tests for imagine.lsp (complex rectangles and circles).
;;; Run from this folder:  sbcl --script imagine-tests.cld.lisp
;;; Written by Claude (an AI).
;;;
;;; A rectangle is written here as two lists, ((lo hi) (lo hi)): the real
;;; part, then the imaginary part.  nil is the empty rectangle.

;; the library's harmless warnings while loading are hidden
(let ((*error-output* (make-broadcast-stream)))
  (load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))
  (load (merge-pathnames "../SJB-code/imagine.lsp" *load-truename*)))

(defvar *ok* 0)
(defvar *bad* 0)
(defvar *known* 0)

(defun rect (parts)
  "((lo hi) (lo hi)) as a cpx-rectangle; nil stays nil."
  (and parts (make-cpx-rectangle :n1 (first (first parts)) :n2 (second (first parts))
                                  :n1i (first (second parts)) :n2i (second (second parts)))))

(defun parts (r)
  "A cpx-rectangle as ((lo hi) (lo hi)); nil stays nil."
  (and r (list (list (cpx-rectangle-n1 r) (cpx-rectangle-n2 r))
               (list (cpx-rectangle-n1i r) (cpx-rectangle-n2i r)))))

(defun run (fn &rest rects)
  "The parts of FN's answer, or the text of the error it stopped with."
  (handler-case (parts (apply fn (mapcar #'rect rects)))
    (error (e) (format nil "ERROR: ~a" e))))

(defun check (name got want)
  "Count the check NAME as passed if GOT equals WANT, else as failed; on
failure, print both."
  (let ((ok (equal got want)))
    (if ok (incf *ok*) (incf *bad*))
    (format t "~:[FAIL~;ok  ~]  ~a~%" ok name)
    (unless ok (format t "        got  ~s~%        want ~s~%" got want))))

;;; rect-add: real parts add, imaginary parts add

(check "add: by hand"
       (run 'rect-add '((1 2) (3 4)) '((10 20) (30 40)))  '((11 22) (33 44)))
(check "add: points, (1+2i) + (3+4i) = 4+6i"
       (run 'rect-add '((1 1) (2 2)) '((3 3) (4 4)))      '((4 4) (6 6)))
(check "add: zero changes nothing"
       (run 'rect-add '((1 2) (3 4)) '((0 0) (0 0)))      '((1 2) (3 4)))
(check "add: negatives and fractions"
       (run 'rect-add '((-1 2) (-3 -1)) '((1/2 2/3) (0 5))) '((-1/2 8/3) (-3 4)))
(check "add: infinite ends"
       (run 'rect-add '((minf 2) (0 inf)) '((3 5) (1 1))) '((minf 7) (1 inf)))
(check "add: either order"
       (run 'rect-add '((10 20) (30 40)) '((1 2) (3 4)))  '((11 22) (33 44)))

;;; an empty part makes the whole answer empty
(check "add: empty real part"
       (run 'rect-add '(nil (3 4)) '((10 20) (30 40)))    nil)
(check "add: empty imaginary part"
       (run 'rect-add '((1 2) nil) '((10 20) (30 40)))    nil)
(check "add: reversed ends"
       (run 'rect-add '((2 1) (3 4)) '((10 20) (30 40)))  nil)
(check "add: first rectangle empty"
       (run 'rect-add nil '((10 20) (30 40)))             nil)
(check "add: second rectangle empty"
       (run 'rect-add '((1 2) (3 4)) nil)                 nil)

;;; Containment: take a complex number from each rectangle and add them with
;;; Lisp's own +.  The sum must lie inside the rectangle rect-add gives.
(defun random-part (state)
  (let ((a (- (random 41 state) 20)))
    (list a (+ a (random 10 state)))))

(defun random-in (part state)
  "A random fraction in the interval PART."
  (+ (first part) (* (- (second part) (first part)) (/ (random 13 state) 12))))

(defun inside-p (z parts)
  "Is the complex number Z inside the rectangle PARTS, ((re-lo re-hi) (im-lo
im-hi))? False when PARTS is empty."
  (and (consp parts)
       (<= (first (first parts))  (realpart z) (second (first parts)))
       (<= (first (second parts)) (imagpart z) (second (second parts)))))

(defun count-misses (rect-fn number-fn cases)
  "Check RECT-FN against NUMBER-FN on CASES random rectangle pairs (seeded, so
repeatable): for complex numbers z and w picked inside the two rectangles,
NUMBER-FN(z, w) must lie inside RECT-FN's rectangle. Returns how many times
it did not."
  (let ((state (sb-ext:seed-random-state 1)) (misses 0))
    (dotimes (k cases misses)
      (let* ((r (list (random-part state) (random-part state)))
             (s (list (random-part state) (random-part state)))
             (z (complex (random-in (first r) state) (random-in (second r) state)))
             (w (complex (random-in (first s) state) (random-in (second s) state))))
        (unless (inside-p (funcall number-fn z w) (run rect-fn r s))
          (incf misses))))))

(check "add: 1000 random sums land inside (misses)"
       (count-misses 'rect-add #'+ 1000) 0)

;;; rect-sub: low end minus the other's high end, high end minus its low end

(check "sub: by hand"
       (run 'rect-sub '((1 2) (3 4)) '((10 20) (30 40)))  '((-19 -8) (-37 -26)))
(check "sub: points, (5+7i) - (3+4i) = 2+3i"
       (run 'rect-sub '((5 5) (7 7)) '((3 3) (4 4)))      '((2 2) (3 3)))
(check "sub: zero changes nothing"
       (run 'rect-sub '((1 2) (3 4)) '((0 0) (0 0)))      '((1 2) (3 4)))
(check "sub: r - r is not zero"
       (run 'rect-sub '((1 2) (3 4)) '((1 2) (3 4)))      '((-1 1) (-1 1)))
(check "sub: infinite ends"
       (run 'rect-sub '((minf 2) (0 inf)) '((3 5) (1 1))) '((minf -1) (-1 inf)))
(check "sub: empty part"
       (run 'rect-sub '((1 2) (3 4)) '((10 20) nil))      nil)
(check "sub: empty rectangle"
       (run 'rect-sub nil '((1 2) (3 4)))                 nil)
(check "sub: 1000 random differences land inside (misses)"
       (count-misses 'rect-sub #'- 1000) 0)

;;; rect-mult: (x1 + i y1)(x2 + i y2) = (x1 x2 - y1 y2) + i (x1 y2 + y1 x2)

(check "mult: points, (1+2i)(3+4i) = -5+10i"
       (run 'rect-mult '((1 1) (2 2)) '((3 3) (4 4)))     '((-5 -5) (10 10)))
(check "mult: i * i = -1"
       (run 'rect-mult '((0 0) (1 1)) '((0 0) (1 1)))     '((-1 -1) (0 0)))
(check "mult: one changes nothing"
       (run 'rect-mult '((1 2) (3 4)) '((1 1) (0 0)))     '((1 2) (3 4)))
(check "mult: [1,2]+i[1,2] times itself"
       (run 'rect-mult '((1 2) (1 2)) '((1 2) (1 2)))     '((-3 3) (2 8)))
(check "mult: [1,2]+i[1,2] times 1+i (turned, so wider)"
       (run 'rect-mult '((1 2) (1 2)) '((1 1) (1 1)))     '((-1 1) (2 4)))
(check "mult: either order"
       (run 'rect-mult '((1 1) (1 1)) '((1 2) (1 2)))     '((-1 1) (2 4)))
(check "mult: infinite end"
       (run 'rect-mult '((1 inf) (0 0)) '((2 3) (0 0)))   '((2 inf) (0 0)))
(check "mult: empty part"
       (run 'rect-mult '((1 2) nil) '((1 2) (3 4)))       nil)
(check "mult: empty rectangle"
       (run 'rect-mult '((1 2) (3 4)) nil)                nil)
(check "mult: 1000 random products land inside (misses)"
       (count-misses 'rect-mult #'* 1000) 0)

;;; ---------------------------------------------------------------------
;;; Circles (disks).  A circle is written here as (c ci r): center c + i ci,
;;; radius r.  nil is no circle (from dividing by a circle that contains 0).

(defun circ (l)
  "(c ci r) as a cpx-circle; nil stays nil."
  (and l (make-cpx-circle :c (first l) :ci (second l) :r (third l))))

(defun circ-parts (z)
  "A cpx-circle as (c ci r); nil stays nil."
  (and z (list (cpx-circle-c z) (cpx-circle-ci z) (cpx-circle-r z))))

(defun crun (fn &rest circles)
  "The parts of FN's answer, or the text of the error it stopped with."
  (handler-case (circ-parts (apply fn (mapcar #'circ circles)))
    (error (e) (format nil "ERROR: ~a" e))))

(defun near (got want)
  "GOT is (c ci r) with exact c, ci and a float r within 1e-6 of WANT's r."
  (and (consp got) (equal (subseq got 0 2) (subseq want 0 2))
       (< (abs (- (third got) (third want))) 1d-6)))

(defun known (name got want)
  "A known problem: reported, not counted as a failure."
  (if (equal got want)
      (progn (incf *ok*) (format t "ok    ~a (known problem fixed?)~%" name))
      (progn (incf *known*)
             (format t "known ~a~%        got  ~s~%        want ~s~%" name got want))))

(defun random-point-in (l state)
  "An exact rational point (x . y) inside the circle (c ci r)."
  (destructuring-bind (c ci r) l
    (loop (let ((x (* r (- (/ (random 2001 state) 1000) 1)))
                (y (* r (- (/ (random 2001 state) 1000) 1))))
            (when (<= (+ (* x x) (* y y)) (* r r))
              (return (cons (+ c x) (+ ci y))))))))

(defun random-circle (state)
  "A random circle (center-re center-im radius): center parts from -5 to 5 and
radius from 0 to 3, in steps of 1/4."
  (list (- (/ (random 41 state) 4) 5) (- (/ (random 41 state) 4) 5)
        (/ (random 13 state) 4)))

(defun in-circle-p (z l)
  "Is the complex number Z inside the circle (c ci r)?  Exact: r is made rational."
  (and l (let ((dx (- (realpart z) (first l))) (dy (- (imagpart z) (second l)))
               (r (rational (third l))))
           (<= (+ (* dx dx) (* dy dy)) (* r r)))))

(defun circle-misses (circle-fn number-fn cases &key (keep (constantly t)))
  "Pick random circles A and B and a point in each; count the results of
NUMBER-FN on the points that land outside CIRCLE-FN's circle."
  (let ((state (sb-ext:seed-random-state 2)) (misses 0))
    (dotimes (k cases misses)
      (let ((a (random-circle state)) (b (random-circle state)))
        (when (funcall keep b)
          (let* ((p (random-point-in a state)) (q (random-point-in b state))
                 (z (complex (car p) (cdr p))) (w (complex (car q) (cdr q))))
            (unless (in-circle-p (funcall number-fn z w) (crun circle-fn a b))
              (incf misses))))))))

(defun clear-of-zero (l)
  "Does the circle L, (center-re center-im radius), leave out 0?"
  (> (+ (* (first l) (first l)) (* (second l) (second l))) (* (third l) (third l))))

;;; circle-add, circle-sub: centers add or subtract; radii always add

(check "circle add: {1+i; 1} + {2; 1} = {3+i; 2}"
       (crun 'circle-add '(1 1 1) '(2 0 1))          '(3 1 2))
(check "circle add: fractions stay exact"
       (crun 'circle-add '(1/2 -1/3 1/4) '(1/4 1 1/4)) '(3/4 2/3 1/2))
(check "circle add: 1000 random sums land inside (misses)"
       (circle-misses 'circle-add #'+ 1000) 0)
(check "circle sub: {1+i; 1} - {2; 1} = {-1+i; 2}"
       (crun 'circle-sub '(1 1 1) '(2 0 1))          '(-1 1 2))
(check "circle sub: A - A is not a point (radius 2r)"
       (crun 'circle-sub '(3 4 1) '(3 4 1))          '(0 0 2))
(check "circle sub: 1000 random differences land inside (misses)"
       (circle-misses 'circle-sub #'- 1000) 0)

;;; circle-mult: {c1 c2; |c1| r2 + |c2| r1 + r1 r2}

(check "circle mult: {1+i; 1}{2; 1} = {2+2i; 3+sqrt 2}"
       (near (crun 'circle-mult '(1 1 1) '(2 0 1)) (list 2 2 (+ 3 (sqrt 2d0)))) t)
(check "circle mult: {4+3i; 1}{1; 0} = {4+3i; 1}"
       (near (crun 'circle-mult '(4 3 1) '(1 0 0)) '(4 3 1)) t)
(check "circle mult: {1/2-i; 1/4}{i; 1/2} = {1+i/2; sqrt5/4 + 3/8}"
       (near (crun 'circle-mult '(1/2 -1 1/4) '(0 1 1/2)) (list 1 1/2 (+ (/ (sqrt 5d0) 4) 3/8))) t)
(check "circle mult: real centers stay exact, {2; 1}{2/3; 1/3} = {4/3; 5/3}"
       (crun 'circle-mult '(2 0 1) '(2/3 0 1/3))     '(4/3 0 5/3))
(check "circle mult: times i turns without growing"
       (near (crun 'circle-mult '(2 2 1) '(0 1 0)) '(-2 2 1)) t)
(check "circle mult: results can be multiplied again"
       (near (circ-parts (circle-mult (circle-mult (circ '(1 1 1)) (circ '(2 0 1))) (circ '(0 1 0))))
             (list -2 2 (+ 3 (sqrt 2d0)))) t)
(check "circle mult: 1000 random products land inside (misses)"
       (circle-misses 'circle-mult #'* 1000) 0)

;;; circle-recip: 1/{c; r} = {conj(c)/d; r/d}, d = |c|^2 - r^2 > 0

(check "circle recip: 1/{2; 1} = {2/3; 1/3}, which is 1/[1,3] = [1/3,1]"
       (crun 'circle-recip '(2 0 1))                 '(2/3 0 1/3))
(check "circle recip: 1/{i; 1/2} = {-4i/3; 2/3}"
       (crun 'circle-recip '(0 1 1/2))               '(0 -4/3 2/3))
(check "circle recip: a point, 1/(3+4i) = 3/25 - 4i/25"
       (crun 'circle-recip '(3 4 0))                 '(3/25 -4/25 0))
(check "circle recip: touching 0 gives nil"
       (crun 'circle-recip '(1 0 1))                 nil)
(check "circle recip: containing 0 gives nil"
       (crun 'circle-recip '(0 0 1))                 nil)
(check "circle recip: 1000 random reciprocals land inside (misses)"
       (circle-misses (lambda (a b) (declare (ignore a)) (circle-recip b))
                      (lambda (z w) (declare (ignore z)) (/ w)) 1000 :keep #'clear-of-zero) 0)

;;; circle-div: A / B = A * (1/B)

(check "circle div: {1+i; 1}/{2; 1} = {2/3 + 2i/3; 1 + sqrt2/3}"
       (near (crun 'circle-div '(1 1 1) '(2 0 1)) (list 2/3 2/3 (+ 1 (/ (sqrt 2d0) 3)))) t)
(check "circle div: a point by itself is 1"
       (near (crun 'circle-div '(3 4 0) '(3 4 0)) '(1 0 0)) t)
(check "circle div: by a circle containing 0 gives nil"
       (crun 'circle-div '(1 1 1) '(1 0 1))          nil)
(check "circle div: nil in, nil out"
       (list (crun 'circle-div nil '(2 0 1)) (crun 'circle-div '(2 0 1) nil)) '(nil nil))
(check "circle div: B * (1/B) contains 1"
       (in-circle-p 1 (circ-parts (circle-mult (circ '(2 0 1)) (circle-recip (circ '(2 0 1)))))) t)
(check "circle div: 1000 random quotients land inside (misses)"
       (circle-misses 'circle-div #'/ 1000 :keep #'clear-of-zero) 0)

;;; nil in, nil out: every circle operation passes no-circle along

(check "circle add, sub, mult: nil in, nil out"
       (loop for f in '(circle-add circle-sub circle-mult)
             collect (list (crun f nil '(2 0 1)) (crun f '(2 0 1) nil) (crun f nil nil)))
       '((nil nil nil) (nil nil nil) (nil nil nil)))
(check "circle recip: nil in, nil out"
       (crun 'circle-recip nil)                      nil)
(check "circle chain: {1; 1} + 1/{0; 1} is nil, not an error"
       (handler-case (circ-parts (circle-add (circ '(1 0 1)) (circle-recip (circ '(0 0 1)))))
         (error (e) (format nil "ERROR: ~a" e)))
       nil)

;;; |c| rounded up (abs-up, 2026-12-25).  Before, |c| was computed with abs,
;;; which rounds to the nearest single-float, sometimes down: {1+i; 0}{0; 1}
;;; must contain 1+i, which is sqrt 2 from 0, but the radius came out
;;; 1.4142135 < sqrt 2.

(check "circle mult: {1+i; 0}{0; 1} contains 1+i (|c| rounded up)"
       (in-circle-p #C(1 1) (crun 'circle-mult '(1 1 0) '(0 0 1))) t)
(check "circle mult: |3+4i| is exactly 5, so {3+4i; 1}{1; 1} has radius 7"
       (crun 'circle-mult '(3 4 1) '(1 0 1))          '(3 4 7))

;;; Known problem: a center with float parts.  abs-up squares and adds the
;;; floats (already rounded), and perfect-square-p refuses the float sum.

(known "circle mult: a float center, {0.5+0.25i; 0}{1; 1}"
       (and (consp (crun 'circle-mult '(0.5d0 0.25d0 0) '(1 0 1))) t) t)

(format t "~%~d ok, ~d FAIL, ~d known problems~%" *ok* *bad* *known*)
