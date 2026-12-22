;;; Tests for imagine.lsp (complex rectangles).
;;; Run from this folder:  sbcl --script imagine-tests.cld.lisp
;;; Written by Claude (an AI).
;;;
;;; A rectangle is written here as two lists, ((lo hi) (lo hi)): the real
;;; part, then the imaginary part.  nil is the empty rectangle.

;; the library's harmless warnings while loading are hidden
(let ((*error-output* (make-broadcast-stream)))
  (load (merge-pathnames "imagine.lsp" *load-truename*)))

(defvar *ok* 0)
(defvar *bad* 0)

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
  (and (consp parts)
       (<= (first (first parts))  (realpart z) (second (first parts)))
       (<= (first (second parts)) (imagpart z) (second (second parts)))))

(defun count-misses (rect-fn number-fn cases)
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

(format t "~%~d ok, ~d FAIL~%" *ok* *bad*)
