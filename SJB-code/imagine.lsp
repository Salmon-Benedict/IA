(unless (fboundp 'interval-add-tight)
  (load (merge-pathnames "../Claude-code/intervalsC.cld.lisp" *load-truename*)))

(defstruct cpx-rectangle n1 n2 n1i n2i)
(defstruct cpx-circle c ci r)

(defun rect-add (ra rb)
;;; A + B = (A₁ + B₁) + i(A₂ + B₂) = (A1 + A2i) + (B1 + B2i)
(when (and ra rb) ; Are there 2 rectangles?

(let*
((a1 (cpx-rectangle-n1 ra)) (a2 (cpx-rectangle-n2 ra))
    (a1i (cpx-rectangle-n1i ra)) (a2i (cpx-rectangle-n2i ra))
    (b1 (cpx-rectangle-n1 rb)) (b2 (cpx-rectangle-n2 rb))
    (b1i (cpx-rectangle-n1i rb)) (b2i (cpx-rectangle-n2i rb))
    (rl (interval-add a1 a2 b1 b2)) (ig (interval-add a1i a2i b1i b2i)))
    
    (when (and rl ig) ; Are both non-empty rectangles?
    (make-cpx-rectangle :n1 (first rl) :n2 (second rl)
         :n1i (first ig) :n2i (second ig))))))


(defun rect-sub (ra rb)

;;; A - B = (A₁ - B₁) + i(A₂ - B₂) = (A1 + A2i) - (B1 + B2i)
(when (and ra rb) ; Are there 2 non-nil rectangles?

(let*
((a1 (cpx-rectangle-n1 ra)) (a2 (cpx-rectangle-n2 ra))
    (a1i (cpx-rectangle-n1i ra)) (a2i (cpx-rectangle-n2i ra))
    (b1 (cpx-rectangle-n1 rb)) (b2 (cpx-rectangle-n2 rb))
    (b1i (cpx-rectangle-n1i rb)) (b2i (cpx-rectangle-n2i rb))
    (rl (interval-sub a1 a2 b1 b2)) (ig (interval-sub a1i a2i b1i b2i)))
    
    (when (and rl ig) ; Are both non-empty rectangles?
    (make-cpx-rectangle :n1 (first rl) :n2 (second rl)
         :n1i (first ig) :n2i (second ig))))))

(defun rect-mult (ra rb)
;;; A*B = A1B1 - A2B2 + i(A1B2 + A2B1)

(when (and ra rb) ; Are there 2 non-nil rectangles?

(let*
    ((a1 (list (cpx-rectangle-n1 ra) (cpx-rectangle-n2 ra)))
    (a2 (list (cpx-rectangle-n1i ra) (cpx-rectangle-n2i ra)))
    (b1 (list (cpx-rectangle-n1 rb) (cpx-rectangle-n2 rb)))
    (b2 (list (cpx-rectangle-n1i rb) (cpx-rectangle-n2i rb)))

    (pr1 (interval-multiply (first a1) (second a1) (first b1) (second b1)))
    (pr2 (interval-multiply (first a2) (second a2)
        (first b2) (second b2)))
    (pig1 (interval-multiply (first a1) (second a1) (first b2) (second b2)))
    (pig2 (interval-multiply (first a2) (second a2) (first b1) (second b1)))
    
    (rl (interval-sub (first pr1) (second pr1) (first pr2) (second pr2)))
    (ig (interval-add (first pig1) (second pig1) (first pig2) (second pig2)))
    )

    (when (and rl ig) ; Are both non-empty rectangles?
    (make-cpx-rectangle :n1 (first rl) :n2 (second rl)
         :n1i (first ig) :n2i (second ig))))))
    

(defun rect-div (ra rb)
;;; A:B = (A1B1 + A2B2) / (B1^2 + B2^2) +
;;; i(A2B1 - A1B2)/(B1^2 + B2^2)

(when (and ra rb) ; Are both non-nil rectangles?

(let*
    ((a1 (list (cpx-rectangle-n1 ra) (cpx-rectangle-n2 ra)))
    (a2 (list (cpx-rectangle-n1i ra) (cpx-rectangle-n2i ra)))
    (b1 (list (cpx-rectangle-n1 rb) (cpx-rectangle-n2 rb)))
    (b2 (list (cpx-rectangle-n1i rb) (cpx-rectangle-n2i rb)))
    
    (pr1 (interval-multiply (first a1) (second a1) (first b1) (second b1)))
    (pr2 (interval-multiply (first a2) (second a2)
        (first b2) (second b2)))
    (pig2 (interval-multiply (first a2) (second a2) (first b1) (second b1)))
    (pig1 (interval-multiply (first a1) (second a1) (first b2) (second b2)))
    (den (interval-add (interval-expt (first b1) (second b1) 2)
        (interval-expt (first b2) (second b2) 2)))
    (rl (interval-div (interval-add pr1 pr2) den))
    (ig (interval-div (interval-sub pig2 pig1) den)))
    (when (and rl ig) ; Are both non-empty rectangles?
    (make-cpx-rectangle :n1 (first rl) :n2 (second rl)
         :n1i (first ig) :n2i (second ig))))))

(defun circle-add (circle1 circle2)
"{c₁; r₁} + {c₂; r₂} = {c₁ + c₂; r₁ + r₂}"

(when (and circle1 circle2)

(let* ((c1 (cpx-circle-c circle1)) (ci1 (cpx-circle-ci circle1))
    (r1 (cpx-circle-r circle1))
    (c2 (cpx-circle-c circle2)) (ci2 (cpx-circle-ci circle2))
    (r2 (cpx-circle-r circle2)))

(make-cpx-circle :c (+ c1 c2) :ci (+ ci1 ci2) :r (+ r1 r2)))))

(defun circle-sub (circle1 circle2)
"{c₁; r₁} - {c₂; r₂} = {c₁ - c₂; r₁ + r₂}"

(when (and circle1 circle2)
(let* ((c1 (cpx-circle-c circle1)) (ci1 (cpx-circle-ci circle1))
    (r1 (cpx-circle-r circle1))
    (c2 (cpx-circle-c circle2)) (ci2 (cpx-circle-ci circle2))
    (r2 (cpx-circle-r circle2)))

(make-cpx-circle :c (- c1 c2) :ci (- ci1 ci2) :r (+ r1 r2)))))


(defun circle-mult (circle1 circle2)
"{c₁; r₁}·{c₂; r₂} = {c₁c₂; |c₁|r₂ + |c₂|r₁ + r₁r₂}"

(defun abs-up (a b)
"Absolute value rounding.
|z|=sqrt(a^2+b^2)
|C| = √(4² + 3²)"

(exact-root-new (+ (sqr a) (sqr b))
    (sqrt-high (+ (sqr a) (sqr b)))))

(when (and circle1 circle2)
(let* ((c1 (cpx-circle-c circle1)) (ci1 (cpx-circle-ci circle1))
    (r1 (cpx-circle-r circle1))
    (c2 (cpx-circle-c circle2)) (ci2 (cpx-circle-ci circle2))
    (r2 (cpx-circle-r circle2))

    (c (* (complex c1 ci1) (complex c2 ci2)))
    (r (+ (* (abs-up c1 ci1) r2)
        (* (abs-up c2 ci2) r1)
        (* r1 r2))))
    (make-cpx-circle :c (realpart c) :ci (imagpart c) :r r))))


(defun circle-recip (circle)

(when circle
(let* ((c1 (cpx-circle-c circle)) (ci1 (cpx-circle-ci circle))
    (r1 (cpx-circle-r circle))
    (d (+ (* c1 c1) (* ci1 ci1) (- (* r1 r1)))))
(when (> d 0)
(make-cpx-circle :c (/ c1 d) :ci (/ (- ci1) d) :r (/ r1 d))))))

(defun circle-div (circle1 circle2)
"A / B = A(1/B)"

(when (and circle1 circle2)
(let* ((recip (circle-recip circle2)))
(when recip
    (circle-mult circle1 recip)))))