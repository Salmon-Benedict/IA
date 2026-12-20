(load (merge-pathnames "intervalsC.lisp" *load-truename*))

(defstruct cpx-rectangle rl ig)
(defstruct cpx-circle r ig)

(defun rect-add (r1 r2)

(when (and r1 r2) ; Are there 2 rectangles?

(let* ((rl1 (cpx-rectangle-rl r1)) (rl2 (cpx-rectangle-rl r2))
    (ig1 (cpx-rectangle-ig r1)) (ig2 (cpx-rectangle-ig r2))
    (rl (interval-add (first rl1) (second rl1) (first rl2) (second rl2)))
    (ig (interval-add (first ig1) (second ig1) (first ig2) (second ig2))))
    (when (and rl ig) ; Does the solution have both parts?
    (make-cpx-rectangle :rl rl :ig ig)))))

(defun rect-sub (r1 r2)

(when (and r1 r2) ; Are there 2 rectangles?

(let* ((rl1 (cpx-rectangle-rl r1)) (rl2 (cpx-rectangle-rl r2))
    (ig1 (cpx-rectangle-ig r1)) (ig2 (cpx-rectangle-ig r2))
    (rl (interval-sub (first rl1) (second rl1) (first rl2) (second rl2)))
    (ig (interval-sub (first ig1) (second ig1) (first ig2) (second ig2))))
    (when (and rl ig) ; Does the solution have both parts?
    (make-cpx-rectangle :rl rl :ig ig)))))

(defun rect-mult (r1 r2))
;;; (x₁ + iy₁)(x₂ + iy₂) = (x₁x₂ − y₁y₂) + i(x₁y₂ + y₁x₂)

(when (and r1 r2) ; Are there 2 rectangles?

(let* ((rl1 (cpx-rectangle-rl r1)) (rl2 (cpx-rectangle-rl r2))
    (ig1 (cpx-rectangle-ig r1)) (ig2 (cpx-rectangle-ig r2))

    (xx (interval-mult (first rl1) (second rl1) (first rl2) (second rl2)))
    (yy (interval-mult (first ig1) (second ig1) (first ig2) (second ig2)))

    (when (and rl ig) ; Does the solution have both parts?
    (make-cpx-rectangle :rl rl :ig ig)))))

(defun rect-div (r1 r2))
