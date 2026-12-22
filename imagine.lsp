(unless (fboundp 'interval-add-tight)
  (load (merge-pathnames "intervalsC.cld.lisp" *load-truename*)))

(defstruct cpx-rectangle n1 n2 n1i n2i)
(defstruct cpx-circle r ig)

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

    (pr1 (interval-mult (first a1) (second a1) (first b1) (second b1)))
    (pr2 (interval-mult (first a2) (second a2)
        (first b2) (second b2)))
    (pig1 (interval-mult (first a1) (second a1) (first b2) (second b2)))
    (pig2 (interval-mult (first a2) (second a2) (first b1) (second b1)))
    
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
    
    (pr1 (interval-mult (first a1) (second a1) (first b1) (second b1)))
    (pr2 (interval-mult (first a2) (second a2)
        (first b2) (second b2)))
    (pig2 (interval-mult (first a2) (second a2) (first b1) (second b1)))
    (pig1 (interval-mult (first a1) (second a1) (first b2) (second b2)))
    (den (interval-add (interval-expt (first b1) (second b1) 2)
        (interval-expt (first b2) (second b2) 2)))
    (rl (interval-div (interval-add pr1 pr2) den))
    (ig (interval-div (interval-sub pig2 pig1) den)))
    (when (and rl ig) ; Are both non-empty rectangles?
    (make-cpx-rectangle :n1 (first rl) :n2 (second rl)
         :n1i (first ig) :n2i (second ig))))))

