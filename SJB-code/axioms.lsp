(defun interval? (a b)
"[a, b] = {x|a ≤ x ≤ b}"
    (and (real-p a) (real-p b) (x<= a b)
        (not (and (inf-p a b) (eq a b))))) ; inf / minf same ends

(defun closure-int? (a b c d)
"Closure under addition: For all a, b ∈ R, a + b ∈ R."

    (let ((q (interval-add a b c d)))
        (and (real-p (first q)) (real-p (second q)))))

(defun equal-int? (a b c d) ; needs to merge as an alternate

    (and (= a c) (= b d))
)
(defun equal-int? (a b)

    (equal a b))

(defun assoc-int? (a1 b1 a2 b2 a3 b3)
"Associativity of addition:
For all a, b, c ∈ R, (a + b) + c = a + (b + c)."

    (let
        ((int-a (list a1 b1)) (int-b (list a2 b2))
        (int-c (list a3 b3)))

        (equal-int? (interval-add (interval-add int-a int-b) int-c)
            (interval-add int-a (interval-add int-b int-c)))))

(defun commut-int? (a b c d)
"Commutativity of addition: For all a, b ∈ R, a + b = b + a."
    (equal-int? (interval-add a b c d) (interval-add c d a b)))

(defun additive-identity-int? (a b)
"Additive identity: There is an element 0 ∈ R such that
a + 0 = 0 + a = a for all a ∈ R."
    (when (null a) (return-from additive-identity-int? t))
    (and
        (interval? a b)
        (equal-int? (interval-add a b 0 0) (list a b))
       (equal-int? (interval-add 0 0 a b) (list a b))))
#|
(defun additive-inverse-int? (a b)
"Additive inverses: For every a ∈ R, there is an element
-a ∈ R such that a + (-a) = (-a) + a = 0.
Holds only for points, i.e. [1, 1], [2, 2]. x - x ≠ 0"
    (and (interval? (flip-sign b) (flip-sign a))
        (not (null (flip-sign b)))
        (not (null (flip-sign a)))
        (equal-int? (interval-add a b (flip-sign b) (flip-sign a)) '(0 0))
        (equal-int? (interval-add (flip-sign b) (flip-sign a) a b) '(0 0))))
|#
(defun intersection-int? (a b c d)
"The intersection of two intervals is empty or (a, b] ∩ c, d) = {},
if either a > d or c > b,
otherwise, [a, b] ∩ |c, d) = [max (a, c), min (b, d)]."

(cond ((or (any nil a b c d) (x< d a) (x< b c)) nil)
    (t (list (max-i a c) (min-i b d)))))

;;; Inclusion Monotonicity, Hausdorff-distance, magnitude. . .

(defun inclusion-monotonicity? (a b c d a-bg b-bg)
    "If [a] ⊆ [ã], [b] ⊆ [b̃], …, [v] ⊆ [ṽ], 
    then f([a], [b], …, [v]) ⊆ f([ã], [b̃], …, [ṽ])."

    (let ((result (and (x<= a-bg a) (x<= b b-bg))))
    
    ; addition
    (let* ((sum-sm (interval-add a b c d))
        (sum-bg (interval-add a-bg b-bg c d))
        (an (first sum-sm)) (bn (second sum-sm))
        (a-bgn (first sum-bg)) (b-bgn (second sum-bg)))
    (if (not (and (x<= a-bgn an) (x<= bn b-bgn))) (setf result nil)))
    ; subtraction
    ; multiplication
    ; division
    result
))
(defun interval-magnitude (a b)
"magnitude / absolute value ; interval-mag is another defun
|[x]| = max{|x| : x ∈ [x]}"
    (max (abs a) (abs b)))

(defun Hausdorff-distance (a b c d)
"q([a,b],[c,d]) = max(|a-c|, |b-d|)
Numeric return." ; bounded intervals only
    (max (abs (- a c)) (abs (- b d))))

(defun Hausdorff-algebra? (a b c d e f)
"q([x]+[y], [x]+[z]) = q([y],[z]) q represents hausdorff-distance"
    (let ((sum1 (interval-add a b c d)) (sum2 (interval-add a b e f)))
        (equal (Hausdorff-distance (first sum1) (second sum1) (first sum2)
            (second sum2)) (Hausdorff-distance c d e f))))

(defun Hausdorff-abs? (x y1 y2 z1 z2)
"q(x[y], x[z]) = |x| q([y],[z]) Hausdorff-distance, and plain abs"
    (let* ((product1 (interval-multiply x x y1 y2))
    (product2 (interval-multiply x x z1 z2))
    (hd-lt (Hausdorff-distance (first product1) (second product1)
        (first product2) (second product2)))
    ;(q-yz (Hausdorff-distance y1 y2 z1 z2))
    (product-rt (* (abs x) (Hausdorff-distance y1 y2 z1 z2))))
    (= hd-lt product-rt)))

(defun Hausdorff-mag? (x1 x2 y1 y2 z1 z2)
    "  4. q([x][y], [x][z]) ≤ |[x]| q([y],[z])  Hausdorff-distance and mag"

    (let* ((p1 (interval-multiply x1 x2 y1 y2))
        (p2 (interval-multiply x1 x2 z1 z2))
        (hd-lt (Hausdorff-distance (first p1) (second p1)
            (first p2) (second p2)))
        (mag-rt (* (interval-mag x1 x2) (Hausdorff-distance y1 y2 z1 z2))))
        (x<= hd-lt mag-rt)))

#|
 notes
  5. |[x] ± [y]| ≤ |[x]| + |[y]|         mag only
  6. |[x][y]| = |[x]| |[y]|              mag only
  |#