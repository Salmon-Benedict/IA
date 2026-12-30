(defun interval? (a b)
"[a, b] = {x|a ≤ x ≤ b}"
    (and (real-p a) (real-p b) (x<= a b)
        (not (and (inf-p a b) (eq a b))))) ; inf / minf same ends

(defun closure-int? (a b c d)
"Closure under addition: For all a, b ∈ R, a + b ∈ R."

    (let ((q (interval-add a b c d)))
        (and (real-p (first q)) (real-p (second q)))))

(defun equal-int? (a b c d)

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
(defun Additive-inverse-int? (a b)
"Additive inverses: For every a ∈ R, there is an element
-a ∈ R such that a + (-a) = (-a) + a = 0.
Holds only for points, i.e. [1, 1], [2, 2]. x - x ≠ 0"
    (and (interval? (flip-sign b) (flip-sign a))
        (not (null (flip-sign b)))
        (not (null (flip-sign a)))
        (equal-int? (interval-add a b (flip-sign b) (flip-sign a)) '(0 0))
        (equal-int? (interval-add (flip-sign b) (flip-sign a) a b) '(0 0))))
|#

"The intersection of two intervals is empty or (a, b] / c, d) = D,
if either a >d or e>b,
otherwise, [a, b] n |c, d) = [max (a, c), min (b, d)]."