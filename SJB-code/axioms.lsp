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
        ; ((int1 (interval-add (interval-add a1 b1 a2 b2) a3 b3))
        ; (int2 (interval-add a1 b1 (interval-add a2 b2 a3 b3))))
        ; ((equal-int? int1 int2))
#|
Commutativity of addition: For all a, b ∈ R, a + b = b + a.

Additive identity: There is an element 0 ∈ R such that a + 0 = 0 + a = a for all a ∈ R.

Additive inverses: For every a ∈ R, there is an element -a ∈ R such that a + (-a) = (-a) + a = 0. [1, 2]

|#