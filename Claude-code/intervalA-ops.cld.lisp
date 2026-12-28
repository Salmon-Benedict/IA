#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Operator support for interval arithmetic in Maxima: + - * / on ia(a,b).
Part of Stewart Breier's interval package.
Starter skeleton written by Claude (an AI).
|#

(in-package :maxima)
(load (merge-pathnames "intervalA-maxima.cld.lisp" *load-truename*))

(defvar *ranges* nil)

(defun end-value (x dir)
"One end typed by the user, for the library: a number, inf / minf, or for %pi
and %e the double on the outside of their enclosure (DIR down for a low end,
up for a high end)."
  (let ((c (constant-pair x)))
    (if c
        (if (eq dir 'down) (first c) (second c))
        (from-max x))))

(defun $setrange (v lo hi)
"Side effect: the new item stays in the list.
Returns: '$done"

  (with-bigfloat-ends
  (let ((result (interval-from-nums (end-value lo 'down) (end-value hi 'up))))
  (cond ((null result) nil)
  (t (setf *ranges* (remove v *ranges* :key #'second))   ; replace an old range
     (push (list '(mequal simp) v 
    (make-interval (first result) (second result))) *ranges*)
     '$done)))))

(defun $unsetrange (v)
"Remove the named range of v, so that v is an ordinary symbol again.
Returns: '$done"
  (setf *ranges* (remove v *ranges* :key #'second))
  '$done)

;;; x: ia(1,3) gives x a named range, as setrange does, so that x - x
;;; is 0.  This wraps Maxima's assignment operator ":" (the special form
;;; msetq; its original is kept and called for everything else).  Function
;;; parameters and block([x: ...]) locals are bound by Maxima without ":", so
;;; they stay ordinary values; so does ":" on a variable that is local to the
;;; block it is in.

(defvar $ia_ops t
  "If false, Maxima's own operators and functions are used, not the interval
ones; see the end of this file.")

(defvar *orig-msetq* (get 'msetq 'mfexpr*)
  "Maxima's own special form for \":\", saved once.")

(defun held-interval-p (e)
  "ia(a, b) kept as typed because an end is not yet a number: the verb $ia."
  (and (consp e) (consp (car e)) (eq (caar e) '$ia)))

(defun contains-held-p (e)
  "Does E contain a held ia(a, b) anywhere?  Only ordinary Maxima expressions
are searched: a rat or taylor form ((mrat ...) ...) holds its parts in pairs
that are not lists, and cannot contain an ia(a, b), so it is skipped."
  (cond ((atom e) nil)
        ((not (consp (car e))) nil)
        ((held-interval-p e) t)
        ((eq (caar e) 'mrat) nil)
        (t (loop for tail on (cdr e)
                 while (consp tail)
                 thereis (contains-held-p (car tail))))))

(defun numeric-interval-value-p (v)
  "An interval with numeric ends, or the empty interval."
  (and (interval-p v)
       (or (equal (cdr v) '($empty))
           (every (lambda (e) (let ((u (from-max e)))
                                (or (numberp u) (member u '(inf minf)))))
                  (cdr v)))))

(defun ia-msetq (l)
  "x: value.  A value that is a numeric interval becomes the named range of
x, and so does one with symbol ends, such as ia(p,q), or an expression that
contains one, such as ia(p,q)+1: its ends are computed when they are known.  So does x: x+1 when x has a range (the new range is the old one plus 1).
Anything else is an ordinary assignment, and removes any range of x, so
s: x+y stores the expression x+y and keeps its dependency on x and y."
  (let ((var (cadr l)))
    (if (or (not (symbolp var))
            (not $ia_ops)                          ; switched off
            (and (boundp 'bindlist) (member var (symbol-value 'bindlist))))
        (funcall *orig-msetq* l)                         ; x[i]: ..., or a local
        (let* ((val (meval (caddr l)))
               (val (if (and (find var *ranges* :key #'second)
                             (not ($freeof var val)))
                        ($ival val)                      ; x: x+1
                        val)))
          (setf *ranges* (remove var *ranges* :key #'second))
          (cond ((or (numeric-interval-value-p val) (contains-held-p val))
                 (when (boundp var) (meval (list '($remvalue) var)))  ; old value goes
                 (push (list '(mequal simp) var val) *ranges*)
                 val)
                (t (funcall *orig-msetq* (list (car l) var (list '(mquote) val)))))))))

(unless (eq *orig-msetq* #'ia-msetq)
  (setf (get 'msetq 'mfexpr*) #'ia-msetq))

;;; kill(x) also removes the named range of x; kill(all) removes them all.
(defvar *orig-kill* (get '$kill 'mfexpr*)
  "Maxima's own special form for kill, saved once.")

(defun ia-kill (l)
  "kill, with the named ranges removed too: kill(all) forgets every range,
kill(x) the range of x. Then Maxima's own kill runs."
  (dolist (a (cdr l))
    (cond ((eq a '$all) (setf *ranges* nil))
          ((symbolp a) (setf *ranges* (remove a *ranges* :key #'second)))))
  (funcall *orig-kill* l))

(unless (eq *orig-kill* #'ia-kill)
  (setf (get '$kill 'mfexpr*) #'ia-kill))

(defun $ival (e)
 "e: an expression that may contain intervals as variables
 *ranges*: our list of intervals with the variable names.
 substitute looks up variables in the substitute dictionary
 for evaluation.
 ($substitute EQUATIONS EXPRESSIONS)
 "
  ($substitute (cons '(mlist simp) (mapcar #'range-now *ranges*)) e))

(defun range-now (r)
  "The range R, x = value, with any held ia(a, b) in the value evaluated
again, so that ia(p,q) is ia(1,2) once p: 1 and q: 2."
  (if (contains-held-p (third r))
      (list (first r) (second r) (meval (third r)))
      r))

;;; Named ranges are applied after Maxima has evaluated and simplified the
;;; whole input line.  This replaces one of Maxima's internal functions,
;;; toplevel-macsyma-eval (the step that evaluates each input); Maxima's own
;;; version is kept here, so that ia_ops: false can put it back.

(defvar *orig-toplevel* #'toplevel-macsyma-eval
  "Maxima's own toplevel-macsyma-eval, saved before IA replaces it.")

(defvar *lists-now* nil
  "True while evaluating typed input in which [a,b] may mean an interval.")

(defparameter *list-arithmetic-ops*
  '(mplus mtimes mminus mquotient mexpt mlist msetq mparen mprogn
    |$∩| |$∪| $ia %ia $interval $print $string $float $bfloat
    $sqrt %sqrt $exp %exp $abs mabs $log %log $sin %sin $cos %cos $tan %tan
    $max $min)
  "The operators and functions that typed interval arithmetic may contain.")

(defun typed-arithmetic-p (x)
  "Is the input X only arithmetic, with no call to any other function?  Then
interval_lists applies to it.  Maxima's own functions and packages do list
arithmetic of their own, so a line that calls one is left alone."
  (or (atom x)
      (and (consp (car x))
           (or (member (caar x) *list-arithmetic-ops*)
               (let ((name (string (caar x))))
                 (and (> (length name) 10)
                      (string-equal "$interval_" name :end2 10))))
           (every #'typed-arithmetic-p (cdr x)))))

(defun toplevel-macsyma-eval (x)
  "IA's version of the step that evaluates each input line: typed subst calls
see through named ranges (typed-subst), lists [a,b] may be intervals while
the line is only arithmetic (*lists-now*), and the named ranges are applied
to the result ($ival)."
  (let ((*lists-now* (typed-arithmetic-p x)))
    ($ival (funcall *orig-toplevel* (typed-subst x)))))

;;; subst typed at the prompt sees through named ranges with symbol ends:
;;; with x: ia(p,q), subst([p=1,q=2], x+1) is ia(2,3).  A named range is
;;; otherwise put in only at the end of the input line, after subst has run.
;;; Only subst calls in the typed input are changed (to ia_subst), never
;;; those inside Maxima's own functions; quoted input is left alone.
(defun typed-subst (x)
  (cond ((atom x) x)
        ((not (consp (car x))) x)
        ((eq (caar x) 'mquote) x)
        (t (cons (if (member (caar x) '($subst $substitute))  ; subst is read as $substitute
                     (cons '$ia_subst (cdar x))
                     (car x))
                 (mapcar #'typed-subst (cdr x))))))

(defun subst-names (args)
  "The names subst(ARGS) replaces: the left sides of its equations, or OLD
in subst(new, old, expr)."
  (let ((specs (butlast args)))
    (if (= (length specs) 2)
        (list (second specs))
        (mapcan (lambda (s)
                  (mapcar #'second
                          (if (and (consp s) (eq (caar s) 'mlist)) (cdr s) (list s))))
                specs))))

(defun $ia_subst (&rest args)
  "subst, after putting in the named ranges with symbol ends that it does not
itself replace."
  (let* ((names (subst-names args))
         (ranges (remove-if (lambda (r) (or (member (second r) names :test #'alike1)
                                            (not (contains-held-p (third r)))))
                            *ranges*)))
    (apply #'$substitute
           (append (butlast args)
                   (list (if ranges
                             ($substitute (cons '(mlist simp) (mapcar #'range-now ranges))
                                          (car (last args)))
                             (car (last args))))))))

(defun $ia_typed (s)
  "Evaluate the input text S as if typed at the Maxima prompt, so that named
intervals and [a,b] lists apply.  For test files (rtest_ia.mac), which Maxima
evaluates without the prompt's hook."
  (toplevel-macsyma-eval (mfuncall '$parse_string s)))

(defun empty-symbol-p (x)
"True for emptyset, but only while interval_empty_form is emptyset."
(and (eq x '$emptyset) (eq $interval_empty_form '$emptyset)))

(defun interval-p (x)
"Interval? t / nil.  x can be any Lisp value, such as a plain list.  A
numeric interval is the noun %ia; ia(a,b) typed with symbols is $ia."
(and (consp x) (consp (car x)) (member (caar x) '(%ia $ia)) t))

(defun make-interval (a b)
"Both ends nil is the empty interval, shown as $interval_empty_form says."
(if (and (null a) (null b))
    (empty-max)
    (list '(%ia simp) (end-to-max a 'down) (end-to-max b 'up))))

;;; Point results.  An operator or function whose result is a single point,
;;; [a, a], gives the number a (point-simplify in intervalsC.cld.lisp), so
;;; ia(1,1)*x is x.  It is done on results, after the interval arithmetic:
;;; ia(0.1,0.1)+0.2 is worked out as intervals, so its rounding is kept.
;;; Typed ia(a,a) alone, setrange and the interval_ named functions still
;;; give intervals.
(defun result-value (a b)
"The result (a b) for Maxima: the number when it is a single point, else
ia(a,b) (or the empty interval).  With bigfloat results the ends are compared
after rounding at fpprec, so a point such as 1/3 stays an interval."
  (let ((p (point-simplify a b)))
    (if (realp p)
        (let ((lo (end-to-max p 'down)) (hi (end-to-max p 'up)))
          (if (alike1 lo hi) lo (make-interval a b)))
        (make-interval a b))))

(defun float-ends-p (x)
"Does the interval X have a float or bigfloat end?"
  (and (interval-p x)
       (some (lambda (e) (or (floatp e) (bigfloat-p e))) (cdr x))))

(defun never-real-p (x)
  "Can X never be a real number: text, a list or matrix, or a constant with an
imaginary part?  A symbol such as p may still become a number."
  (or (stringp x)
      (and (consp x) (consp (car x)) (member (caar x) '(mlist $matrix)) t)
      (and (not (numberp x)) (not ($freeof '$%i x)) ($constantp x)
           (not (eql 0 ($imagpart x))))))

(defun $ia (&rest args)
"Typed ia(a,b). Numbers, inf/minf and %pi/%e are checked: a reversed or
impossible pair, or an end that is true or false, gives the empty interval,
with a message (1788 UndefinedOperation). %pi and %e ends become the double
just outside them. Anything else, such as ia(a,b) with symbols, is left
as typed. ia(x) with one argument is kept as typed (ia(empty) is
the empty interval); no arguments, or more than two, is an error."
(when (or (null args) (cddr args))
  (merror "ia: expected ia(a, b), but got ~M arguments" (length args)))
(dolist (e args)
  (when (never-real-p e)
    (merror "ia: the ends must be real numbers, inf or minf; found ~M" e)))
(with-bigfloat-ends
(let* ((a (first args)) (b (second args))
       (lo (end-value a 'down)) (hi (end-value b 'up)))
  (flet ((end-p (v) (or (numberp v) (member v '(inf minf))))
         (boolean-p (v) (member v '(t nil))))
    (cond ((null (rest args))                       ; ia(empty), or kept as typed
           (list (if (eq a '$empty) '(%ia simp) '($ia simp)) a))
          ((or (boolean-p a) (boolean-p b))
           (signal 'undefined-operation :operation "ia"
                   :detail "an end is true or false, not a number")
           (empty-max))
          ((and (end-p lo) (end-p hi))
           (let ((result (interval-from-nums lo hi)))
             (if result (make-interval lo hi) (empty-max))))
          (t (list '($ia simp) a b)))))))

;;; A held ia(a, b), kept as typed because an end was not yet a number, is
;;; checked again whenever Maxima simplifies it.  subst simplifies but does
;;; not evaluate, so without this, subst(b=5.0, ia(0, asin(b))) gave an
;;; interval with the complex end asin(5.0), unchecked (reported by Barton).
;;; Now the result is what typing it gives: a real interval, the empty
;;; interval with a message, or the "ends must be real" error.
(defun simp-ia-held (form y z)
  (declare (ignore y))
  (apply #'$ia (mapcar #'(lambda (e) (simpcheck e z)) (cdr form))))

(setf (get '$ia 'operators) 'simp-ia-held)

;;; interval(a, b) is a second name for ia(a, b), with the same checks and the
;;; same result (shown as ia(a,b)).  Fateman notes that wxMaxima shows
;;; interval(1,2) as [1 ... 2]; see the README.
(defun $interval (&rest args)
  "interval(a, b): the same as ia(a, b)."
  (apply #'$ia args))

(defun simp-interval-name (form y z)
  "A quoted or substituted interval(a, b) becomes ia(a, b) when simplified."
  (simp-ia-held form y z))

(setf (get '$interval 'operators) 'simp-interval-name)

(defun interval-pair (x)
  "X as the library's (lo hi): an interval's ends, (nil nil) for the empty
interval, a constant's enclosure (%pi, %e), or a number as the point (x x)."
  (cond ((interval-p x)
         (if (equal (cdr x) '($empty)) (list nil nil) (mapcar #'from-max (cdr x))))
        ((constant-pair x))
        (t (list (from-max x) (from-max x)))))

(defvar *constant-enclosures* nil
"Constants that may stand in as intervals once an interval is present, as
 (maxima-symbol lo hi). Filled in by intervalA-maxima-2.cld.lisp (%pi, %e).")

(defun constant-pair (x)
"(lo hi) enclosing the constant x, or nil if x is not a known constant."
  (and (symbolp x) (cdr (assoc x *constant-enclosures*))))

(defun numeric-ends-p (x)
"An interval whose ends are numbers, inf or minf (or the empty interval), not
symbols as in ia(a,b)."
  (and (interval-p x)
       (or (equal (cdr x) '($empty))
           (and (= (length (cdr x)) 2) (every #'end-number-p (cdr x))))))

(defun operand-p (e)
"Is it a numeric interval, a number or a known constant?"
  (or (numeric-ends-p e) (empty-symbol-p e) (numberp (from-max e))
      (constant-pair e)))

;;; Lists as intervals: while interval_lists is true, [a,b] next to + - * / ^
;;; (and ∩, ∪) means ia(a,b).  Only a list of exactly two numeric ends
;;; counts, and only when everything it is combined with is a number, a
;;; constant, an interval or another such list; otherwise Maxima's own list
;;; arithmetic applies, as in x*[1,2] or [1,2,3]*2.  It applies only to input
;;; the user types (see typed-arithmetic-p), never inside a Maxima function.
(defvar $interval_lists t
  "If true, + - * / ^ treat the list [a,b] as ia(a,b).")
(setf $interval_lists t)                ; every load turns it on

(defun list-pair-p (x)
  "A Maxima list of two ends, each a number, inf, minf or a known constant."
  (and (consp x) (consp (car x)) (eq (caar x) 'mlist)
       (= (length (cdr x)) 2)
       (every (lambda (e) (let ((v (end-value e 'down)))
                            (or (numberp v) (member v '(inf minf)))))
              (cdr x))))

(defun list-to-interval (x)
  "[a,b] as ia(a,b); reversed or impossible ends give the empty
interval, with a message."
  (let ((r (interval-from-nums (end-value (second x) 'down)
                               (end-value (third x) 'up))))
    (if r
        (list '(%ia simp) (end-to-max (first r) 'down)
              (end-to-max (second r) 'up))
        (list '(%ia simp) '$empty))))

(defun lists-as-intervals (args)
  "ARGS, with each [a,b] made an interval if interval_lists allows it here."
  (if (and $interval_lists *lists-now* (rest args) (some #'list-pair-p args)
           (every (lambda (a) (or (list-pair-p a) (operand-p a))) args))
      (mapcar (lambda (a) (if (list-pair-p a) (list-to-interval a) a)) args)
      args))

(defun combine-terms (ia-fn terms)
  "TERMS with the numbers and intervals among them combined into one by
IA-FN (interval-add-tight or interval-mult-tight), put first, followed by
the other terms as they were."
  (let ((vars (remove-if #'operand-p terms))
        (consts (remove-if-not #'operand-p terms)))
    (cons (combine-consts ia-fn consts) vars)))

(defun combine-consts (ia-fn consts)
"Combines all constants and intervals.  A point result is a number, except
that a lone interval with float ends, such as ia(0.1,0.1) in ia(0.1,0.1)*x,
is kept: as the number 0.1, later float arithmetic would round it."
  ;; an empty partial result is nil; keep it as the pair (nil nil)
  (if (and (null (rest consts)) (float-ends-p (first consts)))
      (first consts)
      (let ((r (reduce (lambda (p q) (or (apply ia-fn (append p q)) (list nil nil)))
                       (mapcar #'interval-pair consts))))
        (result-value (first r) (second r)))))

(defun opera (expr)
  "The terms of the sum or product EXPR, with its numbers and intervals
combined: by the tight (IEEE 1788) sum or product of intervalsC.cld.lisp."
  (let ((op (caar expr)) (terms (cdr expr)))
    (cond ((equal op 'mplus) (combine-terms #'interval-add-tight terms))
          ((equal op 'mtimes) (combine-terms #'interval-mult-tight terms)))))

;;; A sum whose terms include another sum, as in (ia(1,2)+x)+(ia(0,1)+y),
;;; is looked at as one flat sum, so that its intervals meet and combine;
;;; likewise a product of products.  Maxima's simplus and simptimes flatten
;;; these too, but only after the intervals have been looked for.
(defun flatten-args (op args)
  "ARGS, with the terms of any ARG that is itself an OP spliced in."
  (mapcan (lambda (a)
            (if (and (consp a) (consp (car a)) (eq (caar a) op))
                (copy-list (cdr a))
                (list a)))
          args))

;;; Like terms with interval coefficients are collected, as Maxima collects
;;; 2*x+3*x: %i*ia(3,4)+%i*ia(-1,1) is %i*ia(2,5), and x+ia(0,1)*x is
;;; ia(1,2)*x.  This is exact, because x (or %i) is one value in every term:
;;; a*x + b*x = (a+b)*x for each a in A and b in B.
(defun ia-arg-p (a)
  "A numeric interval, or emptyset standing for the empty interval."
  (or (numeric-ends-p a) (empty-symbol-p a)))

(defun ia-term-p (a)
  "A product with an interval among its factors, such as %i*ia(3,4)."
  (and (consp a) (consp (car a)) (eq (caar a) 'mtimes)
       (some #'ia-arg-p (cdr a))))

(defun fold-constant-product (term)
  "A product of only numbers, constants and intervals, with an interval among
them, as one interval: expand can hand over -1*ia(-4,4) without simplifying it."
  (if (and (ia-term-p term) (every #'operand-p (cdr term)))
      (combine-consts #'interval-mult-tight (cdr term))
      term))

(defun coefficient-and-rest (term)
  "TERM as (coefficient . rest): the coefficient is the product of its
numbers, constants and intervals (1 if none), rest the list of its other
factors."
  (let* ((factors (if (and (consp term) (consp (car term)) (eq (caar term) 'mtimes))
                      (cdr term)
                      (list term)))
         (coefs (remove-if-not #'operand-p factors))
         (rest (remove-if #'operand-p factors)))
    (cons (cond ((null coefs) 1)
                ((null (rest coefs)) (first coefs))
                (t (combine-consts #'interval-mult-tight coefs)))
          rest)))

(defun collect-interval-terms (terms)
  "TERMS, with the terms that differ only in their coefficient added
together, when one of those coefficients is an interval.  Constant terms
and groups with no interval are left as they were."
  (let ((groups '()))                   ; each (rest coefficients terms)
    (dolist (term terms)
      (if (operand-p term)
          (push (list nil nil (list term)) groups)
          (let* ((cr (coefficient-and-rest term))
                 (g (find-if (lambda (g)
                               (and (first g)
                                    (= (length (first g)) (length (cdr cr)))
                                    (every #'alike1 (first g) (cdr cr))))
                             groups)))
            (if g
                (progn (push (car cr) (second g)) (push term (third g)))
                (push (list (cdr cr) (list (car cr)) (list term)) groups)))))
    (loop for (rest coefs originals) in (reverse groups)
          if (and rest (rest coefs) (some #'ia-arg-p coefs))
            collect (simplifya (list* '(mtimes)
                                      (combine-consts #'interval-add-tight coefs)
                                      rest)
                               nil)
          else append (reverse originals))))

(defun ia-plus (x w z)
"Maxima's simplifier for + (in place of simplus) while IA is on.
- x is the sum ((mplus) ...); z says whether its arguments are already
  simplified; w is only passed on.
- Numbers and intervals are added as intervals (IEEE 1788, tight); terms
  that differ only in an interval coefficient are collected; terms holding
  ia(a,b) with symbol ends are kept apart (hold-held).  A sum with no
  interval goes to Maxima's simplus.
- The hook is set below: (setf (get 'mplus 'operators) 'ia-plus)."

  (with-bigfloat-ends
  (let ((args (mapcar #'fold-constant-product
               (lists-as-intervals
                (flatten-args 'mplus
                 (if z
                     (cdr x)
                     (mapcar (lambda (a) (simplifya a nil)) (cdr x))))))))
    (when (some #'contains-held-p args)
      (return-from ia-plus (hold-held 'mplus args w)))
    (if (notany (lambda (a) (or (ia-arg-p a) (ia-term-p a))) args)
        (simplus x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (collect-interval-terms
                      (if (some #'ia-arg-p args)
                          (opera (cons (car x) args))
                          args))))
          (if (rest terms)
              (simplus (cons (car x) terms) 1 t)   ; variables left over
              (first terms)))))))                  ; just the interval


(defun ia-times (x w z)
"Maxima's simplifier for * (in place of simptimes) while IA is on.
- x is the product ((mtimes) ...); z says whether its arguments are already
  simplified; w is only passed on.
- Numbers and intervals are multiplied as intervals (IEEE 1788, tight);
  factors holding ia(a,b) with symbol ends are kept apart (hold-held).  A
  product with no interval goes to Maxima's simptimes.
- The hook is set below: (setf (get 'mtimes 'operators) 'ia-times)."
  (with-bigfloat-ends
  (let ((args (lists-as-intervals
               (flatten-args 'mtimes
                (if z
                    (cdr x)
                    (mapcar (lambda (a) (simplifya a nil)) (cdr x)))))))
    (when (some #'contains-held-p args)
      (return-from ia-times (hold-held 'mtimes args w)))
    (if (notany (lambda (a) (or (numeric-ends-p a) (empty-symbol-p a))) args)
        (simptimes x w z)                    ; no intervals: ordinary Maxima
        (let ((terms (opera (cons (car x) args))))
          (if (rest terms)
              (simptimes (cons (car x) terms) 1 t)   ; variables left over
              (first terms)))))))                  ; just the interval

;;; Terms (or factors) with a held ia(a, b) in them are kept apart, as typed:
;;; Maxima would otherwise treat ia(p,q) as a variable, so that
;;; ia(p,q) - ia(p,q) became 0 and ia(p,q)*ia(p,q) became ia(p,q)^2, which
;;; is wrong for two separate intervals (reported by Barton).  The other
;;; terms are combined as usual.  Once the ends are numbers (by subst, or by
;;; giving them values), the interval arithmetic is done: [1,2] - [1,2] is
;;; [-1,1].  A named range is one number, so x - x is still 0.
(defun hold-held (op args w)
  (let* ((held (remove-if-not #'contains-held-p args))
         (others (remove-if #'contains-held-p args))
         (r (cond ((null others) nil)
                  ((rest others) (simplifya (cons (list op) others) w))
                  (t (first others))))
         (unit (if (eq op 'mplus) 0 1)))
    (if (and (eq op 'mtimes) (eql r 0))
        0
        (let ((parts (append (cond ((or (null r) (eql r unit)) nil)
                                   ((and (consp r) (eq (caar r) op)) (cdr r))
                                   (t (list r)))
                             held)))
          (if (rest parts) (cons (list op 'simp) parts) (first parts))))))

(setf (get 'mplus 'operators) 'ia-plus)
(setf (get 'mtimes 'operators) 'ia-times)

(defun ia-expt (x w z)
"
- x is ((mexpt) base power). z says whether its arguments are already simplified.
- Handles an interval raised to any integer power through interval-pown
  (IEEE 1788 pown, tight).
  A power of -1 is the reciprocal, which also gives division, since Maxima
  stores a/b as a*b^(-1).
- Handles an interval (or a number) raised to an interval through
  interval-pow (IEEE 1788 pow), X^Y = {x^y}. A base below 0 has no real
  value for a range of exponents, so that gives the empty interval.
- Anything else goes to Maxima's own simpexpt.
"
  (with-bigfloat-ends
  (let* ((args (if z
                   (cdr x)
                   (mapcar (lambda (a) (simplifya a nil)) (cdr x))))
         (base (first args))
         (power (second args)))
    ;; ia(n,n) with n a whole number is the exponent n (as before,
    ;; so negative bases still work: ia(-3,-2)^ia(3,3))
    (when (and (interval-p power) (not (equal (cdr power) '($empty))))
      (let ((pp (interval-pair power)))
        (when (and (integerp (first pp)) (eql (first pp) (second pp)))
          (setf power (first pp)))))
    (cond ((and (numeric-ends-p base) (integerp power))
           (let* ((pair (interval-pair base))
                  (r (interval-pown (first pair) (second pair) power)))
             (result-value (first r) (second r))))
          ((and (numeric-ends-p power)
                (or (numeric-ends-p base) (numberp (from-max base))))
           (let* ((bp (interval-pair base))
                  (pp (interval-pair power))
                  (r (interval-pow (first bp) (second bp)
                                   (first pp) (second pp))))
             (result-value (first r) (second r))))
          (t (simpexpt x w z))))))

(setf (get 'mexpt 'operators) 'ia-expt)

;;; More operators and functions (powers with interval exponents, sqrt, exp, log,
;;; sin, cos, tan, abs, and the constants %pi and %e). Kept in their own file.
(load (merge-pathnames "intervalA-maxima-2.cld.lisp" *load-truename*))

;;; Complex rectangles (imagine.lsp): rect_add, rect_sub, rect_mult, rect_div;
;;; and complex disks: disk(c, r), disk_add, disk_sub, disk_mult, disk_div,
;;; disk_recip.
(load (merge-pathnames "imagine-maxima.cld.lisp" *load-truename*))

;;; ------------------------------------------------------------------
;;; wxMaxima shows interval(a, b) as [a ... b] (R. Fateman), with the bracket
;;; turned outward at an infinite end: ]-inf ... 5].  Its display code,
;;; wxMathML.lisp, is loaded into Maxima when wxMaxima starts, before IA; it
;;; gives $interval that display.  Here ia(a, b) gets the same display, with
;;; minf shown as -inf so that wxMaxima turns the bracket.  The empty interval
;;; and anything with other than two ends keep the usual ia(...) display.  In
;;; plain Maxima (no wxMathML.lisp) nothing changes.  Copying the output in
;;; wxMaxima gives interval(a,b), which is also a name for ia(a,b).

(defun wxxml-ia (x l r)
  "wxMaxima's XML for an interval: as interval(a, b), or as a function."
  (if (and (= (length (cdr x)) 2) (not (equal (cdr x) '($empty))))
      (funcall 'wxxml-matchfix
               (cons '($interval simp)
                     (mapcar (lambda (e) (if (eq e '$minf) '((mminus simp) $inf) e))
                             (cdr x)))
               l r)
      (funcall 'wxxml-function x l r)))

(defun ia-wxmaxima-display ()
  "Give ia(a, b) wxMaxima's interval display, if wxMaxima's code is loaded."
  (when (and (fboundp 'wxxml-matchfix) (fboundp 'wxxml-function)
             (get '$interval 'wxxmlsym))
    (setf (get '%ia 'wxxml) 'wxxml-ia
          (get '$ia 'wxxml) 'wxxml-ia)
    t))

(ia-wxmaxima-display)

;;; ------------------------------------------------------------------
;;; The switch ia_ops (true by default).
;;;
;;;   ia_ops: false$         Maxima's own + - * / ^, sin, cos, ..., max, min,
;;;                          and ":" work as without this package
;;;   ia_ops: true$          the interval versions again
;;;
;;; Switching puts back the simplifiers of Maxima (simplus, simptimes,
;;; simpexpt, simp-%sin, ...) or the interval ones, and the top-level step
;;; that applies named ranges.  While it is off, x: ia(1,3) is an ordinary
;;; assignment, and named ranges are kept but not applied; kill(x) still
;;; removes the range of x.  Left on: ia(a, b) itself, the named functions
;;; (interval_add, ...), ∩ and ∪, and the disks, which are not part of
;;; Maxima.

(defparameter *ia-toplevel* #'toplevel-macsyma-eval
  "The interval version of the top-level step, kept for switching back.")

(defun ia-hooks ()
  "Each hook as (symbol interval-version maxima-version)."
  (append (list (list 'mplus 'ia-plus 'simplus)
                (list 'mtimes 'ia-times 'simptimes)
                (list 'mexpt 'ia-expt-2 'simpexpt))
          (mapcar #'(lambda (p) (list (car p) (cdr p)
                                      (get (car p) 'ia-original-operators)))
                  *ia-hooked-functions*)))

(defun ia-switch (on)
  "Turn IA's operators on (ON true) or off: put each hook's interval simplifier
or Maxima's own back on its operator, and IA's or Maxima's top-level step."
  (dolist (h (ia-hooks))
    (setf (get (first h) 'operators) (if on (second h) (third h))))
  (setf (symbol-function 'toplevel-macsyma-eval)
        (if on *ia-toplevel* *orig-toplevel*)))

(defun ia-ops-assign (var val)
  "The assign function of ia_ops: VAL must be true or false; switches IA's
operators on or off."
  (unless (member val '(t nil))
    (merror "~M must be true or false; found ~M" var val))
  (ia-switch val))

(setf (get '$ia_ops 'assign) 'ia-ops-assign)
(setf $ia_ops t)                  ; every load turns it on

(format t "~&interval_lists: true~%")
