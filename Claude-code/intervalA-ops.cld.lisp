#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Operator support for interval arithmetic in Maxima: + - * / on ia(a,b).
Part of Stewart Breier's interval package.
Starter skeleton written by Claude (an AI).
|#

(in-package :maxima)
(load (merge-pathnames "intervalA-maxima.cld.lisp" *load-truename*))

(defvar *ranges* nil)

(defvar *ia-simplifiers-on* nil
  "Are IA's simplifiers on Maxima's operators just now?")

(defmacro with-ia-simplifiers (&body body)
  "Run BODY with IA's simplifiers on Maxima's operators, putting Maxima's own
back afterwards if they were there before: for prototype 3's simp_intervals,
and for enclosing a constant while ia_ops is false."
  `(if *ia-simplifiers-on*
       (progn ,@body)
       (unwind-protect (progn (ia-set-simplifiers t) ,@body)
         (ia-set-simplifiers nil))))  ; ia-set-simplifiers is near the end of this file

(defvar $ia_ops t
  "If false, Maxima's own operators and functions are used, not the interval
ones; see the end of this file.")

;;; An end may be a real constant such as sqrt(2), log(3) or %pi/6.  It is
;;; enclosed by IA itself: each number in it becomes a point interval, and the
;;; interval versions of + * ^, sqrt, log, sin, ... give an interval that
;;; holds the constant; its outer end is used.  A constant that IA cannot
;;; evaluate (gamma(1/3), say) has no enclosure, and ia() says so.

(defun as-point-intervals (e)
  "E, a constant expression, with each number in it made a point interval
[n, n] and the simp flags dropped, so that simplifying it again does interval
arithmetic."
  (cond ((or (numberp e) (and (consp e) (consp (car e))
                              (member (caar e) '(rat bigfloat))))
         (make-interval (from-max e) (from-max e)))
        ((atom e) e)
        ((not (consp (car e))) e)
        (t (cons (list (caar e)) (mapcar #'as-point-intervals (cdr e))))))

(defun constant-enclosure (x)
  "(lo hi) enclosing the real constant expression X, worked out by IA's own
interval arithmetic (switched on for the moment if ia_ops is false); nil if
that does not give a numeric interval or number."
  (with-ia-simplifiers
    (let ((r (simplifya (as-point-intervals x) nil)))
      (cond ((and (numeric-interval-p r) (not (empty-form-p r))
                  (not (nai-form-p r)))
             (interval-pair r))
            ((numberp (from-max r)) (list (from-max r) (from-max r)))
            (t nil)))))

(defun end-value (x dir)
"One end typed by the user, for the library: a number, inf / minf, or the
double on the outside of an enclosure (DIR down for a low end, up for a high
end) for %pi, %e and other real constants such as sqrt(2).  Anything else
comes back as it is."
  (let ((c (constant-pair x)))
    (if c
        (if (eq dir 'down) (first c) (second c))
        (let ((v (from-max x)))
          (if (or (numberp v) (member v '(inf minf nil))
                  (not ($constantp x)) (never-real-p x))
              v
              (let ((e (constant-enclosure x)))
                (cond ((null e) v)
                      ((eq dir 'down) (first e))
                      (t (second e)))))))))

(defun $setrange (v lo hi)
"Side effect: the new item stays in the list.  In prototype 3 there are no
named ranges: setrange(v, lo, hi) is the assignment v: ia(lo, hi).
Returns: '$done"
  (when *ia-deferred*
    (unless (symbolp v)          ; setrange's arguments are evaluated
      (merror "setrange: the variable already has the value ~M; in prototype 3, assign it with v: ia(lo, hi)" v))
    (meval (list '(msetq) v (list '($ia) lo hi)))
    (return-from $setrange '$done))

  (with-bigfloat-ends
  (let ((result (interval-from-nums (end-value lo 'down) (end-value hi 'up))))
  (cond ((null result) nil)
  (t (setf *ranges* (remove v *ranges* :key #'second))   ; replace an old range
     (push (list '(mequal simp) v
                 (make-interval (first result) (second result)
                                (and $ia_decorations
                                     (third (new-dec (first result) (second result))))))
           *ranges*)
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

(defvar *orig-msetq* (get 'msetq 'mfexpr*)
  "Maxima's own special form for \":\", saved once.")

(defun numeric-interval-value-p (v)
  "An interval with numeric ends, or the empty interval."
  (and (interval-p v)
       (or (empty-form-p v)
           (nai-form-p v)
           (every (lambda (e) (let ((u (from-max e)))
                                (or (numberp u) (member u '(inf minf)))))
                  (interval-ends v)))))

(defun ia-msetq (l)
  "x: value.  A value that is a numeric interval becomes the named range of
x.  So does x: x+1 when x has a range (the new range is the old one plus 1).
Anything else is an ordinary assignment, and removes any range of x, so
s: x+y stores the expression x+y and keeps its dependency on x and y."
  (let ((var (cadr l)))
    (if (or (not (symbolp var))
            (not $ia_ops)                          ; switched off
            *ia-deferred*                          ; prototype 3: tags do it
            (and (boundp 'bindlist) (member var (symbol-value 'bindlist))))
        (funcall *orig-msetq* l)                         ; x[i]: ..., or a local
        (let* ((val (meval (caddr l)))
               (val (if (and (find var *ranges* :key #'second)
                             (not ($freeof var val)))
                        ($ival val)                      ; x: x+1
                        val)))
          (setf *ranges* (remove var *ranges* :key #'second))
          (cond ((numeric-interval-value-p val)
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
kill(x) the range of x. Then Maxima's own kill runs.  The switches ia_ops,
ia_decorations and ia_exceptions, and the exceptions recorded, are left as
they are."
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
  ($substitute (cons '(mlist simp) *ranges*) e))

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
  "IA's version of the step that evaluates each input line: lists [a,b] may
be intervals while the line is only arithmetic (*lists-now*), and the named
ranges are applied to the result ($ival)."
  (let ((*lists-now* (typed-arithmetic-p x)))
    ($ival (funcall *orig-toplevel* x))))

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
numeric interval is the noun %ia; ia(x) with one argument, kept as typed, is
$ia."
(and (consp x) (consp (car x)) (member (caar x) '(%ia $ia)) t))

(defun make-interval (a b &optional dec)
"The Maxima interval for the library's ends A, B and decoration DEC (nil for
a bare interval).  Decoration ill is NaI, ia(nai); both ends nil is the empty
interval, shown as $interval_empty_form says (its decoration is always trv)."
(cond ((eq dec 'ill) (ia-tagged (list '(%ia simp) '$nai)))
      ((and (null a) (null b)) (empty-max))
      (dec (ia-tagged (list '(%ia simp) (end-to-max a 'down) (end-to-max b 'up)
                            (dec-to-max dec))))
      (t (ia-tagged (list '(%ia simp) (end-to-max a 'down) (end-to-max b 'up))))))

;;; Point results.  An operator or function whose result is a single point,
;;; [a, a], gives the number a (point-simplify in intervalsC.cld.lisp), so
;;; ia(1,1)*x is x.  It is done on results, after the interval arithmetic:
;;; ia(0.1,0.1)+0.2 is worked out as intervals, so its rounding is kept.
;;; Typed ia(a,a) alone, setrange and the interval_ named functions still
;;; give intervals.
(defun result-value (a b &optional dec)
"The result (a b), decorated DEC, for Maxima: the number when it is a single
point, else the interval (or the empty interval, or NaI).  With bigfloat
results the ends are compared after rounding at fpprec, so a point such as
1/3 stays an interval.  A decorated point becomes a number only when it is
com, since a number counts as a com point; a point decorated dac, def or trv
stays an interval, so its decoration is kept."
  (let ((p (point-simplify a b)))
    (if (and (realp p) (member dec '(nil com)))
        (let ((lo (end-to-max p 'down)) (hi (end-to-max p 'up)))
          (if (alike1 lo hi) lo (make-interval a b dec)))
        (make-interval a b dec))))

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
"Typed ia(a,b), or ia(a,b,dec). The ends must be real numbers, inf or minf,
or real constants such as %pi, %e or sqrt(2), which become the double just
outside them. While ia_decorations is true (the default) the result is
decorated: com, or dac if unbounded (1788 newDec), or the decoration DEC
typed, which can only be weakened to fit (1788 setDec: an unbounded interval
is not com; ill is NaI).  A reversed or impossible pair, or an end that is
true or false, gives NaI with a message (1788 UndefinedOperation); while
ia_decorations is false it gives the empty interval, and a typed decoration
is ignored. An end with a variable in it, such as ia(a,4), is an error, and
so is a constant IA cannot enclose. ia(empty) is the empty interval and
ia(nai) is NaI (the empty interval while ia_decorations is false); any other
ia(x) with one argument is kept as typed; no arguments, or more than three,
is an error."
(when (or (null args) (cdddr args))
  (merror "ia: expected ia(a, b) or ia(a, b, dec), but got ~M arguments" (length args)))
(when (and (cddr args) (not (member (third args) '($com $dac $def $trv $ill))))
  (merror "ia: the decoration must be com, dac, def, trv or ill; found ~M" (third args)))
(dolist (e (if (cddr args) (butlast args) args))
  (when (never-real-p e)
    (merror "ia: the ends must be real numbers, inf or minf; found ~M" e)))
(with-bigfloat-ends
(let* ((a (first args)) (b (second args))
       (dec (and (cddr args) (intern (subseq (symbol-name (third args)) 1) :maxima)))
       (lo (end-value a 'down)) (hi (end-value b 'up)))
  (flet ((end-p (v) (or (numberp v) (member v '(inf minf))))
         (boolean-p (v) (member v '(t nil)))
         (impossible (why)
           (signal 'undefined-operation :operation "ia" :detail why)
           (if $ia_decorations (make-interval nil nil 'ill) (empty-max))))
    (cond ((and (null (rest args)) (eq a '$nai))
           ;; NaI belongs to decorated intervals (IEEE 1788).  Bare, it is
           ;; the empty interval, signalled, as for the text "[nai]".
           (if $ia_decorations
               (make-interval nil nil 'ill)
               (impossible "NaI is not a bare interval")))
          ((null (rest args))                       ; ia(empty), or kept as typed
           (if (eq a '$empty) (ia-tagged (list '(%ia simp) a)) (list '($ia simp) a)))
          ((or (boolean-p a) (boolean-p b))
           (impossible "an end is true or false, not a number"))
          ((and (end-p lo) (end-p hi))
           (cond ((not (valid-ends-p lo hi))
                  (impossible (format nil "ends ~(~a~), ~(~a~)" lo hi)))
                 ((not $ia_decorations)
                  (if (eq dec 'ill)
                      (impossible "decoration ill")
                      (make-interval lo hi)))
                 (dec (let ((r (set-dec lo hi dec)))
                        (make-interval (first r) (second r) (third r))))
                 (t (make-interval lo hi (third (new-dec lo hi))))))
          (t (let ((bad (if (end-p lo) b a)))
               (if ($constantp bad)
                   (merror "ia: cannot enclose the constant ~M; give that end as a number"
                           bad)
                   (merror "ia: the ends must be real numbers, inf, minf or real constants; found ~M"
                           bad)))))))))

;;; A quoted or substituted ia(a, b), such as subst(b=5.0, 'ia(0, asin(b))),
;;; is checked when Maxima simplifies it, as typing it would be: subst
;;; simplifies but does not evaluate, and without this the complex end
;;; asin(5.0) got through unchecked (reported by Barton).
(defun simp-ia-held (form y z)
  (declare (ignore y))
  (apply #'$ia (mapcar #'(lambda (e) (simpcheck e z)) (cdr form))))

(setf (get '$ia 'operators) 'simp-ia-held)

;;; A quoted 'ia(a, b) is the noun %ia, the form of a checked interval, so
;;; without a check of its own it would let any ends through.  A %ia whose
;;; ends are numbers, inf or minf (or ia(empty)) is left as it is; any other
;;; is checked as ia(a, b) would be: constants enclosed, symbols an error.
;;; Inside limit, Maxima puts a symbol of its own in place of inf, so an
;;; interval with an infinite end, such as ia(1,inf), briefly has a symbol end:
;;; the sign code takes a limit of anything containing inf (INFSIMP).  Such an
;;; interval is held as it is while limit runs (LIMITP true); typed input is
;;; still checked.
(defun simp-ia-noun (form y z)
  "Simplifier for the noun %ia: numeric ends stay, others go through ia(),
except inside limit, where an end that is not a number is held.  A hidden
tag (prototype 3) is kept, so that the interval stays the same quantity."
  (declare (ignore y))
  (let ((tag (ia-tag form))
        (args (mapcar #'(lambda (e) (simpcheck e z)) (ia-args form))))
    (if (or (equal args '($empty))
            (equal args '($nai))
            (and (= (length args) 2) (every #'end-number-p args))
            (and (= (length args) 3) (assoc (third args) *max-decorations*)
                 (every #'end-number-p (butlast args)))
            (and (boundp 'limitp) (symbol-value 'limitp) (<= 2 (length args) 3)))
        (append (list '(%ia simp)) args (and tag (list tag)))
        (apply #'$ia args))))

(setf (get '%ia 'operators) 'simp-ia-noun)

;;; The sign of an interval, for Maxima's sign code (is, sign, <, >, and the
;;; sign questions of integrate, limit and solve).  Maxima calls the function
;;; named by an operator's SIGN-FUNCTION property, as it does for floor and
;;; sin.  The answer holds for every point of the interval: ia(1,2) is pos,
;;; ia(0,2) is pz, ia(-1,1) is pnz (it could be either).  The empty interval
;;; gives pnz: nothing is known.
(defun ia-sign (x)
  "Set Maxima's SIGN (and clear MINUS, ODDS, EVENS) for the interval X, from
its ends."
  (setq minus nil odds nil evens nil)
  (setq sign
        (if (or (empty-form-p x)
                (nai-form-p x)
                (notevery #'end-number-p (interval-ends x)))
            '$pnz
            (let* ((p (with-bigfloat-ends (interval-pair x)))
                   (lo (first p)) (hi (second p)))
              (cond ((and (realp lo) (> lo 0)) '$pos)
                    ((and (realp lo) (realp hi) (= lo 0) (= hi 0)) '$zero)
                    ((and (realp lo) (= lo 0)) '$pz)
                    ((and (realp hi) (< hi 0)) '$neg)
                    ((and (realp hi) (= hi 0)) '$nz)
                    (t '$pnz))))))

(setf (get '%ia 'sign-function) 'ia-sign)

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
         (if (or (empty-form-p x) (nai-form-p x))
             (list nil nil)
             (mapcar #'from-max (interval-ends x))))
        ((constant-pair x))
        (t (list (from-max x) (from-max x)))))

(defun ia-operand (x)
  "X as an operand for ia-call: (lo hi), or while ia_decorations is true
(lo hi dec).  The decoration is the one written on X; for a bare interval,
a number or a constant it is com (dac if unbounded), as 1788 newDec gives.
Ends that make no interval (as in [3,1]) give NaI, or bare the empty
interval."
  (let* ((p (interval-pair x))
         (valid (or (null (first p)) (valid-ends-p (first p) (second p)))))
    (cond ((not $ia_decorations) (if valid p (list nil nil)))
          ((not valid) (nai))
          ((and (interval-p x) (form-dec x))
           (if (eq (form-dec x) 'ill) (nai) (list (first p) (second p) (form-dec x))))
          (t (new-dec (first p) (second p))))))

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
       (or (empty-form-p x)
           (nai-form-p x)
           (let ((e (interval-ends x)))
             (and (= (length e) 2) (every #'end-number-p e))))))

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
  (let* ((lo (end-value (second x) 'down)) (hi (end-value (third x) 'up))
         (r (interval-from-nums lo hi)))
    (cond (r (make-interval (first r) (second r)
                            (and $ia_decorations (third (new-dec (first r) (second r))))))
          ($ia_decorations (list '(%ia simp) '$nai))
          (t (list '(%ia simp) '$empty)))))

(defun lists-as-intervals (args)
  "ARGS, with each [a,b] made an interval if interval_lists allows it here."
  (if (and $interval_lists *lists-now* (rest args) (some #'list-pair-p args)
           (every (lambda (a) (or (list-pair-p a) (operand-p a))) args))
      (mapcar (lambda (a) (if (list-pair-p a) (list-to-interval a) a)) args)
      args))


(defun ia-expt (x w z)
"
- x is ((mexpt) base power). z says whether its arguments are already simplified.
- Handles an interval raised to any integer power through interval-pown
  (IEEE 1788 pown, tight).
  A power of -1 is the reciprocal.  Division typed as a/b is done before
  this, by ia-quotient (intervalA-maxima-2.cld.lisp), in one rounding.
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
    (when (and (interval-p power) (not (empty-form-p power)))
      (let ((pp (interval-pair power)))
        (when (and (integerp (first pp)) (eql (first pp) (second pp)))
          (setf power (first pp)))))
    (cond ((and (numeric-ends-p base) (integerp power))
           (let ((r (ia-call 'interval-pown (ia-operand base) power)))
             (result-value (first r) (second r) (third r))))
          ((and (numeric-ends-p power)
                (or (numeric-ends-p base) (numberp (from-max base))))
           (let ((r (ia-call 'interval-pow (ia-operand base) (ia-operand power))))
             (result-value (first r) (second r) (third r))))
          (t (simpexpt x w z))))))

; ia-expt is not a hook itself: ia-expt-2 (intervalA-maxima-2.cld.lisp)
; calls it for whole-number powers.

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
  ;; a decorated interval, ia(a, b, dec), keeps the function display
  (if (and (= (length (ia-args x)) 2) (not (empty-form-p x)))
      (funcall 'wxxml-matchfix
               (cons '($interval simp)
                     (mapcar (lambda (e) (if (eq e '$minf) '((mminus simp) $inf) e))
                             (ia-args x)))
               l r)
      (funcall 'wxxml-function (cons (car x) (ia-args x)) l r)))

(defun ia-wxmaxima-display ()
  "Give ia(a, b) wxMaxima's interval display, if wxMaxima's code is loaded."
  (when (and (fboundp 'wxxml-matchfix) (fboundp 'wxxml-function)
             (get '$interval 'wxxmlsym))
    (setf (get '%ia 'wxxml) 'wxxml-ia
          (get '$ia 'wxxml) 'wxxml-ia)
    t))

(ia-wxmaxima-display)

;;; The hidden tag of an interval (prototype 3) is not shown: Maxima's 2D
;;; and 1D display (also string()) and tex() show ia(a, b) or ia(a, b, dec).
;;; args(x) still shows it.
(defun ia-dimension (form result)
  "Maxima's 2D display of an interval, without its hidden tag."
  (dimension-function (cons (car form) (ia-args form)) result))

(defun ia-msize (x l r)
  "Maxima's 1D display (and string()) of an interval, without its hidden tag."
  (msize-function (cons (car x) (ia-args x)) l r nil))

(defun ia-tex (x l r)
  "tex() of an interval, without its hidden tag."
  (tex-function (cons (car x) (ia-args x)) l r nil))

(setf (get '%ia 'dimension) 'ia-dimension
      (get '%ia 'grind) 'ia-msize
      (get '%ia 'tex) 'ia-tex)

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

(defvar $ia_way '$old_way
  "How IA is joined to Maxima's + * ^: old_way (old-way.cld.lisp),
prototype_2 (ia-core.cld.lisp), prototype_3 (ia-walk.cld.lisp) or
prototype_3b (ia-walk-3b.cld.lisp).  Set by
loading; read-only in Maxima.")

(defun ia-way-assign (var val)
  "ia_way is read-only: it tells which way IAstart.cld.lisp loaded."
  (declare (ignore val))
  (merror "~M is read-only; it is set by loading IAstart.cld.lisp" var))

(defvar *ia-way-hooks* nil
  "The hooks of the way IA is joined to Maxima's + * ^, as (symbol
interval-version maxima-version): the old way's (old-way.cld.lisp, also used
by prototype 3's simp_intervals) or none (prototype 2, ia-core.cld.lisp).")

(defvar *ia-way-switch* nil
  "A function of one argument, ON, that ia-switch calls for the way in use:
prototype 2's registration with Maxima, or nil.")

(defvar *ia-deferred-off* nil
  "Prototype 3's pre-steps on functions, as (op . simplifier): used for OP in
place of Maxima's own simplifier while IA's are off (ia-walk.cld.lisp).")

(defun ia-hooks ()
  "Each hook as (symbol interval-version maxima-version): the way's + * ^,
then the functions.  In prototype 3 a function's maxima-version is its
pre-step, if it has one (*ia-deferred-off*)."
  (append *ia-way-hooks*
          (mapcar #'(lambda (p) (list (car p) (cdr p)
                                      (or (and *ia-deferred*
                                               (cdr (assoc (car p) *ia-deferred-off*)))
                                          (get (car p) 'ia-original-operators))))
                  *ia-hooked-functions*)))

(defun ia-keep-after-kill (sym)
  "Copy SYM's simplifier (its operators property) and IA's record of Maxima's
own (ia-original-operators) into Maxima's saved property list of SYM, if it
has one.  kill on a built-in symbol (kill(\"*\"), or kill(all) once \"*\" has
a property from put) gives it back the property list Maxima saved at
start-up, which would put Maxima's own simplifier back in place of IA's (or of
a prototype 3 pre-step) for the rest of the session."
  (when (and (boundp '*builtin-symbol-props*)
             (gethash sym *builtin-symbol-props*))
    (dolist (p '(operators ia-original-operators))
      (when (get sym p)
        (setf (getf (gethash sym *builtin-symbol-props*) p) (get sym p))))))

(defun ia-set-simplifiers (on)
  "Put each hook's interval simplifier (ON true) or Maxima's own on its
operator, and switch the way's own connection.  A later kill of the operator
keeps what is put here (ia-keep-after-kill)."
  (dolist (h (ia-hooks))
    (setf (get (first h) 'operators) (if on (second h) (third h)))
    (ia-keep-after-kill (first h)))
  (when *ia-way-switch* (funcall *ia-way-switch* on))
  (setf *ia-simplifiers-on* (and on t)))

(defun ia-switch (on)
  "Turn IA's operators on (ON true) or off: put each hook's interval simplifier
or Maxima's own back on its operator, switch the way's own connection, and
put IA's or Maxima's top-level step.  In prototype 3 (*ia-deferred*) Maxima's
own stay, whatever ON is: simp_intervals puts IA's on while it works."
  (let ((on (and on (not *ia-deferred*))))
    (ia-set-simplifiers on)
    (setf (symbol-function 'toplevel-macsyma-eval)
          (if on *ia-toplevel* *orig-toplevel*))))

(defun ia-ops-assign (var val)
  "The assign function of ia_ops: VAL must be true or false; switches IA's
operators on or off."
  (unless (member val '(t nil))
    (merror "~M must be true or false; found ~M" var val))
  (ia-switch val))

(setf (get '$ia_ops 'assign) 'ia-ops-assign)
(setf (get '$ia_way 'assign) 'ia-way-assign)
(setf $ia_ops t)                  ; every load turns it on

;;; The switch ia_decorations (true by default): see intervalA-maxima.cld.lisp.
(defun ia-decorations-assign (var val)
  "The assign function of ia_decorations: VAL must be true or false."
  (unless (member val '(t nil))
    (merror "~M must be true or false; found ~M" var val)))

(setf (get '$ia_decorations 'assign) 'ia-decorations-assign)
(setf $ia_decorations t)          ; every load turns it on

;;; The switch ia_exceptions (message by default): see intervalA-maxima.cld.lisp.
(defun ia-exceptions-assign (var val)
  "The assign function of ia_exceptions: VAL must be message, silent or stop."
  (cond ((member val '($message $silent $stop)) nil)
        ((equal val $error)   ; error was typed: Maxima's last error message
         (merror "~M must be message, silent or stop (error is a Maxima variable; use stop)" var))
        (t (merror "~M must be message, silent or stop; found ~M" var val))))

(setf (get '$ia_exceptions 'assign) 'ia-exceptions-assign)
(setf $ia_exceptions '$message)   ; every load sets it to message

(format t "~&interval_lists: true~%ia_decorations: true~%ia_exceptions: message~%")

;;; The way IA joins Maxima's + * ^, chosen here so that loading this file
;;; alone, as well as through IAstart.cld.lisp, gives a working IA.
;;; cl-user::*ia-way*, set before loading, chooses:
;;;   :prototype-3b           the default: anything with an interval held;
;;;                           simp_intervals does it all (ia-walk-3b.cld.lisp)
;;;   :auto                   prototype 2 on a Maxima with the number-like
;;;                           hook, otherwise the old way
;;;   :old-way                IA's own + * ^ (old-way.cld.lisp)
;;;   :prototype-2            Maxima's number-like hook (ia-core.cld.lisp),
;;;                           on a Maxima built with it; otherwise the old way
;;;   :prototype-3            Maxima's own + * ^; simp_intervals(expr) does
;;;                           the interval arithmetic (ia-walk.cld.lisp)
;;; Loading again with another value switches the way.
(defvar cl-user::*ia-way* :prototype-3b)
(defparameter *ia-way-help*
  "To change the way, before loading IAstart.cld.lisp again:
  :lisp (defparameter cl-user::*ia-way* :auto)    (prototype 2 or the old way)
  :lisp (defparameter cl-user::*ia-way* :prototype-3)
  :lisp (defparameter cl-user::*ia-way* :old-way)
  :lisp (defparameter cl-user::*ia-way* :prototype-3b)   (the default)"
  "How to switch the way, shown when IA loads.")
(let* ((asked cl-user::*ia-way*)
       (hook (fboundp 'register-number-like))
       (way (case asked
              (:prototype-3 "ia-walk.cld.lisp")
              (:prototype-3b "ia-walk-3b.cld.lisp")
              (:old-way "old-way.cld.lisp")
              ((:auto :prototype-2) (if hook "ia-core.cld.lisp" "old-way.cld.lisp"))
              (t (format t "~&IA: cl-user::*ia-way* is ~s, not one of :auto, ~
                            :prototype-2, :prototype-3, :prototype-3b or :old-way; ~
                            using the default, :prototype-3b.~%"
                         asked)
                 "ia-walk-3b.cld.lisp"))))
  (when (and (eq asked :prototype-2) (not hook))
    (format t "~&IA: this Maxima has no number-like hook, so IA uses the old way.~%"))
  (setf *ia-deferred* nil)
  (load (merge-pathnames way *load-truename*))
  (cond ((string= way "ia-walk-3b.cld.lisp")
         (format t "~&IA: prototype 3b loaded (ia_way: prototype_3b).~%~
                    Anything with an interval in it is held as typed; ~
                    simp_intervals(expr) does the interval arithmetic,~%so ~
                    ia(1,2) + ia(3,4) stays as it is until ~
                    simp_intervals(ia(1,2) + ia(3,4)) gives ia(4,6,com).~%"))
        ((string= way "ia-walk.cld.lisp")
         (format t "~&IA: prototype 3 loaded (ia_way: prototype_3).~%~
                    Maxima's own + * ^ are used; simp_intervals(expr) does the ~
                    interval arithmetic,~%so ia(1,2) + ia(3,4) stays as it is until ~
                    simp_intervals(ia(1,2) + ia(3,4)) gives ia(4,6,com).~%"))
        ((string= way "ia-core.cld.lisp")
         (format t "~&IA: prototype 2 loaded (ia_way: prototype_2): + * ^ of ~
                    intervals done by Maxima's number-like hook.~%"))
        (t (format t "~&IA: the old way loaded (ia_way: old_way): + * ^ of ~
                      intervals done by IA's own simplifiers.~%")))
  (format t "~a~%" *ia-way-help*))
