;;; Run the ITF1788 test suite through Maxima, as a user would type each case.
;;; Written by Claude (an AI).
;;;
;;; itl-1788.cld.lisp runs the suite on the library alone.  This file runs the
;;; same cases through the Maxima interface: each argument is made with
;;; ia(lo, hi) and bound to x1, x2, ...; the operation is evaluated as typed
;;; (x1 + x2, sqrt(x1), x1^2, interval_hull(x1, x2), ...); the Maxima result
;;; is read back and judged as the library runner judges it.  So it measures
;;; what the Maxima layer adds or loses.
;;;
;;; The test files are not part of this repo (https://github.com/oheim/ITF1788).
;;; From this repo's top folder, in Maxima:
;;;   load("IAstart.cld.lisp")$
;;;   load("tests/itl-maxima.cld.lisp")$
;;;   itl_maxima("/path/to/ITF1788/")$          or  itl_maxima("/path/", verbose)$
;;;
;;; Outcomes: exact, wider, narrower, WRONG as in itl-1788.cld.lisp;
;;; error = a Maxima or Lisp error;  uneval = Maxima returned something that
;;; is not an interval or value (for example the call unevaluated);
;;; signal = the right value but not the exception the test expects;
;;; skip = an operation with no Maxima form here.
;;;
;;; Bare cases run with ia_decorations: false, decorated cases (a d-
;;; operation, or a decoration or [nai] in the case) with ia_decorations:
;;; true.  A decorated result must have the expected decoration too; the
;;; totals are given for each kind of case.

(in-package :maxima)

;;; Reading the test files (as in itl-1788.cld.lisp)

(defun itlm-parse-hex (s)
  "The exact rational of a hexadecimal float written [-]0x1.abcp+n."
  (let* ((neg (char= (char s 0) #\-))
         (start (+ 2 (if (member (char s 0) '(#\- #\+)) 1 0)))
         (p (position #\p s :test #'char-equal))
         (digits (subseq s start p))
         (dot (position #\. digits))
         (mant (parse-integer (remove #\. digits) :radix 16))
         (places (if dot (- (length digits) dot 1) 0))
         (ex (parse-integer s :start (1+ p))))
    (* (if neg -1 1) mant (expt 16 (- places)) (expt 2 ex))))

(defun itlm-parse-decimal (s)
  "The exact rational of a decimal number written like -1.5e-3."
  (let* ((s (string-left-trim "+" s))
         (neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (s (string-left-trim "-" s))
         (e (position #\e s :test #'char-equal))
         (mant (subseq s 0 e))
         (ex (if e (parse-integer s :start (1+ e)) 0))
         (dot (position #\. mant))
         (digits (remove #\. mant))
         (places (if dot (- (length mant) dot 1) 0)))
    (* (if neg -1 1) (if (string= digits "") 0 (parse-integer digits))
       (expt 10 (- ex places)))))

(defun itlm-parse-num (s)
  "A number as written in the tests, as a double (or inf / minf / nan)."
  (let ((s (string-trim " " s)))
    (cond ((member s '("infinity" "+infinity" "inf" "+inf") :test #'string-equal) 'inf)
          ((member s '("-infinity" "-inf") :test #'string-equal) 'minf)
          ((string-equal s "nan") 'nan)
          ((search "0x" s :test #'char-equal) (cl:float (itlm-parse-hex s) 1d0))
          (t (cl:float (itlm-parse-decimal s) 1d0)))))

(defun itlm-parse-interval (s)
  "The interval written inside [ ]: empty, entire, nai, lo,hi, or v for [v,v]."
  (let ((s (string-trim " " s)))
    (cond ((string-equal s "empty") (list nil nil))
          ((string-equal s "entire") (list 'minf 'inf))
          ((string-equal s "nai") :nai)
          (t (let ((c (position #\, s)))
               (if c
                   (list (itlm-parse-num (subseq s 0 c)) (itlm-parse-num (subseq s (1+ c))))
                   (let ((v (itlm-parse-num s))) (list v v))))))))

(defun itlm-tokens (text)
  "Split one side of a test into tokens: (:interval lo-hi dec), (:string s),
(:list values...), or (:word w)."
  (let ((i 0) (n (length text)) (out nil))
    (loop
      (loop while (and (< i n) (member (char text i) '(#\Space #\Tab))) do (incf i))
      (when (>= i n) (return (nreverse out)))
      (let ((c (char text i)))
        (cond ((char= c #\[)
               (let* ((close (position #\] text :start i))
                      (iv (itlm-parse-interval (subseq text (1+ i) close)))
                      (j (1+ close)) (dec nil))
                 (when (and (< j n) (char= (char text j) #\_))
                   (let ((e (or (position #\Space text :start j) n)))
                     (setf dec (subseq text (1+ j) e) j e)))
                 (push (list :interval iv dec) out)
                 (setf i j)))
              ((char= c #\")
               (let ((close (position #\" text :start (1+ i))))
                 (push (list :string (subseq text (1+ i) close)) out)
                 (setf i (1+ close))))
              ((char= c #\{)
               (let ((close (position #\} text :start i)))
                 (push (list :list (subseq text (1+ i) close)) out)
                 (setf i (1+ close))))
              (t (let ((e (or (position-if (lambda (ch) (member ch '(#\Space #\Tab)))
                                           text :start i)
                              n)))
                   (push (list :word (subseq text i e)) out)
                   (setf i e))))))))

;;; Judging (as in itl-1788.cld.lisp)

(defun itlm-le (x y)
  "x <= y for test ends that may be inf or minf."
  (or (eq x 'minf) (eq y 'inf) (and (numberp x) (numberp y) (<= x y))))

(defun itlm-same (x y)
  "Are the test ends X and Y equal?"
  (if (and (numberp x) (numberp y)) (= x y) (eq x y)))

(defun itlm-judge-interval (ours want)
  "OURS against the expected WANT, both (lo hi) or (nil nil) for empty:
:exact, :wider, :narrower or :wrong."
  (let ((w-empty (null (first want)))
        (o-empty (null (first ours))))
    (cond ((and w-empty o-empty) :exact)
          ((or w-empty o-empty) :wrong)
          ((and (itlm-same (first ours) (first want)) (itlm-same (second ours) (second want))) :exact)
          ((and (itlm-le (first ours) (first want)) (itlm-le (second want) (second ours))) :wider)
          ((and (itlm-le (first want) (first ours)) (itlm-le (second ours) (second want))) :narrower)
          (t :wrong))))

(defun itlm-want-value (tok)
  "An expected value: a number, t or nil, nan, inf, or a keyword such as :before."
  (let ((w (second tok)))
    (cond ((string-equal w "true") t)
          ((string-equal w "false") nil)
          ((ignore-errors (itlm-parse-num w)))
          (t (intern (string-upcase w) :keyword)))))

(defun itlm-judge-value (ours want)
  "OURS (read back from Maxima) against WANT: :exact or :wrong."
  (cond ((and (numberp ours) (numberp want)) (if (= ours want) :exact :wrong))
        ((equal ours want) :exact)
        (t :wrong)))

(defun itlm-combine (a b)
  "One outcome for a pair of interval results."
  (cond ((or (eq a :wrong) (eq b :wrong)) :wrong)
        ((and (eq a :exact) (eq b :exact)) :exact)
        ((or (eq a :narrower) (eq b :narrower)) :narrower)
        (t :wider)))

;;; Between the tests and Maxima

(defun itlm-end-to-max (x)
  "A test end as a Maxima end."
  (case x (inf '$inf) (minf '$minf) (t x)))

(defun itlm-end-from-max (x)
  "A Maxima end as a test end."
  (cond ((eq x '$inf) 'inf) ((eq x '$minf) 'minf) (t x)))

(defun itlm-make-interval (lohi &optional dec)
  "The Maxima interval for the test interval LOHI (or :nai) with the
decoration DEC (a string, or nil), made as typing ia(lo, hi) or
ia(lo, hi, dec); :bad-argument if ia() refuses it."
  (let ((out (meval (list '($errcatch)
                          (cond ((eq lohi :nai) '(($ia) $nai))
                                ((null (first lohi)) '(($ia) $empty))
                                (t (append (list '($ia) (itlm-end-to-max (first lohi))
                                                 (itlm-end-to-max (second lohi)))
                                           (and dec (list (intern (concatenate 'string "$" (string-upcase dec))
                                                                  :maxima))))))))))
    (if (cdr out) (second out) :bad-argument)))

(defun itlm-interval-from-max (x)
  "A Maxima result as a test interval (lo hi), (nil nil) for empty, :nai, or
:uneval if it is not an interval or a number."
  (cond ((realp x) (list x x))
        ((and (consp x) (consp (car x)) (member (caar x) '(%ia $ia)))
         (let ((args (ia-args x)))        ; without a hidden tag (prototype 3)
           (cond ((equal args '($empty)) (list nil nil))
                 ((equal args '($nai)) :nai)
                 ((<= 2 (length args) 3)
                  (mapcar #'itlm-end-from-max (subseq args 0 2)))
                 (t :uneval))))
        (t :uneval)))

(defun itlm-dec-from-max (x)
  "The decoration of a Maxima result, as the tests write it: \"com\" for a
number (a com point), \"trv\" for the empty interval, nil for a bare
interval."
  (cond ((realp x) "com")
        ((and (consp x) (consp (car x)) (member (caar x) '(%ia $ia)))
         (let ((args (ia-args x)))
           (cond ((equal args '($empty)) "trv")
                 ((= (length args) 3) (string-downcase (subseq (symbol-name (third args)) 1))))))))

(defun itlm-value-from-max (x)
  "A Maxima value as a test value: numbers, t, nil, inf, minf; und is nan; a
symbol such as before is the keyword :before."
  (cond ((realp x) x)
        ((member x '(t nil)) x)
        ((eq x '$true) t)
        ((eq x '$false) nil)
        ((eq x '$inf) 'inf)
        ((eq x '$minf) 'minf)
        ((member x '($und $ind)) 'nan)
        ((and (symbolp x) (char= (char (symbol-name x) 0) #\$))
         (intern (subseq (symbol-name x) 1) :keyword))
        (t :uneval)))

(defun itlm-pair-from-max (x)
  "A Maxima list [a, b] as a Lisp list (a b), or :uneval."
  (if (and (consp x) (consp (car x)) (eq (caar x) 'mlist) (= (length (cdr x)) 2))
      (cdr x)
      :uneval))

;;; The operations: test name, the Maxima input as typed (x1, x2, x3 are the
;;; arguments in order), argument kinds, result kind.  The reverse functions
;;; are called in 1788's short form, f_rev(C), where it has one, and in the
;;; long form f_rev(C, X) for the "Bin" cases.
;;;   i = interval, n = number, k = integer, s = string
;;;   i / ii = one / two intervals out, v / vv = one / two values out

(defparameter *itlm-ops* nil)

(defmacro itlm-op (name text args result)
  "Add the operation NAME, typed in Maxima as TEXT, to *itlm-ops*."
  `(push (list ,name ,text ',args ',result) *itlm-ops*))

;; Operators and Maxima's own functions
(itlm-op "pos" "+x1" (i) i)
(itlm-op "neg" "-x1" (i) i)
(itlm-op "add" "x1 + x2" (i i) i)
(itlm-op "sub" "x1 - x2" (i i) i)
(itlm-op "mul" "x1 * x2" (i i) i)
(itlm-op "div" "x1 / x2" (i i) i)
(itlm-op "recip" "1 / x1" (i) i)
(itlm-op "sqr" "x1^2" (i) i)
(itlm-op "sqrt" "sqrt(x1)" (i) i)
(itlm-op "pown" "x1^x2" (i k) i)
(itlm-op "pow" "x1^x2" (i i) i)
(itlm-op "exp" "exp(x1)" (i) i)
(itlm-op "log" "log(x1)" (i) i)
(itlm-op "sin" "sin(x1)" (i) i)
(itlm-op "cos" "cos(x1)" (i) i)
(itlm-op "tan" "tan(x1)" (i) i)
(itlm-op "asin" "asin(x1)" (i) i)
(itlm-op "acos" "acos(x1)" (i) i)
(itlm-op "atan" "atan(x1)" (i) i)
(itlm-op "atan2" "atan2(x1, x2)" (i i) i)
(itlm-op "sinh" "sinh(x1)" (i) i)
(itlm-op "cosh" "cosh(x1)" (i) i)
(itlm-op "tanh" "tanh(x1)" (i) i)
(itlm-op "asinh" "asinh(x1)" (i) i)
(itlm-op "acosh" "acosh(x1)" (i) i)
(itlm-op "atanh" "atanh(x1)" (i) i)
(itlm-op "sign" "signum(x1)" (i) i)
(itlm-op "ceil" "ceiling(x1)" (i) i)
(itlm-op "floor" "floor(x1)" (i) i)
(itlm-op "abs" "abs(x1)" (i) i)
(itlm-op "min" "min(x1, x2)" (i i) i)
(itlm-op "max" "max(x1, x2)" (i i) i)
(itlm-op "b-numsToInterval" "ia(x1, x2)" (n n) i)

;; IA's interval_ functions
(itlm-op "exp2" "interval_exp2(x1)" (i) i)
(itlm-op "exp10" "interval_exp10(x1)" (i) i)
(itlm-op "log2" "interval_log2(x1)" (i) i)
(itlm-op "log10" "interval_log10(x1)" (i) i)
(itlm-op "expm1" "interval_expm1(x1)" (i) i)
(itlm-op "logp1" "interval_logp1(x1)" (i) i)
(itlm-op "hypot" "interval_hypot(x1, x2)" (i i) i)
(itlm-op "rSqrt" "interval_rsqrt(x1)" (i) i)
(itlm-op "rootn" "interval_rootn(x1, x2)" (i k) i)
(itlm-op "cbrt" "interval_rootn(x1, 3)" (i) i)
(itlm-op "fma" "interval_fma(x1, x2, x3)" (i i i) i)
(itlm-op "trunc" "interval_trunc(x1)" (i) i)
(itlm-op "roundTiesToEven" "interval_round_ties_to_even(x1)" (i) i)
(itlm-op "roundTiesToAway" "interval_round_ties_to_away(x1)" (i) i)
(itlm-op "intersection" "interval_intersect(x1, x2)" (i i) i)
(itlm-op "convexHull" "interval_hull(x1, x2)" (i i) i)
(itlm-op "cancelMinus" "interval_cancel_minus(x1, x2)" (i i) i)
(itlm-op "cancelPlus" "interval_cancel_plus(x1, x2)" (i i) i)
(itlm-op "inf" "interval_inf(x1)" (i) v)
(itlm-op "sup" "interval_sup(x1)" (i) v)
(itlm-op "mid" "interval_mid(x1)" (i) v)
(itlm-op "rad" "interval_rad(x1)" (i) v)
(itlm-op "midRad" "interval_midrad(x1)" (i) vv)
(itlm-op "wid" "interval_wid(x1)" (i) v)
(itlm-op "mag" "interval_mag(x1)" (i) v)
(itlm-op "mig" "interval_mig(x1)" (i) v)
(itlm-op "isEmpty" "interval_emptyp(x1)" (i) v)
(itlm-op "isEntire" "interval_entirep(x1)" (i) v)
(itlm-op "equal" "interval_equal(x1, x2)" (i i) v)
(itlm-op "subset" "interval_subset(x1, x2)" (i i) v)
(itlm-op "less" "interval_less(x1, x2)" (i i) v)
(itlm-op "precedes" "interval_precedes(x1, x2)" (i i) v)
(itlm-op "interior" "interval_interior(x1, x2)" (i i) v)
(itlm-op "strictLess" "interval_strict_less(x1, x2)" (i i) v)
(itlm-op "strictPrecedes" "interval_strict_precedes(x1, x2)" (i i) v)
(itlm-op "disjoint" "interval_disjoint(x1, x2)" (i i) v)
(itlm-op "isCommonInterval" "interval_commonp(x1)" (i) v)
(itlm-op "isSingleton" "interval_singletonp(x1)" (i) v)
(itlm-op "isMember" "interval_member(x1, x2)" (n i) v)
(itlm-op "overlap" "interval_overlap(x1, x2)" (i i) v)
(itlm-op "absRev" "interval_abs_rev(x1)" (i) i)
(itlm-op "absRevBin" "interval_abs_rev(x1, x2)" (i i) i)
(itlm-op "sqrRev" "interval_sqr_rev(x1)" (i) i)
(itlm-op "sqrRevBin" "interval_sqr_rev(x1, x2)" (i i) i)
(itlm-op "pownRev" "interval_pown_rev(x1, x2)" (i k) i)
(itlm-op "pownRevBin" "interval_pown_rev(x1, x3, x2)" (i i k) i)
(itlm-op "coshRev" "interval_cosh_rev(x1)" (i) i)
(itlm-op "coshRevBin" "interval_cosh_rev(x1, x2)" (i i) i)
(itlm-op "sinRev" "interval_sin_rev(x1)" (i) i)
(itlm-op "sinRevBin" "interval_sin_rev(x1, x2)" (i i) i)
(itlm-op "cosRev" "interval_cos_rev(x1)" (i) i)
(itlm-op "cosRevBin" "interval_cos_rev(x1, x2)" (i i) i)
(itlm-op "tanRev" "interval_tan_rev(x1)" (i) i)
(itlm-op "tanRevBin" "interval_tan_rev(x1, x2)" (i i) i)
(itlm-op "mulRevToPair" "interval_mul_rev_to_pair(x1, x2)" (i i) ii)
(itlm-op "mulRev" "interval_mul_rev(x1, x2)" (i i) i)
(itlm-op "mulRevTen" "interval_mul_rev(x1, x2, x3)" (i i i) i)
(itlm-op "powRev1" "interval_pow_rev1(x1, x2, x3)" (i i i) i)
(itlm-op "powRev2" "interval_pow_rev2(x1, x2, x3)" (i i i) i)
(itlm-op "b-textToInterval" "interval_from_text(x1)" (s) i)
;; decorations
(itlm-op "d-numsToInterval" "ia(x1, x2)" (n n) i)
(itlm-op "d-textToInterval" "interval_from_text(x1)" (s) i)
(itlm-op "newDec" "interval_new_dec(x1)" (i) i)
(itlm-op "intervalPart" "interval_part(x1)" (i) i)
(itlm-op "decorationPart" "interval_decoration(x1)" (i) v)
(itlm-op "setDec" "interval_set_dec(x1, x2)" (i d) i)
(itlm-op "isNaI" "interval_naip(x1)" (i) v)

(defparameter *itlm-parsed* (make-hash-table :test #'equal)
  "Each Maxima input, parsed once.")

(defun itlm-parse (text)
  "TEXT read as Maxima input, not simplified (ia(x1, x2) would be refused:
its ends are symbols until x1 and x2 are given values)."
  (or (gethash text *itlm-parsed*)
      (setf (gethash text *itlm-parsed*)
            (let (($simp nil)) (meval `(($parse_string) ,text))))))

;;; Running one case

(defparameter *itlm-tally* (make-hash-table :test #'equal))
(defparameter *itlm-samples* (make-hash-table :test #'equal))
(defparameter *itlm-verbose* nil)

(defparameter *itlm-decorated* nil
  "True while a decorated case runs.")

(defun itlm-record (name result line &optional got)
  "Count RESULT for NAME (and for the bare or decorated total); keep LINE
(and what Maxima gave) as an example of a failure: three per operation, or
all when verbose."
  (incf (gethash (list name result) *itlm-tally* 0))
  (incf (gethash (list (if *itlm-decorated* :decorated :bare) result) *itlm-tally* 0))
  (when (and (member result '(:wrong :error :uneval :narrower :wider :signal))
             (or *itlm-verbose* (< (length (gethash name *itlm-samples*)) 3)))
    (push (format nil "~a~%      Maxima: ~a  (~(~a~))" line got result)
          (gethash name *itlm-samples*))))

(defun itlm-argument (kind tok)
  "The Maxima value for one argument token, or :skip."
  (ecase kind
    (i (if (eq (first tok) :interval)
           (itlm-make-interval (second tok) (third tok))
           :skip))
    (d (if (eq (first tok) :word)
           (intern (concatenate 'string "$" (string-upcase (second tok))) :maxima)
           :skip))
    ((n k) (if (eq (first tok) :word)
               (let ((v (itlm-parse-num (second tok))))
                 (cond ((eq v 'nan) :skip)
                       ((eq kind 'k) (round v))
                       (t (itlm-end-to-max v))))
               :skip))
    (s (if (eq (first tok) :string) (second tok) :skip))))

(defun itlm-run-line (text)
  "Run one test line through Maxima and record the outcome."
  (let* ((eqpos (search " = " text))
         (lhs (subseq text 0 eqpos))
         (rhs (string-right-trim "; " (subseq text (+ eqpos 3))))
         (sig-pos (search "signal" rhs))
         (want-signal (and sig-pos (string-trim " " (subseq rhs (+ sig-pos 6)))))
         (rhs (if sig-pos (subseq rhs 0 sig-pos) rhs))
         (sp (position-if (lambda (c) (member c '(#\Space #\Tab))) lhs))
         (name (subseq lhs 0 sp))
         (entry (find name *itlm-ops* :key #'first :test #'string=))
         (toks (itlm-tokens (subseq lhs sp)))
         (want (itlm-tokens rhs))
         (raised nil)
         (got nil)
         (*itlm-decorated* (or (eql 0 (search "d-" name))
                               (some (lambda (tk) (and (eq (first tk) :interval)
                                                       (or (third tk) (eq (second tk) :nai))))
                                     (append toks want))))
         ($ia_decorations (and *itlm-decorated* t)))
    (cond
      ((or (null entry) (/= (length toks) (length (third entry))))
       (itlm-record name :skip text))
      (t
       (let ((result
               (handler-case
                   (let ((*standard-output* (make-broadcast-stream))
                         ($errormsg nil))
                     (handler-bind ((interval-exception
                                      (lambda (c) (push (exception-name c) raised))))
                       (let ((args (loop for kind in (third entry) for tok in toks
                                         collect (itlm-argument kind tok))))
                         (cond
                           ((member :skip args) :skip)
                           ((member :bad-argument args)
                            (setf got "ia() refused an argument")
                            :error)
                           (t
                             (let ((out (progv '($x1 $x2 $x3) args
                                          (meval `(($errcatch) ,(itlm-parse (second entry)))))))
                               (if (null (cdr out))
                                   :error
                                   ;; prototype 3: the user asks simp_intervals
                                   (let ((v (if *ia-deferred*
                                                ($simp_intervals (second out))
                                                (second out))))
                                     (setf got (let (($display2d nil)) (mstring v)))
                                     (setf got (format nil "~{~a~}" got))
                                     (itlm-judge entry v want)))))))))
                 (serious-condition (c) (setf got (format nil "Lisp error: ~a" c)) :error))))
         (when (and (member result '(:exact :narrower :wider))
                    (not (equal (and want-signal (list want-signal))
                                (remove-duplicates raised :test #'string=))))
           (setf result :signal))
         (itlm-record name result text got))))))

(defun itlm-judge-one (v tok)
  "Judge one Maxima interval result V against the wanted token TOK: the
ends, and in a decorated case the decoration (NaI must match NaI)."
  (let ((ours (itlm-interval-from-max v))
        (want (second tok)))
    (cond ((eq ours :uneval) :uneval)
          ((or (eq ours :nai) (eq want :nai)) (if (eq ours want) :exact :wrong))
          ;; ia(empty) is written the same bare or decorated, so an empty
          ;; result matches a bare [empty] (as intervalPart gives) too
          ((and *itlm-decorated*
                (not (equal (and (third tok) (string-downcase (third tok)))
                            (itlm-dec-from-max v)))
                (not (and (null (third tok)) (equal ours '(nil nil)))))
           :wrong)
          (t (itlm-judge-interval ours want)))))

(defun itlm-judge (entry v want)
  "Judge the Maxima value V for the operation ENTRY against the wanted tokens."
  (ecase (fourth entry)
    (i (itlm-judge-one v (first want)))
    (ii (let ((p (itlm-pair-from-max v)))
          (if (eq p :uneval)
              :uneval
              (let ((a (itlm-judge-one (first p) (first want)))
                    (b (itlm-judge-one (second p) (second want))))
                (if (or (eq a :uneval) (eq b :uneval))
                    :uneval
                    (itlm-combine a b))))))
    (v (let ((ours (itlm-value-from-max v)))
         (if (eq ours :uneval)
             :uneval
             (itlm-judge-value ours (itlm-want-value (first want))))))
    (vv (let ((p (itlm-pair-from-max v)))
          (if (eq p :uneval)
              :uneval
              (let ((a (itlm-value-from-max (first p)))
                    (b (itlm-value-from-max (second p))))
                (if (and (eq (itlm-judge-value a (itlm-want-value (first want))) :exact)
                         (eq (itlm-judge-value b (itlm-want-value (second want))) :exact))
                    :exact
                    :wrong)))))))

;;; Running every file

(defun $itl_maxima (dir &optional verbose)
  "Run all the ITF1788 files in DIR/itl/ through Maxima and print a table of
outcomes by operation, with examples of failures.  A second argument,
verbose, lists every failure."
  (clrhash *itlm-tally*)
  (clrhash *itlm-samples*)
  (let ((*itlm-verbose* verbose)
        (itl (concatenate 'string (string-right-trim "/" dir) "/itl/")))
    (dolist (path (directory (concatenate 'string itl "*.itl")))
      (with-open-file (in path)
        (loop for line = (read-line in nil) while line do
          (let ((text (string-trim '(#\Space #\Tab) line)))
            (when (and (search " = " text)
                       (plusp (length text))
                       (alpha-char-p (char text 0))
                       (not (search "testcase" text)))
              (itlm-run-line text))))))
    (let* ((kinds '(:exact :wider :narrower :wrong :error :uneval :signal :skip))
           (names (sort (remove-duplicates
                         (loop for k being the hash-keys of *itlm-tally*
                               when (stringp (first k)) collect (first k))
                         :test #'string=)
                        #'string<))
           (totals (make-list (length kinds) :initial-element 0)))
      (format t "~%~20a ~6a ~6a ~6a ~6a ~6a ~6a ~6a ~6a~%"
              "operation" "exact" "wider" "narrow" "WRONG" "error" "uneval" "signal" "skip")
      (format t "~a~%" (make-string 76 :initial-element #\-))
      (dolist (nm names)
        (let ((row (mapcar (lambda (r) (gethash (list nm r) *itlm-tally* 0)) kinds)))
          (setf totals (mapcar #'+ totals row))
          (format t "~20a ~{~6d ~}~%" nm row)))
      (format t "~a~%" (make-string 76 :initial-element #\-))
      (dolist (m '(:bare :decorated))
        (format t "~20a ~{~6d ~}~%" (format nil "  ~(~a~)" m)
                (mapcar (lambda (r) (gethash (list m r) *itlm-tally* 0)) kinds)))
      (format t "~20a ~{~6d ~}~%" "TOTAL" totals)
      (format t "~%Failures~a:~%" (if verbose "" " (up to 3 per operation)"))
      (dolist (nm names)
        (dolist (s (reverse (gethash nm *itlm-samples*)))
          (format t "  ~a~%" s)))
      '$done)))
