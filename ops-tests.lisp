#|
Goal: to develop interval arithmetic (IA) following the IEEE 1788 guidelines.
Tests for intervalA-ops.lisp: the + - * operators, named intervals
(setrange), and the top-level hook that fills in named ranges.
Part of Stewart Breier's interval package.
Written by Claude (an AI).

These run inside Maxima, because the operators need Maxima's simplifier.
From this folder:
  maxima --very-quiet --batch-string='load("ops-tests.lisp")$'
Every line should say ok.
|#

(in-package :maxima)
(load (merge-pathnames "intervalA-ops.lisp" *load-truename*))

;;; Helpers

(defun run-inputs (inputs)
  "Run Maxima input strings in order, as if typed. Returns the last result."
  (let ((result nil))
    (dolist (text inputs result)
      (setf result (toplevel-macsyma-eval (mfuncall '$parse_string text))))))

(defun result-string (inputs)
  "The last result of INPUTS, as Maxima would print it."
  (let ((*standard-output* (make-broadcast-stream)))   ; hide warnings
    (handler-case (mfuncall '$string (run-inputs inputs))
      (error () "ERROR"))))

(defun fresh ()
  "Forget all named ranges."
  (setf *ranges* nil))

;;; Printing: one row per test, with three columns after the result.

(defvar *passed* 0)
(defvar *failed* 0)

(defun show-header ()
  (setf *passed* 0 *failed* 0)
  (format t "~%~5A ~48A ~28A ~A~%" "" "MAXIMA COMMAND" "OUTPUT" "EXPECTED OUTPUT")
  (format t "~5A ~48A ~28A ~A~%" "" "--------------" "------" "---------------"))

(defun show-row (ok commands output expected)
  (if ok (incf *passed*) (incf *failed*))
  (format t "~5A ~48A ~28A ~A~%" (if ok "ok" "FAIL")
          (format nil "~{~A~^ ~}" commands) output expected))

(defun show-summary ()
  (format t "~%~D ok, ~D FAIL~%" *passed* *failed*))

(defun mcheck (name inputs want)
  "INPUTS is one string, or a list of strings run in order. NAME is
only a label for whoever reads this file."
  (declare (ignore name))
  (let* ((commands (if (listp inputs) inputs (list inputs)))
         (got (result-string commands)))
    (show-row (equal got want) commands got want)))

(defun mcontains (name input lo hi)
  "The result must be an interval whose ends enclose the exact [lo, hi]."
  (declare (ignore name))
  (let* ((r (let ((*standard-output* (make-broadcast-stream)))
              (run-inputs (list input))))
         (ok (and (interval-p r)
                  (<= (rational (from-max (second r))) lo)   ; from-max: bigfloat
                  (>= (rational (from-max (third r))) hi))))  ; ends too
    (show-row ok (list input)
              (if (interval-p r) (mfuncall '$string r) "not an interval")
              (if (= lo hi)
                  (format nil "contains ~A" (float lo 1d0))
                  (format nil "contains [~A, ~A]" (float lo 1d0) (float hi 1d0))))))

(show-header)

;;; + with intervals, numbers and symbols
(fresh)
(mcheck "int + int"       "ia(1,2)+ia(3,4);"    "ia(4,6)")
(mcheck "int + number"    "ia(1,2)+5;"                "ia(6,7)")
(mcheck "number + int"    "5+ia(1,2);"                "ia(6,7)")
(mcheck "int + symbol"    "ia(1,2)+a;"                "a+ia(1,2)")
(mcheck "three intervals" "ia(1,2)+ia(3,4)+ia(10,20);"
                                                            "ia(14,26)")
(mcheck "ratios"          "ia(1/2,2/3)+ia(1/3,1/2);"
                                                            "ia(5/6,7/6)")
(mcheck "inf upper"       "ia(1,inf)+ia(2,3);"  "ia(3,inf)")
(mcheck "minf and inf"    "ia(minf,2)+ia(1,inf);"
                                                            "ia(minf,inf)")
(mcheck "plain 3+4"       "3+4;"                            "7")
(mcheck "plain a+b+a"     "a+b+a;"                          "b+2*a")
(mcontains "float +"      "ia(0.1,0.1)+ia(0.2,0.2);"
           (+ (rational 0.1d0) (rational 0.2d0))
           (+ (rational 0.1d0) (rational 0.2d0)))

;;; - with intervals
(mcheck "int - int"       "ia(5,7)-ia(1,2);"    "ia(3,6)")
(mcheck "same bounds"     "ia(1,3)-ia(1,3);"    "ia(-2,2)")
(mcheck "negate"          "-ia(1,2);"                 "ia(-2,-1)")
(mcheck "number - int"    "10-ia(1,2);"               "ia(8,9)")
(mcheck "int - number"    "ia(1,2)-10;"               "ia(-9,-8)")
(mcheck "plain 5-3"       "5-3;"                            "2")

;;; * with intervals
(mcheck "int * int"       "ia(1,2)*ia(3,4);"    "ia(3,8)")
(mcheck "mixed signs"     "ia(-2,1)*ia(3,4);"   "ia(-8,4)")
(mcheck "both mixed"      "ia(-1,2)*ia(-3,4);"  "ia(-6,8)")
(mcheck "number * int"    "2*ia(1,2);"                "ia(2,4)")
(mcheck "negative * int"  "-2*ia(1,2);"               "ia(-4,-2)")
(mcheck "zero * int"      "0*ia(1,2);"                "0")
(mcheck "ratio * int"     "ia(1/2,2/3)*3;"            "ia(3/2,2)")
(mcheck "inf upper"       "ia(1,inf)*ia(2,3);"  "ia(2,inf)")
(mcheck "zero * entire"   "ia(0,0)*ia(minf,inf);"
                                                            "0")
(mcheck "int * a * int"   "ia(1,2)*a*ia(3,4);"  "ia(3,8)*a")
(mcheck "plain 3*4"       "3*4;"                            "12")
(mcheck "plain a*b*a"     "a*b*a;"                          "a^2*b")
(mcontains "float *"      "ia(0.1,0.1)*ia(0.3,0.3);"
           (* (rational 0.1d0) (rational 0.3d0))
           (* (rational 0.1d0) (rational 0.3d0)))

;;; named intervals: setrange, with ranges applied after each input
(fresh)
(mcheck "setrange shows"  "setrange(x,1,3)$"                "done")
(mcheck "name alone"      "x;"                              "ia(1,3)")
(mcheck "x - x"           "x-x;"                            "0")
(mcheck "x+1 - x"         "x+1-x;"                          "1")
(mcheck "2x - x"          "2*x-x;"                          "ia(1,3)")
(mcheck "name + number"   "x+2;"                            "ia(3,5)")
(mcheck "name + symbol"   "a+x;"                            "a+ia(1,3)")
(mcheck "plain number"    "3+5;"                            "8")
(mcheck "unnamed symbol"  "q;"                              "q")
(mcheck "second name"     '("setrange(y,5,6)$" "x+y;")      "ia(6,9)")
(mcheck "x - y"           "x-y;"                            "ia(-5,-2)")
(mcheck "x * y"           "x*y;"                            "ia(5,18)")
(mcheck "(x+y) - x"       "(x+y)-x;"                        "ia(5,6)")
(mcheck "stored sum"      '("s: x+y$" "s-x;")               "ia(5,6)")
(mcheck "same bounds, two names"
        '("setrange(u,1,3)$" "setrange(v,1,3)$" "u-v;")     "ia(-2,2)")
(mcheck "same bounds, same name" "u-u;"                     "0")

;;; setrange with bad input, and setting a name again
(fresh)
(mcheck "reversed"        '("setrange(z,3,1)$" "z+1;")      "z+1")
(mcheck "reversed shows"  "setrange(z,3,1);"                "false")
(mcheck "infinite ends"   '("setrange(w,1/2,inf)$" "w+1;") "ia(3/2,inf)")
(mcheck "set again"       '("setrange(t,1,3)$" "setrange(t,10,20)$" "t;")
                                                            "ia(10,20)")

;;; with no ranges, Maxima behaves as before
(fresh)
(mcheck "no ranges x-x"   "x-x;"                            "0")
(mcheck "no ranges x+y"   "x+y;"                            "y+x")
;;; empty intervals, and the interval_empty_form switch
(fresh)
(mcheck "reversed op"     "ia(2,1)+1;"                "ia(empty)")
(mcheck "typed reversed"  "ia(3,1);"                  "ia(empty)")
(mcheck "typed inf low"   "ia(inf,inf);"              "ia(empty)")
(mcheck "typed good"      "ia(1,3);"                  "ia(1,3)")
(mcheck "typed symbols"   "ia(a,b);"                  "ia(a,b)")
(mcheck "empty + int"     "ia(empty)+ia(1,2);"  "ia(empty)")
(mcheck "int * empty"     "ia(1,2)*ia(empty);"  "ia(empty)")
(mcheck "empty in wrapper" "interval_add(ia(empty),ia(1,2));"
                                                            "ia(empty)")
(mcheck "wrapper reversed" "interval_add(ia(2,1),ia(1,2));"
                                                            "ia(empty)")
(mcheck "switch emptyset" '("interval_empty_form: emptyset$" "ia(2,1)+1;")
                                                            "emptyset")
(mcheck "emptyset input"  "emptyset+ia(1,2);"         "emptyset")
(mcheck "switch false"    '("interval_empty_form: false$"
                            "interval_intersect(ia(1,2),ia(3,4));")
                                                            "false")
(mcheck "switch bad value" '("interval_empty_form: foo$" "ia(2,1)+1;")
                                                            "ia(empty)")
(mcheck "switch back"     '("interval_empty_form: interval_empty$" "ia(2,1)+1;")
                                                            "ia(empty)")
(setf $interval_empty_form '$interval_empty)
;;; division and powers (any whole-number power)
(fresh)
(mcheck "reciprocal"      "ia(2,4)^(-1);"             "ia(1/4,1/2)")
(mcheck "division"        "ia(1,2)/ia(3,4);"    "ia(1/4,2/3)")
(mcheck "number / int"    "1/ia(2,4);"                "ia(1/4,1/2)")
(mcheck "int / number"    "ia(2,4)/2;"                "ia(1,2)")
(mcheck "divisor has 0"   "ia(1,2)/ia(-1,1);"   "ia(minf,inf)")
(mcheck "divisor 0 to 4"  "1/ia(0,4);"                "ia(1/4,inf)")
(mcheck "square"          "ia(1,2)^2;"                "ia(1,4)")
(mcheck "square mixed"    "ia(-3,2)^2;"               "ia(0,9)")
(mcheck "square of inf"   "ia(2,inf)^2;"              "ia(4,inf)")
(mcheck "plain x^2"       "x^2;"                            "x^2")
(mcheck "plain 2^3"       "2^3;"                            "8")
(mcheck "cube"            "ia(1,2)^3;"                "ia(1,8)")
(mcheck "cube mixed"      "ia(-3,2)^3;"               "ia(-27,8)")
(mcheck "fourth mixed"    "ia(-2,3)^4;"               "ia(0,81)")
(mcheck "fourth of minf"  "ia(minf,3)^4;"             "ia(0,inf)")
(mcheck "power -2"        "ia(1,2)^(-2);"             "ia(1/4,1)")
(mcheck "power -2 has 0"  "ia(-1,2)^(-2);"            "ia(1/4,inf)")
(mcheck "power 0"         "ia(-2,3)^0;"               "1")
(mcheck "plain x^3"       "x^3;"                            "x^3")
(mcheck "power x stays"   "ia(1,2)^x;"                "ia(1,2)^x")
(mcheck "sqrt untouched"  "sqrt(4);"                        "2")
(mcheck "divide named"    '("setrange(d,2,4)$" "6/d;")      "ia(3/2,3)")
;; interval exponents: X^Y = {x^y}
(mcheck "i^i"             "ia(2,3)^ia(1,2);"     "ia(2,9)")
(mcheck "i^i to inf"      "ia(1,2)^ia(1,inf);"   "ia(1,inf)")
;; infinite ends go through exp(Y*log X): float ends that enclose the answer
(mcontains "i^i from minf" "ia(2,3)^ia(minf,1);"  0 3)
;; base [0,0]: 0^y is 0 for y > 0; 0^0 and 0^negative are undefined
(mcheck "0^[0,1]"         "ia(0,0)^ia(0,1);"     "0")
(mcheck "0^[-2,1]"        "ia(0,0)^ia(-2,1);"    "0")
(mcheck "0^[-2,0]"        "ia(0,0)^ia(-2,0);"    "ia(empty)")
(mcheck "i^i crossing 0"  "ia(-2,3)^ia(1,2);"    "ia(0,9)")
(mcheck "i^i negative"    "ia(-3,-1)^ia(1,2);"   "ia(empty)")
(mcheck "i^i base 0"      "ia(0,3)^ia(-1,2);"    "ia(0,inf)")
(mcheck "i^i point exp"   "ia(1,2)^ia(2,2);"     "ia(1,4)")
(mcheck "i^i neg point"   "ia(-3,-2)^ia(3,3);"   "ia(-27,-8)")
(mcheck "number^i"        "2^ia(1,3);"                 "ia(2,8)")
(mcheck "ratio^i"         "(1/2)^ia(1,3);"             "ia(1/8,1/2)")
(mcheck "i^(5-i)"         "ia(2,3)^(5 - ia(0,1));" "ia(16,243)")
(mcheck "i^x stays"       "ia(1,2)^(5 - x + ia(1,2));" "ia(1,2)^(ia(6,7)-x)")
(mcheck "x^i stays"       "x^ia(1,2);"                 "x^ia(1,2)")

;;; Functions of intervals (intervalA-maxima-2.lisp): sqrt, exp, log, abs, sin,
;;; cos, tan, the constants %pi and %e. Exact answers are checked as text; the
;;; others must enclose the true range, given as rationals around the true value.
(defun dec (n) (/ n (expt 10 18)))   ; 18-digit decimal as an exact rational
(mcheck "sqrt perfect"    "sqrt(ia(4,9));"             "ia(2,3)")
(mcheck "sqrt crossing 0" "sqrt(ia(-4,9));"            "ia(0,3)")
(mcheck "sqrt negative"   "sqrt(ia(-4,-1));"           "ia(empty)")
(mcheck "cube root exact" "ia(8,27)^(1/3);"            "ia(2,3)")
(mcheck "abs crossing 0"  "abs(ia(-3,2));"             "ia(0,3)")
(mcheck "e^(minf,0)"      "%e^ia(minf,0);"             "ia(0,1)")
(mcheck "exp 0"           "exp(ia(0,0));"              "1")
(mcheck "log (0,1)"       "log(ia(0,1));"              "ia(minf,0)")
(mcheck "log 1"           "log(ia(1,1));"              "0")
(mcheck "cos has extremes" "cos(ia(0,4));"             "ia(-1,1)")
(mcheck "tan pole"        "tan(ia(1,2));"              "ia(minf,inf)")
(mcontains "sqrt(2,3)"    "sqrt(ia(2,3));"      (dec 1414213562373095049) (dec 1732050807568877293))
(mcontains "exp(0,1)"     "exp(ia(0,1));"       1 (dec 2718281828459045235))
(mcontains "log(1,2)"     "log(ia(1,2));"       0 (dec 693147180559945309))
(mcontains "sin(0,1)"     "sin(ia(0,1));"       0 (dec 841470984807896506))
(mcontains "tan(0,1)"     "tan(ia(0,1));"       0 (dec 1557407724654902230))
(mcontains "%pi*(1,2)"    "%pi*ia(1,2);"        (dec 3141592653589793239) (dec 6283185307179586476))
(mcontains "(1,2)^%pi"    "ia(1,2)^%pi;"        1 (dec 8824977827076287623))
(mcontains "(2,4)^(1/2,3/2)" "ia(2,4)^ia(1/2,3/2);" (dec 1414213562373095049) 8)
(mcontains "the example"  "ia(1,2)^(5 - ia(0,0) + %pi*ia(1,2));"
           1 (/ 2492167476748419683424 (expt 10 18)))
;; constants stay symbolic until they meet an interval
(mcheck "%pi alone"       "2*%pi;"                           "2*%pi")
(mcheck "sin %pi"         "sin(%pi);"                        "0")
(mcheck "sin x stays"     "sin(x);"                          "sin(x)")
(mcheck "log x stays"     "log(x);"                          "log(x)")
(mcheck "abs x stays"     "abs(x);"                          "abs(x)")
(mcheck "exp x stays"     "exp(x);"                          "%e^x")
(mcheck "sqrt x stays"    "sqrt(x);"                         "sqrt(x)")
(mcheck "sqrt 4 plain"    "sqrt(4);"                         "2")
(mcheck "symbolic ends"   "sin(ia(a,b));"              "sin(ia(a,b))")
(mcheck "symbolic ends ^" "ia(a,b)^ia(1,2);"     "ia(a,b)^ia(1,2)")
(mcheck "range then fn"   '("setrange(r,1,4)$" "sqrt(r);")   "ia(1,2)")
;; bigfloats: exact on the way in; results that had a bigfloat input come
;; out as bigfloats at fpprec, low end rounded down and high end rounded up
(mcheck "bf typed"        "ia(1.0b0,2.0b0);"           "ia(1.0b0,2.0b0)")
(mcheck "bf + number"     "ia(1,2)+1.5b0;"             "ia(2.5b0,3.5b0)")
(mcheck "bf * int"        "ia(1.5b0,2)*ia(1,2);" "ia(1.5b0,4.0b0)")
(mcheck "bf ^2"           "ia(1.0b0,2.0b0)^2;"         "ia(1.0b0,4.0b0)")
(mcheck "bf sqrt"         "sqrt(ia(1.0b0,4.0b0));"     "ia(1.0b0,2.0b0)")
(mcheck "bf with inf"     "ia(-1.0b0,inf)+ia(1,2);" "ia(0.0b0,inf)")
(mcheck "bf reversed"     "ia(2.0b0,1.0b0);"           "ia(empty)")
(mcheck "bf with symbol"  "x+ia(1.0b0,2.0b0)+1;"       "x+ia(2.0b0,3.0b0)")
;; string() inside the block: printed after it, fpprec would be 16 again
(mcheck "bf fpprec 5"     "block([fpprec:5],string(ia(1,2)/ia(3.0b0,3.0b0)));"
                          "\"ia(3.3333b-1,6.6667b-1)\"")
(mcheck "bf fpprec 30"    "block([fpprec:30],string(ia(1,2)/ia(3.0b0,3.0b0)));"
                          "\"ia(3.33333333333333333333333333333b-1,6.66666666666666666666666666667b-1)\"")
(mcheck "plain bf"        "1.5b0+2;"                         "3.5b0")
(mcontains "bf 1/3"       "ia(1,2)/ia(3.0b0,3.0b0);" 1/3 2/3)
(mcontains "bf 1/3 at 30" "block([fpprec:30],ia(1,2)/ia(3.0b0,3.0b0));" 1/3 2/3)
(mcontains "bf 1/3 at 5"  "block([fpprec:5],ia(1,2)/ia(3.0b0,3.0b0));" 1/3 2/3)
(mcontains "bf sin"       "sin(ia(1.0b0,2.0b0));"     (dec 841470984807896506) 1)
(mcontains "bf exp"       "exp(ia(0.0b0,1.0b0));"     1 (dec 2718281828459045235))
(mcontains "bf ^ interval" "ia(2.0b0,3.0b0)^ia(1/2,1);" (dec 1414213562373095048) 3)
;; IEEE 1788 functions (intervalsC.lisp), hooked in 2026-12-18
;; tight arithmetic: float results are the nearest doubles outside the sum
(mcheck "tight float +"   "ia(0.1,0.1)+ia(0.2,0.2);"
                          "ia(0.3,0.30000000000000004)")   ; the exact sum 0.3000000000000000166... lies between
(mcheck "tight float /"   "ia(1,2)/ia(3.0,3.0);"
                          "ia(0.3333333333333333,0.6666666666666667)")
(mcheck "pown odd"        "ia(-3,2)^3;"                "ia(-27,8)")
(mcheck "point exponent"  "ia(-3,-2)^ia(3,3);"   "ia(-27,-8)")
(mcheck "pow neg base"    "ia(-3,-2)^ia(1,2);"   "ia(empty)")
;; new function hooks
(mcontains "asin"         "asin(ia(0,1/2));"           0 (dec 523598775598298873))
(mcheck "asin exact 0"    "asin(ia(0,0));"             "0")
(mcontains "acos"         "acos(ia(0,1));"             0 (dec 1570796326794896619))
(mcontains "atan"         "atan(ia(0,1));"             0 (dec 785398163397448309))
(mcontains "sinh"         "sinh(ia(0,1));"             0 (dec 1175201193643801456))
(mcontains "cosh"         "cosh(ia(-1,1));"            1 (dec 1543080634815243778))
(mcontains "tanh"         "tanh(ia(0,1));"             0 (dec 761594155955764888))
(mcontains "asinh"        "asinh(ia(0,1));"            0 (dec 881373587019543025))
(mcontains "acosh"        "acosh(ia(1,2));"            0 (dec 1316957896924816708))
(mcontains "atanh"        "atanh(ia(0,1/2));"          0 (dec 549306144334054845))
(mcheck "acosh below 1"   "acosh(ia(0,1/2));"          "ia(empty)")
(mcheck "floor"           "floor(ia(-3/2,5/2));"       "ia(-2,2)")
(mcheck "ceiling"         "ceiling(ia(-3/2,5/2));"     "ia(-1,3)")
(mcheck "signum"          "signum(ia(-1,2));"          "ia(-1,1)")
(mcheck "max"             "max(ia(1,3),ia(2,2));" "ia(2,3)")
(mcheck "min of three"    "min(ia(1,3),2,ia(0,5));" "ia(0,2)")
(mcontains "atan2"        "atan2(ia(1,1),ia(1,1));"
                          (dec 785398163397448309) (dec 785398163397448310))
(mcheck "asin x stays"    "asin(x);"                         "asin(x)")
(mcheck "asin 1/2 plain"  "asin(1/2);"                       "%pi/6")
(mcheck "max plain"       "max(3,4);"                        "4")
(mcheck "floor symbolic"  "floor(ia(a,b));"            "floor(ia(a,b))")
;; named functions
(mcheck "mid"             "interval_mid(ia(1,2));"     "3/2")
(mcheck "mid of empty"    "interval_mid(ia(3,1));"     "und")
(mcheck "midrad"          "interval_midrad(ia(1,4));"  "[5/2,3/2]")
(mcheck "wid"             "interval_wid(ia(1,inf));"   "inf")
(mcheck "subset"          "interval_subset(ia(1,2),ia(0,3));" "true")
(mcheck "precedes"        "interval_precedes(ia(1,2),ia(2,3));" "true")
(mcheck "strict precedes" "interval_strict_precedes(ia(1,2),ia(2,3));" "false")
(mcheck "member"          "interval_member(3/2,ia(1,2));" "true")
(mcheck "overlap"         "interval_overlap(ia(1,2),ia(2,3));" "meets")
(mcheck "rootn"           "interval_rootn(ia(-8,27),3);" "ia(-2,3)")
(mcheck "pown function"   "interval_pown(ia(-2,3),2);" "ia(0,9)")
(mcheck "log2 exact"      "interval_log2(ia(1/8,1024));" "ia(-3,10)")
(mcheck "hypot"           "interval_hypot(ia(3,3),ia(4,4));" "ia(5,5)")
(mcheck "cancel minus"    "interval_cancel_minus(ia(1,5),ia(1,2));" "ia(0,3)")
(mcheck "sqr rev"         "interval_sqr_rev(ia(1,4),ia(minf,inf));" "ia(-2,2)")
(mcheck "pown rev"        "interval_pown_rev(ia(4,9),2);" "ia(-3,3)")
(mcheck "mul rev pair"    "interval_mul_rev_to_pair(ia(-1,1),ia(1,2));"
                          "[ia(minf,-1),ia(1,inf)]")
(mcheck "from text"       "interval_from_text(\"[1.2345]\");"
                          "ia(1.2345,1.2345000000000002)")
(mcheck "from text ?"     "interval_from_text(\"3.56?1\");"
                          "ia(3.55,3.5700000000000003)")
(mcheck "from text bad"   "interval_from_text(\"[3,1]\");"   "ia(empty)")
;; known errors from the 2026-12-17 review, fixed with the tight functions
(mcheck "empty first of 3" "ia(3,1)+ia(1,2)+ia(3,4);" "ia(empty)")
(mcheck "empty first *"   "ia(3,1)*ia(1,2)*ia(3,4);" "ia(empty)")
(mcheck "symbolic + 1"    "ia(a,b)+1;"                 "ia(a,b)+1")
(mcontains "ratio + float" "ia(1/3,1/3)+ia(-0.3333333333333333,-0.3333333333333333);"
                           (+ 1/3 (rational -0.3333333333333333d0)) (+ 1/3 (rational -0.3333333333333333d0)))
(mcheck "square of float" "ia(0.0,3.0)^2;"             "ia(0.0,9.0)")
(mcheck "overflow to inf" "ia(1.0e308,1.0e308)*ia(10.0,10.0);"
                          "ia(1.7976931348623157e308,inf)")
(mcheck "float 0 and inf" "ia(0.0,inf)^2;"             "ia(0.0,inf)")
(mcheck "to text"         "interval_to_text(ia(1/3,2/3),5);" "\"[0.33333, 0.66667]\"")
(mcheck "to text ?"       "interval_to_text(ia(3.55,3.57),3,uncertain);" "\"3.56?2\"")
(mcheck "to exact"        "interval_to_exact(ia(1/3,0.5));" "\"[1/3,0x1p-1]\"")
(mcheck "exact round trip" "interval_from_exact(interval_to_exact(ia(0.1,1/3)));"
                           "ia(0.1,1/3)")
(mcheck "encode"          "interval_encode(ia(1.0,2.0));"
                          "[63,240,0,0,0,0,0,0,64,0,0,0,0,0,0,0]")
(mcheck "decode"          "interval_decode(interval_encode(ia(0.1,inf)));" "ia(0.1,inf)")

;; README to-do items, 2026-12-18
(mcheck "unsetrange"      '("setrange(u,1,3)$" "unsetrange(u)$" "u+1;") "u+1")
(mcheck "reset range"     '("setrange(u,1,3)$" "setrange(u,5,6)$" "u+1;") "ia(6,7)")
(mcheck "pi end"          "ia(%pi,4);"                 "ia(3.141592653589793,4)")
(mcheck "e end"           "ia(1,%e);"                  "ia(1,2.7182818284590455)")
(mcheck "pi range"        '("setrange(p,0,%pi)$" "p+1;")     "ia(1.0,4.141592653589794)")
(mcheck "false end"       "ia(false,2);"               "ia(empty)")
(mcheck "true end"        "ia(true,1);"                "ia(empty)")
(mcheck "no arguments"    "errcatch(ia());"            "[]")
(mcheck "three arguments" "errcatch(ia(1,2,3));"       "[]")
(mcheck "emptyset sin"    '("interval_empty_form:emptyset$" "sin(emptyset);") "emptyset")
(mcheck "emptyset ^2"     '("interval_empty_form:emptyset$" "emptyset^2;") "emptyset")
(mcheck "emptyset max"    '("interval_empty_form:emptyset$" "max(emptyset,ia(1,2));") "emptyset")
(mcheck "emptyset mid"    '("interval_empty_form:emptyset$" "interval_mid(emptyset);") "und")
(mcheck "form back"       "interval_empty_form:interval_empty;" "interval_empty")
(mcheck "intersect"       "ia(1,3) ∩ ia(2,4);"   "ia(2,3)")
(mcheck "intersect none"  "ia(1,2) ∩ ia(3,4);"   "ia(empty)")
(mcheck "intersect number" "ia(1,3) ∩ 2;"              "2")
(mcheck "intersect three" "ia(1,3) ∩ ia(2,4) ∩ ia(0,5/2);" "ia(2,5/2)")
(mcheck "intersect range" '("setrange(q,1,3)$" "q ∩ ia(2,9);") "ia(2,3)")
(mcheck "intersect symbols" "x ∩ y;"                         "x ∩ y")
;;; interval_hull gives an interval, and ∪ is the hull (2026-12-19)
(mcheck "hull"            "interval_hull(ia(2,4),ia(3,5));" "ia(2,5)")
(mcheck "hull then +"     "interval_hull(ia(2,4),ia(3,5)) + 1;" "ia(3,6)")
(mcheck "hull one empty"  "interval_hull(ia(empty),ia(3,5));" "ia(3,5)")
(mcheck "hull both empty" "interval_hull(ia(empty),ia(empty));" "ia(empty)")
;; the other named functions give intervals too
(mcheck "named add"       "interval_add(ia(2,4),ia(3,5));" "ia(5,9)")
(mcheck "named sub"       "interval_sub(ia(2,4),ia(3,5));" "ia(-3,1)")
(mcheck "named mult"      "interval_mult(ia(2,4),ia(3,5));" "ia(6,20)")
(mcheck "named div"       "interval_div(ia(2,4),ia(3,5));" "ia(2/5,4/3)")
(mcheck "named intersect" "interval_intersect(ia(2,4),ia(3,5));" "ia(3,4)")
(mcheck "named sqr"       "interval_sqr(ia(-3,2));"    "ia(0,9)")
(mcheck "named recip"     "interval_recip(ia(2,4));"   "ia(1/4,1/2)")
(mcheck "named nested"    "interval_add(interval_sqr(ia(1,2)),ia(1,1)) * 2;" "ia(4,10)")
(mcheck "union"           "ia(2,4) ∪ ia(3,5);"   "ia(2,5)")
(mcheck "union with gap"  "ia(1,2) ∪ ia(3,4);"   "ia(1,4)")
(mcheck "union number"    "ia(1,3) ∪ 7;"               "ia(1,7)")
(mcheck "union empty"     "ia(empty) ∪ ia(3,5);" "ia(3,5)")
(mcheck "union inf"       "ia(minf,0) ∪ ia(1,2);" "ia(minf,2)")
(mcheck "union bigfloat"  "ia(1b0,2) ∪ ia(3,4);" "ia(1.0b0,4.0b0)")
(mcheck "union three"     "ia(1,2) ∪ ia(3,4) ∪ ia(0,1/2);" "ia(0,4)")
(mcheck "intersect before union" "ia(1,2) ∪ ia(3,4) ∩ ia(2,9);" "ia(1,4)")
(mcheck "parenthesized union" "(ia(1,2) ∪ ia(3,4)) ∩ ia(2,9);" "ia(2,4)")
(mcheck "+ before intersect" "ia(1,2) + ia(3,4) ∩ ia(2,5);" "ia(4,5)")
(mcheck "* before intersect" "2*ia(3,4) ∩ ia(2,5);" "ia(empty)")
(mcheck "^ before intersect" "ia(2,5)^2 ∩ ia(3,4);" "4")
(mcheck "+ after union"   "ia(1,2) ∪ ia(3,4) + ia(2,5);" "ia(1,9)")
(mcheck "- after intersect" "ia(1,4) ∩ ia(5,6) - 3;" "ia(2,3)")
(mcheck "intersect before =" "lhs(ia(1,3) ∩ ia(2,4) = z);" "ia(2,3)")
(mcheck "prints grouping" "(x ∩ y) + z;"                     "z+(x ∩ y)")
(mcheck "union range"     '("setrange(q,1,3)$" "q ∪ ia(2,9);") "ia(1,9)")
(mcheck "union symbols"   "x ∪ y;"                           "x ∪ y")
;;; -inf is read as minf, and -minf as inf (2026-12-19)
(mcheck "-inf end"        "ia(-inf,2);"                "ia(minf,2)")
(mcheck "-minf end"       "ia(2,-minf);"               "ia(2,inf)")
(mcheck "minf times"      "ia(minf,2)*ia(3,5);"  "ia(minf,10)")
(mcheck "-inf times"      "ia(-inf,2)*ia(3,5);"  "ia(minf,10)")
(mcheck "-inf in list"    "interval_mult([-inf,2],[3,5]);"   "ia(minf,10)")
(mcheck "-inf intersect"  "ia(-inf,2) ∩ ia(0,5);" "ia(0,2)")
(mcheck "-inf setrange"   '("setrange(q,-inf,2)$" "q + 1;")  "ia(minf,3)")
(mcheck "-inf as high end" "ia(2,-inf);"               "ia(empty)")
(mcheck "-inf alone"      "-inf;"                            "-inf")
;;; interval_lists: [a,b] as ia(a,b) next to + - * / ^ (2026-12-19)
(mcheck "lists on at load" "interval_lists;"                 "true")
(mcheck "list *"          "[minf,2]*[3,5];"                  "ia(minf,10)")
(mcheck "list * signs"    "[-1,2]*[3,4];"                    "ia(-4,8)")
(mcheck "list +"          "[1,2]+[3,4];"                     "ia(4,6)")
(mcheck "list -"          "[1,2]-[1,2];"                     "ia(-1,1)")
(mcheck "list /"          "[1,2]/[3,4];"                     "ia(1/4,2/3)")
(mcheck "list / by zero"  "[1,2]/[-1,1];"                    "ia(minf,inf)")
(mcheck "list ^"          "[-1,2]^2;"                        "ia(0,4)")
(mcheck "list and number" "2*[3,5]+1;"                       "ia(7,11)")
(mcheck "list and interval" "[1,2]*ia(3,4);"           "ia(3,8)")
(mcheck "list reversed"   "[5,1]*[3,4];"                     "ia(empty)")
(mcheck "list intersect"  "[1,3] ∩ [2,4];"                   "ia(2,3)")
(mcheck "list alone"      "[1,2];"                           "[1,2]")
(mcheck "list of three"   "[1,2,3]*2;"                       "[2,4,6]")
(mcheck "list and symbol" "x*[1,2];"                         "[x,2*x]")
(mcheck "lists off"       '("interval_lists: false$" "[1,2]*[3,4];") "[3,8]")
(mcheck "lists on again"  '("interval_lists: true$" "[1,2]*[3,4];")  "ia(3,8)")
;;; found by Maxima's own testsuite (Barton's report, 2026-12-19): the
;;; package must not disturb Maxima's functions
(mcheck "list variable"   '("lv: [1,2]$" "lv*lv;")           "ia(1,4)")
(mcheck "list assigned"   "lw: [1,2]*[3,4];"                 "ia(3,8)")
(mcheck "list in sin"     "sin([0,0]+[0,0]);"                "0")
(mcheck "cf of lists"     "cf([1,3]*[1,3]);"                 "[1,1,3,2]")
(mcheck "mean of two"     '("load(descriptive)$" "mean([1,2]);") "3/2")
(mcheck "list in function" '("lf(a,b) := a*b$" "lf([1,2],[3,4]);") "[3,8]")
(mcheck "matrix + list"   "matrix([1,2],[3,4])+[1,2];"       "matrix([2,3],[5,6])")
;; a value that is a plain Lisp list, as Maxima keeps in some of its variables
(let ((got (ignore-errors (list (interval-p '(%log %sin)) (from-max '(%log %sin))))))
  (show-row (equal got '(nil (%log %sin))) '("(interval-p '(%log %sin))") got
            '(nil (%log %sin))))
;;; ends that are not numbers (Barton's report of interval(p,q)^2, 2026-12-19):
;;; operators leave symbols as typed; named functions, and ends that can never
;;; be real, are an error with a message
(defun ccheck (input want)
  "INPUT must stop with a Maxima error whose message contains WANT.  $error is
cleared first, so that a Lisp error, which sets no message, does not pass."
  (setf $error nil)
  (let* ((expr (mfuncall '$parse_string input))
         (result (let ((*standard-output* (make-broadcast-stream)))
                   (meval (list '($errcatch) expr))))
         (message (and (stringp (second $error)) (second $error)))
         (ok (and (null (cdr result)) message (search want message))))
    (show-row ok (list input) (if ok (format nil "error: ~A" want) message)
              (format nil "error: ~A" want))))
(fresh)
(mcheck "symbols ^2"      "ia(p,q)^2;"                       "ia(p,q)^2")
(mcheck "symbols ^ia"     "ia(p,q)^ia(2,2);"                 "ia(p,q)^2")
(mcheck "one end ^2"      "ia(5)^2;"                         "ia(5)^2")
(mcheck "symbols then numbers" "subst([p=1,q=2], ia(p,q)^2);" "ia(1,4)")
(ccheck "interval_mid(ia(p,q))"          "real numbers")
(ccheck "interval_add(ia(p,q),ia(1,2))"  "real numbers")
(ccheck "interval_add(ia(1,2),5)"        "real numbers")
(ccheck "interval_sqr(ia(p,q))"          "real numbers")
(ccheck "interval_member(p,ia(1,2))"     "real number")
(ccheck "interval_pown(ia(1,2),1/2)"     "integer")
(ccheck "interval_to_text(ia(p,q))"      "real numbers")
(ccheck "ia(%i,2)"                       "real numbers")
(ccheck "ia(1,2+3*%i)"                   "real numbers")
(ccheck "ia([1,2],3)"                    "real numbers")
;;; [x,y] is an interval once x and y have values, and a list before that
(mcheck "list unset"      '("kill(va,vb)$" "[va,vb]*[3,4];")      "[3*va,4*vb]")
(mcheck "list half set"   '("va: 1$" "[va,vb]*[3,4];")            "[3,4*vb]")
(mcheck "list set"        '("vb: 2$" "[va,vb]*[3,4];")            "ia(3,8)")
(mcheck "ia set"          "ia(va,vb)*ia(3,4);"                    "ia(3,8)")
(mcheck "list unset again" '("kill(va,vb)$" "[va,vb]*[3,4];")     "[3*va,4*vb]")
(mcheck "pow tight inf"   "ia(2,3)^ia(1,inf);"   "ia(2,inf)")

;;; x: ia(1,3) is a named range, like setrange (2026-12-18)
(mcheck "assign shows"      '("ax: ia(1,3)$" "ax;")      "ia(1,3)")
(mcheck "assign x - x"      "ax - ax;"                          "0")
(mcheck "assign 2x - x"     "2*ax - ax;"                        "ia(1,3)")
(mcheck "assign sum"        '("ay: ia(5,6)$" "ax + ay;")  "ia(6,9)")
(mcheck "assign keeps dependency" '("as: ax + ay$" "as - ax;")  "ia(5,6)")
(mcheck "assign from itself" '("ax: ax + 1$" "ax;")             "ia(2,4)")
(mcheck "assign self x - x" "ax - ax;"                          "0")
(mcheck "assign number"     '("ax: 5$" "ax + 1;")               "6")
(mcheck "assign replaces value" '("az: 7$" "az: ia(0,1)$" "az;") "ia(0,1)")
(mcheck "assign no value left" "member(az, values);"            "false")
(mcheck "kill removes range" '("ax: ia(1,3)$" "kill(ax)$" "ax + 1;") "ax+1")
(mcheck "unsetrange removes" '("ax: ia(1,3)$" "unsetrange(ax)$" "ax + 1;") "ax+1")
(mcheck "function parameter is a value"
        '("af(t) := t - t$" "af(ia(1,3));")               "ia(-2,2)")
(mcheck "block local is a value"
        "block([w], w: ia(1,3), w - w);"                  "ia(-2,2)")
(mcheck "subscripted is a value" '("aa[1]: ia(1,2)$" "aa[1] + 1;") "ia(2,3)")
(mcheck "assign symbolic ends" '("aq: ia(a,b)$" "aq;")    "ia(a,b)")
(mcheck "kill all ranges"   '("ax: ia(1,3)$" "kill(all)$" "load(\"intervalA-ops.lisp\")$" "ax + 1;") "ax+1")

;; A point result, [a, a], is the number a (point-simplify); see result-value
;; in intervalA-ops.lisp.  Typed ia(a,a) alone, a lone float point next to a
;; symbol, setrange and the interval_ functions stay intervals.
(mcheck "point typed alone"  "ia(1,1);"                          "ia(1,1)")
(mcheck "point * symbol"     "ia(1,1)*x;"                        "x")
(mcheck "point -1 * symbol"  "ia(-1,-1)*x;"                      "-x")
(mcheck "point 0 * symbol"   "ia(0,0)*x;"                        "0")
(mcheck "symbol + point 0"   "x+ia(0,0);"                        "x")
(mcheck "point and interval" "ia(1,1)*x+ia(2,3);"                "x+ia(2,3)")
(mcheck "point in solve"     "solve(y = ia(1,1)*x + ia(0,0), x);" "[x = y]")
(mcheck "exact point sum"    "ia(1/3,1/3)+1/6;"                  "1/2")
(mcheck "float point float"  "ia(0.5,0.5)*2;"                    "1.0")
(mcheck "float point rounds" "ia(0.1,0.1)+0.2;"   "ia(0.3,0.30000000000000004)")
(mcheck "lone float point"   "ia(0.1,0.1)*x;"                    "ia(0.1,0.1)*x")
(mcheck "point not exact"    "sin(ia(1,1));"   "ia(0.8414709848078965,0.8414709848078966)")
(mcheck "sqrt point"         "sqrt(ia(4,4));"                    "2")
(mcheck "point ^ point"      "ia(2,2)^ia(3,3);"                  "8")
(mcheck "intersect at point" "ia(1,2) ∩ ia(2,3);"                "2")
(mcheck "max point"          "max(ia(1,1),ia(0,1));"             "1")
(mcheck "bigfloat point"     "ia(1/2,1/2)*ia(1.0b0,1.0b0);"      "5.0b-1")
(mcheck "bigfloat not point"
        "block([r], r: ia(1/3,1/3)*ia(1.0b0,1.0b0), is(?second(r) = ?third(r)));"
        "false")
(mcheck "times one point"    "ia(1,2)*ia(1,1);"                  "ia(1,2)")
(mcheck "point range"        '("px: ia(2,2)$" "px*y;")           "2*y")
(mcheck "named fn keeps"     "interval_add(ia(1,1),ia(0,0));"    "ia(1,1)")
(mcheck "Barton float"       "23.0*ia(-2,8);"                    "ia(-46.0,184.0)")
(mcheck "Barton bigfloat"    "23.0b0*ia(-2,8);"                  "ia(-4.6b1,1.84b2)")
;; An interval object is the noun %ia (suggested by Barton); it prints as
;; ia(1,2), without a quote, and reads back in.  ia(a,b) with symbols is the
;; verb $ia, so it is checked again once a and b have values.
(mcheck "noun"               "block([v], v: ia(1,2), is(?caar(v) = ?%ia));"     "true")
(mcheck "noun result"        "block([v], v: ia(1,2)+1, is(?caar(v) = ?%ia));"   "true")
(mcheck "noun empty"         "block([v], v: ia(3,1), is(?caar(v) = ?%ia));"     "true")
(mcheck "verb with symbols"  "block([v], v: ia(a,b), is(?caar(v) = ?%ia));"     "false")
(mcheck "prints no quote"    "string(ia(1,2)+1);"                "\"ia(2,3)\"")
(mcheck "reads back"         "eval_string(string(ia(1,2)+1)) - 1;" "ia(1,2)")
(mcheck "symbols get values" "block([p:1, q:2], ev(ia(p,q)+1));" "ia(2,3)")
;; A sum of sums, or a product of products, combines its intervals.
(mcheck "sum of sums"        "(ia(1,2)+x)+(ia(0,1)+y);"          "y+x+ia(1,3)")
(mcheck "sum minus sum"      "(ia(1,2)+x)-(ia(0,1)+y);"          "-y+x+ia(0,2)")
(mcheck "product of products" "(ia(1,2)*x)*(ia(3,4)*y);"         "ia(3,8)*x*y")
;; An interval is real, so realpart, imagpart and conjugate know it.
(mcheck "realpart"           "realpart(ia(1,2));"                "ia(1,2)")
(mcheck "imagpart"           "imagpart(ia(1,2));"                "0")
(mcheck "conjugate"          "conjugate(ia(1,2));"               "ia(1,2)")
(mcheck "realpart symbols"   "realpart(ia(p,q));"                "ia(p,q)")
(mcheck "realpart complex"   "realpart(ia(1,2)+%i*ia(3,4));"     "ia(1,2)")
(mcheck "imagpart complex"   "imagpart(ia(1,2)+%i*ia(3,4));"     "ia(3,4)")
(mcheck "rectform product"
        "rectform((ia(1,2)+%i*ia(3,4))*(ia(0,1)+%i*ia(-1,1)));"  "%i*ia(-2,6)+ia(-4,6)")
(mcheck "cabs"               "cabs(ia(-1,2));"                   "ia(0,2)")
;; Like terms with interval coefficients are collected.
(mcheck "collect %i"         "%i*ia(3,4)+%i*ia(-1,1);"           "%i*ia(2,5)")
(mcheck "collect x"          "x+ia(0,1)*x;"                      "ia(1,2)*x")
(mcheck "collect number"     "3*x+ia(0,1)*x;"                    "ia(3,4)*x")
(mcheck "collect x^2"        "ia(1,2)*x^2+ia(0,1)*x^2+x;"        "ia(1,3)*x^2+x")
(mcheck "collect x*y"        "ia(1,2)*x*y+ia(0,1)*y*x;"          "ia(1,3)*x*y")
(mcheck "collect float"      "ia(0.1,0.1)*x+ia(0.2,0.2)*x;"      "ia(0.3,0.30000000000000004)*x")
(mcheck "collect no interval" "2*x+3*x;"                         "5*x")
(mcheck "complex sum"
        "(ia(1,2)+%i*ia(3,4))+(ia(0,1)+%i*ia(-1,1));"            "%i*ia(2,5)+ia(1,3)")
(mcheck "complex difference"
        "(ia(1,2)+%i*ia(3,4))-(ia(0,1)+%i*ia(-1,1));"            "%i*ia(2,5)+ia(0,2)")
(mcheck "expand complex product"
        "expand((ia(1,2)+%i*ia(3,4))*(ia(0,1)+%i*ia(-1,1)));"    "%i*ia(-2,6)+ia(-4,6)")
(mcheck "expand real product"
        "expand((ia(1,2)+x)*(ia(0,1)+x));"                       "x^2+ia(1,3)*x+ia(0,2)")
;; Complex rectangles through imagine.lsp (imagine-maxima.lisp).
(mcheck "rect_add"   "rect_add(ia(1,2)+%i*ia(3,4), ia(0,1)+%i*ia(-1,1));"  "%i*ia(2,5)+ia(1,3)")
(mcheck "rect_sub"   "rect_sub(ia(1,2)+%i*ia(3,4), ia(0,1)+%i*ia(-1,1));"  "%i*ia(2,5)+ia(0,2)")
(mcheck "rect_mult"  "rect_mult(ia(1,2)+%i*ia(3,4), ia(0,1)+%i*ia(-1,1));" "%i*ia(-2,6)+ia(-4,6)")
(mcheck "rect_mult i*i"      "rect_mult(%i,%i);"                 "-1")
(mcheck "rect_div 1/i"       "rect_div(1,%i);"                   "-%i")
(mcheck "rect_div points"    "rect_div(3+4*%i,1+2*%i);"          "11/5-(2*%i)/5")
(mcheck "rect_div"           "rect_div(ia(1,2)+%i*ia(3,4),1+%i);" "ia(2,3)+%i*ia(1/2,3/2)")
(mcheck "rect_div float"     "rect_div(1.0,3);"   "ia(0.3333333333333333,0.33333333333333337)")
(mcheck "rect_div by 0"      "rect_div(1,0);"                    "ia(empty)")
(mcheck "rect_div B has 0"
        "rect_div(1, ia(-1,1)+%i*ia(-1,1));"                     "%i*ia(minf,inf)+ia(minf,inf)")
(mcheck "rect_add real"      "rect_add(ia(1,2),%i);"             "ia(1,2)+%i")
(ccheck "rect_add(x,1)"                  "not a complex interval")

(fresh)
(show-summary)
