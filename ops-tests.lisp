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
                  (<= (rational (second r)) lo)
                  (>= (rational (third r)) hi))))
    (show-row ok (list input)
              (if (interval-p r) (mfuncall '$string r) "not an interval")
              (if (= lo hi)
                  (format nil "contains ~A" (float lo 1d0))
                  (format nil "contains [~A, ~A]" (float lo 1d0) (float hi 1d0))))))

(show-header)

;;; + with intervals, numbers and symbols
(fresh)
(mcheck "int + int"       "interval(1,2)+interval(3,4);"    "interval(4,6)")
(mcheck "int + number"    "interval(1,2)+5;"                "interval(6,7)")
(mcheck "number + int"    "5+interval(1,2);"                "interval(6,7)")
(mcheck "int + symbol"    "interval(1,2)+a;"                "a+interval(1,2)")
(mcheck "three intervals" "interval(1,2)+interval(3,4)+interval(10,20);"
                                                            "interval(14,26)")
(mcheck "ratios"          "interval(1/2,2/3)+interval(1/3,1/2);"
                                                            "interval(5/6,7/6)")
(mcheck "inf upper"       "interval(1,inf)+interval(2,3);"  "interval(3,inf)")
(mcheck "minf and inf"    "interval(minf,2)+interval(1,inf);"
                                                            "interval(minf,inf)")
(mcheck "plain 3+4"       "3+4;"                            "7")
(mcheck "plain a+b+a"     "a+b+a;"                          "b+2*a")
(mcontains "float +"      "interval(0.1,0.1)+interval(0.2,0.2);"
           (+ (rational 0.1d0) (rational 0.2d0))
           (+ (rational 0.1d0) (rational 0.2d0)))

;;; - with intervals
(mcheck "int - int"       "interval(5,7)-interval(1,2);"    "interval(3,6)")
(mcheck "same bounds"     "interval(1,3)-interval(1,3);"    "interval(-2,2)")
(mcheck "negate"          "-interval(1,2);"                 "interval(-2,-1)")
(mcheck "number - int"    "10-interval(1,2);"               "interval(8,9)")
(mcheck "int - number"    "interval(1,2)-10;"               "interval(-9,-8)")
(mcheck "plain 5-3"       "5-3;"                            "2")

;;; * with intervals
(mcheck "int * int"       "interval(1,2)*interval(3,4);"    "interval(3,8)")
(mcheck "mixed signs"     "interval(-2,1)*interval(3,4);"   "interval(-8,4)")
(mcheck "both mixed"      "interval(-1,2)*interval(-3,4);"  "interval(-6,8)")
(mcheck "number * int"    "2*interval(1,2);"                "interval(2,4)")
(mcheck "negative * int"  "-2*interval(1,2);"               "interval(-4,-2)")
(mcheck "zero * int"      "0*interval(1,2);"                "interval(0,0)")
(mcheck "ratio * int"     "interval(1/2,2/3)*3;"            "interval(3/2,2)")
(mcheck "inf upper"       "interval(1,inf)*interval(2,3);"  "interval(2,inf)")
(mcheck "zero * entire"   "interval(0,0)*interval(minf,inf);"
                                                            "interval(0,0)")
(mcheck "int * a * int"   "interval(1,2)*a*interval(3,4);"  "interval(3,8)*a")
(mcheck "plain 3*4"       "3*4;"                            "12")
(mcheck "plain a*b*a"     "a*b*a;"                          "a^2*b")
(mcontains "float *"      "interval(0.1,0.1)*interval(0.3,0.3);"
           (* (rational 0.1d0) (rational 0.3d0))
           (* (rational 0.1d0) (rational 0.3d0)))

;;; named intervals: setrange, with ranges applied after each input
(fresh)
(mcheck "setrange shows"  "setrange(x,1,3)$"                "done")
(mcheck "name alone"      "x;"                              "interval(1,3)")
(mcheck "x - x"           "x-x;"                            "0")
(mcheck "x+1 - x"         "x+1-x;"                          "1")
(mcheck "2x - x"          "2*x-x;"                          "interval(1,3)")
(mcheck "name + number"   "x+2;"                            "interval(3,5)")
(mcheck "name + symbol"   "a+x;"                            "a+interval(1,3)")
(mcheck "plain number"    "3+5;"                            "8")
(mcheck "unnamed symbol"  "q;"                              "q")
(mcheck "second name"     '("setrange(y,5,6)$" "x+y;")      "interval(6,9)")
(mcheck "x - y"           "x-y;"                            "interval(-5,-2)")
(mcheck "x * y"           "x*y;"                            "interval(5,18)")
(mcheck "(x+y) - x"       "(x+y)-x;"                        "interval(5,6)")
(mcheck "stored sum"      '("s: x+y$" "s-x;")               "interval(5,6)")
(mcheck "same bounds, two names"
        '("setrange(u,1,3)$" "setrange(v,1,3)$" "u-v;")     "interval(-2,2)")
(mcheck "same bounds, same name" "u-u;"                     "0")

;;; setrange with bad input, and setting a name again
(fresh)
(mcheck "reversed"        '("setrange(z,3,1)$" "z+1;")      "z+1")
(mcheck "reversed shows"  "setrange(z,3,1);"                "false")
(mcheck "infinite ends"   '("setrange(w,1/2,inf)$" "w+1;") "interval(3/2,inf)")
(mcheck "set again"       '("setrange(t,1,3)$" "setrange(t,10,20)$" "t;")
                                                            "interval(10,20)")

;;; with no ranges, Maxima behaves as before
(fresh)
(mcheck "no ranges x-x"   "x-x;"                            "0")
(mcheck "no ranges x+y"   "x+y;"                            "y+x")
;;; empty intervals, and the interval_empty_form switch
(fresh)
(mcheck "reversed op"     "interval(2,1)+1;"                "interval(empty)")
(mcheck "typed reversed"  "interval(3,1);"                  "interval(empty)")
(mcheck "typed inf low"   "interval(inf,inf);"              "interval(empty)")
(mcheck "typed good"      "interval(1,3);"                  "interval(1,3)")
(mcheck "typed symbols"   "interval(a,b);"                  "interval(a,b)")
(mcheck "empty + int"     "interval(empty)+interval(1,2);"  "interval(empty)")
(mcheck "int * empty"     "interval(1,2)*interval(empty);"  "interval(empty)")
(mcheck "empty in wrapper" "interval_add(interval(empty),interval(1,2));"
                                                            "interval(empty)")
(mcheck "wrapper reversed" "interval_add(interval(2,1),interval(1,2));"
                                                            "interval(empty)")
(mcheck "switch emptyset" '("interval_empty_form: emptyset$" "interval(2,1)+1;")
                                                            "emptyset")
(mcheck "emptyset input"  "emptyset+interval(1,2);"         "emptyset")
(mcheck "switch false"    '("interval_empty_form: false$"
                            "interval_intersect(interval(1,2),interval(3,4));")
                                                            "false")
(mcheck "switch bad value" '("interval_empty_form: foo$" "interval(2,1)+1;")
                                                            "interval(empty)")
(mcheck "switch back"     '("interval_empty_form: interval_empty$" "interval(2,1)+1;")
                                                            "interval(empty)")
(setf $interval_empty_form '$interval_empty)
;;; division and powers (any whole-number power)
(fresh)
(mcheck "reciprocal"      "interval(2,4)^(-1);"             "interval(1/4,1/2)")
(mcheck "division"        "interval(1,2)/interval(3,4);"    "interval(1/4,2/3)")
(mcheck "number / int"    "1/interval(2,4);"                "interval(1/4,1/2)")
(mcheck "int / number"    "interval(2,4)/2;"                "interval(1,2)")
(mcheck "divisor has 0"   "interval(1,2)/interval(-1,1);"   "interval(minf,inf)")
(mcheck "divisor 0 to 4"  "1/interval(0,4);"                "interval(1/4,inf)")
(mcheck "square"          "interval(1,2)^2;"                "interval(1,4)")
(mcheck "square mixed"    "interval(-3,2)^2;"               "interval(0,9)")
(mcheck "square of inf"   "interval(2,inf)^2;"              "interval(4,inf)")
(mcheck "plain x^2"       "x^2;"                            "x^2")
(mcheck "plain 2^3"       "2^3;"                            "8")
(mcheck "cube"            "interval(1,2)^3;"                "interval(1,8)")
(mcheck "cube mixed"      "interval(-3,2)^3;"               "interval(-27,8)")
(mcheck "fourth mixed"    "interval(-2,3)^4;"               "interval(0,81)")
(mcheck "fourth of minf"  "interval(minf,3)^4;"             "interval(0,inf)")
(mcheck "power -2"        "interval(1,2)^(-2);"             "interval(1/4,1)")
(mcheck "power -2 has 0"  "interval(-1,2)^(-2);"            "interval(1/4,inf)")
(mcheck "power 0"         "interval(-2,3)^0;"               "interval(1,1)")
(mcheck "plain x^3"       "x^3;"                            "x^3")
(mcheck "power x stays"   "interval(1,2)^x;"                "interval(1,2)^x")
(mcheck "sqrt untouched"  "sqrt(4);"                        "2")
(mcheck "divide named"    '("setrange(d,2,4)$" "6/d;")      "interval(3/2,3)")
;; interval exponents: X^Y = {x^y}
(mcheck "i^i"             "interval(2,3)^interval(1,2);"     "interval(2,9)")
(mcheck "i^i to inf"      "interval(1,2)^interval(1,inf);"   "interval(1,inf)")
(mcheck "i^i from minf"   "interval(2,3)^interval(minf,1);"  "interval(0,3)")
(mcheck "i^i crossing 0"  "interval(-2,3)^interval(1,2);"    "interval(0,9)")
(mcheck "i^i negative"    "interval(-3,-1)^interval(1,2);"   "interval(empty)")
(mcheck "i^i base 0"      "interval(0,3)^interval(-1,2);"    "interval(0,inf)")
(mcheck "i^i point exp"   "interval(1,2)^interval(2,2);"     "interval(1,4)")
(mcheck "i^i neg point"   "interval(-3,-2)^interval(3,3);"   "interval(-27,-8)")
(mcheck "number^i"        "2^interval(1,3);"                 "interval(2,8)")
(mcheck "ratio^i"         "(1/2)^interval(1,3);"             "interval(1/8,1/2)")
(mcheck "i^(5-i)"         "interval(2,3)^(5 - interval(0,1));" "interval(16,243)")
(mcheck "i^x stays"       "interval(1,2)^(5 - x + interval(1,2));" "interval(1,2)^(interval(6,7)-x)")
(mcheck "x^i stays"       "x^interval(1,2);"                 "x^interval(1,2)")
(fresh)
(show-summary)
