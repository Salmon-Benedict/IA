# IA: interval arithmetic in Common Lisp, with a Maxima interface

My goal with IA is to develop it in Lisp, following the IEEE 1788
guidelines. This is a partial implementation and does not claim conformance.
You may consider it an "On the road to. . .IEEE 1788."

It integrates with Maxima, and allows the use of operators, + - / * ^ and ∩.

See the [Examples](#examples). IA joins Maxima's `+`, `*` and `^` in one of
four ways. By default, prototype 3b holds anything with an interval in it,
and `simp_intervals(expr)` does the interval arithmetic. If you ask for
them: prototype 3, which leaves Maxima's own `+`, `*` and `^` alone and
also uses `simp_intervals`; or `:auto`, which computes at once, through a
proposed hook in Maxima's own simplifier (prototype 2) when the Maxima has
it, or else through IA's own simplifiers (the old way); see
[Ways into Maxima](#ways-into-maxima).

## Test Suite

### Start IA: `IAstart.cld.lisp`

`IAstart.cld.lisp` is the start file: it loads everything IA needs in Maxima.
Start Maxima in the IA folder and type:

    load("IAstart.cld.lisp")$

From another folder, give the full path:

    load("/path/to/IA/IAstart.cld.lisp")$

### Try it out in Maxima

After loading, try a sum:

    ia(1,2) + ia(3,4);                  /* held: ia(3,4,com) + ia(1,2,com) */
    simp_intervals(ia(1,2) + ia(3,4));  /* ia(4,6,com) */

Or, in one line from the IA folder:

    maxima --very-quiet --batch-string='load("IAstart.cld.lisp")$ simp_intervals(ia(1,2) + ia(3,4));'

With `:auto` (prototype 2 or the old way), `ia(1,2) + ia(3,4)` is
`ia(4,6,com)` at once.

### Running the tests

Run these from the project folder, or give the path to each file. Each test
prints a line per check or operation, then a summary.

You need:

- SBCL: https://www.sbcl.org/
- Maxima, for the Maxima tests: https://maxima.sourceforge.io/

### Main tests

**The library**

    sbcl --noinform --non-interactive --load tests/IA-tests.cld.lisp

A good run ends with `232 ok, 0 FAIL`.

**The IEEE 1788 functions**

    sbcl --script tests/intervalsC-tests.cld.lisp

A good run ends with `86 ok, 0 FAIL`.

**Complex rectangles and circles**

    sbcl --script tests/imagine-tests.cld.lisp

A good run ends with `60 ok, 0 FAIL, 1 known problems`.

**Hardware rounding (the switch `ia_hw_rounding`, SBCL)**

    sbcl --script tests/hw-rounding-tests.cld.lisp

A good run ends with `13 ok, 0 FAIL`. It compares the switch off and on for
`+ - * /` and `sqrt` on 200,000 random intervals each (give a number after
the file name for more), and checks the compiled code and the rounding mode.

**The axiom checks (`SJB-code/axioms.lsp`) on random intervals**

    sbcl --noinform --non-interactive --load tests/axioms-tests.cld.lisp

Each law is checked on 1,000 random intervals of each kind (integer,
rational, double and unbounded ends, points, and the empty interval in each
place), with a fixed seed. Associativity fails for some doubles (about 450
of 1,000), as interval arithmetic expects, since each order rounds at a
different step. A good run ends with `0 laws and kinds unexpected; 7 of 7
false checks ok` (the last part checks that each check can say false).

**The axiom checks on prototype 3, in Maxima**

    maxima --very-quiet --batch-string=':lisp (defparameter cl-user::*ia-way* :prototype-3)
    load("IAstart.cld.lisp")$ load("tests/axioms-p3-tests.cld.lisp")$'

The same random intervals, made in Maxima as `ia()` makes them; Maxima's own
simplifier, then `simp_intervals`, gives each result, which is judged with
the checks of `axioms.lsp` (`interval?`, `equal-int?`, the subset test of
`inclusion-monotonicity?`) and compared with the library's tight sum. In
prototype 3, `x - x` is `0` for one interval `x` (the inverse holds), and
`x - y` for two intervals made separately is `0` only for points. A good run
ends with `0 laws and kinds unexpected`.

**2,383 cases whose answers were computed by MPFR**

    sbcl --script tests/json-1788.cld.lisp

A good run ends with `TOTAL 2383`, and 0 in the other columns.

Source of the answers: MPFR, https://www.mpfr.org/

**The Maxima interface**

    maxima --very-quiet --batch-string=':lisp (defparameter cl-user::*ia-way* :auto)
    load("IAstart.cld.lisp")$ batch("tests/rtest_ia.mac", test)$'

A good run ends with `531/531 tests passed`, in the old way or prototype 2
(`:auto`), which do the arithmetic at once (see "Ways into Maxima").
Prototype 3 has its own tests:

    maxima --very-quiet --batch-string=':lisp (defparameter cl-user::*ia-way* :prototype-3)
    load("IAstart.cld.lisp")$ batch("tests/rtest_ia_p3.mac", test)$'

A good run ends with `74/74 tests passed`. Prototype 3b, the default, has
its own too:

    maxima --very-quiet --batch-string='load("IAstart.cld.lisp")$ batch("tests/rtest_ia_p3b.mac", test)$'

A good run ends with `33/33 tests passed`.

### Optional tests (extra downloads)

**The 559 basic ITF1788 cases**

    sbcl --script tests/itl-tests.cld.lisp /path/to/ITF1788/

A good run has 0 wider and 0 WRONG in every row.

**The whole ITF1788 suite**

    sbcl --script tests/itl-1788.cld.lisp /path/to/ITF1788/

A good run ends with `TOTAL 9119` exact and 0 WRONG.

**The whole ITF1788 suite, through Maxima**

    maxima --very-quiet --batch-string='load("IAstart.cld.lisp")$ load("tests/itl-maxima.cld.lisp")$ itl_maxima("/path/to/ITF1788/")$'

Each case is typed as a user would type it: the arguments are made with
`ia(lo, hi)`, then `x1 + x2`, `x1 / x2`, `sqrt(x1)`, `interval_hull(x1, x2)`
and so on. Bare cases run with `ia_decorations: false`, and cases with
decorations (`[1,2]_com`, `[nai]`, `d-numsToInterval`, ...) with it on; a
decorated result must have the right decoration too. It takes about 8
minutes. A good run ends with `TOTAL 9097` exact, 0 wider, 0 WRONG and 0
errors: 7,423 bare and 1,674 decorated. The 18 narrower cases (10 bare, 8
decorated) are the library's own (below). In prototype 3b, the default, and
in prototype 3 (`cl-user::*ia-way*` set to `:prototype-3` first), each
result is given to `simp_intervals`; with `:auto` (the old way or prototype
2) it is computed at once. Every way gives the same: 9097 exact and 0 WRONG
(see "Ways into Maxima" for the holds and pre-steps that make it so).

Source: the ITF1788 test suite, https://github.com/oheim/ITF1788

Download or clone it, then give its folder, ending in `/`, as above.

**A comparison with mpmath on 22,000 random intervals**

    python3 tests/compare-mpmath.cld.py

A good run ends with `No result from this library is too narrow.` It takes
about 35 seconds.

Source: mpmath, https://mpmath.org/

It needs Python 3 and `pip install mpmath`.

### Progress report (not a test)

    sbcl --script Claude-code/ia-report.cld.lisp

It lists which functions are Stewart Breier's and which are still Claude's
scaffolding. The section "Testing" under "Progress report" describes what
each suite checks.

## Examples

### In Maxima

Load IA once (see "Start IA" above). These examples compute at once, as
with `:auto`; in the default, prototype 3b, give each to `simp_intervals`
(see "Ways into Maxima"):

    :lisp (defparameter cl-user::*ia-way* :auto)
    load("IAstart.cld.lisp")$

Arithmetic on intervals. Exact numbers stay exact. Each result carries an
IEEE 1788 decoration (see "Decorations" below): `com` means every
operation was defined and continuous on its inputs:

    ia(1,2) + ia(3,4);           /* ia(4,6,com) */
    ia(1,2) * ia(-3,4);          /* ia(-6,8,com) */
    1/ia(2,4);                   /* ia(1/4,1/2,com) */
    ia(-2,3)^2;                  /* ia(0,9,com) */

Floats are rounded outward, so the true answer is always inside:

    ia(0.1,0.2) + ia(0.3,0.4);   /* ia(0.39999999999999997,0.6000000000000001,com) */
    sqrt(ia(2,2));               /* ia(1.414213562373095,1.4142135623730951,com) */
    sqrt(ia(4,9));               /* ia(2,3,com), exact */

Functions:

    exp(ia(0,1));                /* ia(1,2.7182818284590455,com) */
    sin(ia(0,%pi));              /* ia(-3.216245299353273e-16,1.0,com) */

A named interval is the same number each time it appears, so `x - x` is 0;
two separate intervals are not:

    x: ia(1,3)$
    x - x;                       /* 0 */
    ia(1,3) - ia(1,3);           /* ia(-2,2,com) */

Decorations record what happened on the way. A function used partly outside
its domain gives `trv`; a jump gives `def`; an interval that cannot exist
is NaI, "Not an Interval", with a message:

    sqrt(ia(-1,4));              /* ia(0,2,trv): sqrt is not defined below 0 */
    floor(ia(1,3));              /* ia(1,3,def): floor jumps at 2 and 3 */
    ia(3,1);                     /* ia(nai), and the message
                                    interval: UndefinedOperation in ia: ends 3, 1 */
    sqrt(ia(-2,-1));             /* ia(empty): no real values */
    ia(empty) ∪ ia(1,2);         /* ia(1,2,trv) */

`ia_decorations: false$` gives bare intervals, without decorations:
`ia(1,2) + ia(3,4)` is then `ia(4,6)`, and `ia(3,1)` is `ia(empty)`.

Powers whose exponent is itself an interval expression:

    ia(2,3)^ia(-1,2);                  /* ia(1/3,9,com), exact */
    ia(2,2)^(1/2 + ia(0,1));           /* ia(1.414213562373095,2.8284271247461903,com), [√2, 2√2] */
    ia(0.5,2)^(sin(ia(0,%pi)) + 1);    /* ia(0.25,4.0,com) */

The number e as a limit, (1 + 1/n)^n with n = 1,000,000. The answer is
the narrowest pair of doubles around the true value, 2.71828046931937688…:

    (1 + 1/ia(1000000,1000000))^ia(1000000,1000000);
                                 /* ia(2.7182804693193767,2.718280469319377,com) */

Complex disks, {center; radius}:

    disk_mult(disk(3+4*%i,1), disk(1,1));   /* disk(4*%i+3,7) */

### In Lisp

Load the library (and `imagine.lsp` for the complex shapes):

    (load "Claude-code/ia.cld.lisp")
    (load "SJB-code/imagine.lsp")

An interval is a list `(lo hi)`; `nil` is empty, `inf` and `minf` are
infinite ends. Operations take the ends, or the intervals as lists:

    (interval-add 1 2 3 4)               ; (4 6)
    (interval-add '(1 2) '(3 4))         ; (4 6)
    (interval-multiply 1 2 -3 4)             ; (-6 8)
    (interval-div 1 1 3 3)               ; (1/3 1/3)
    (interval-add 0.1d0 0.1d0 0.2d0 0.2d0)
                                         ; (0.3d0 0.30000000000000004d0)
    (interval-sqrt 2 2)                  ; (1.414213562373095d0 1.4142135623730951d0)
    (interval-sqrt -4 9)                 ; (0 3), the negative part ignored
    (interval-sqrt -4 -1)                ; NIL, empty
    (interval-div 1 2 'minf 'inf)        ; (MINF INF)

A circle {1+i; 0} times {0; 1}:

    (circle-mult (make-cpx-circle :c 1 :ci 1 :r 0)
                 (make-cpx-circle :c 0 :ci 0 :r 1))
    ; #S(CPX-CIRCLE :C 0 :CI 0 :R 1.4142135623730951d0)

The project is in a transition state, where many of the functions were coded
by Claude as scaffolding; they will be replaced by written code.

## Updates: please read if you use the Maxima files

**2027-01-02. Hardware rounding, if you ask for it.** `ia_hw_rounding: true$`
makes `+ - * /` and `sqrt` of intervals with double ends use the hardware's
directed rounding: the same answers, about 17 times faster for `+` and 50 for
`*`. It is false by default. See "Floating-point handling".

**2026-12-30. Prototype 3b is the default.** `load("IAstart.cld.lisp")$`
now loads prototype 3b: anything with an interval in it is held as typed,
and `simp_intervals(expr)` does the interval arithmetic, so
`ia(1,2) + ia(3,4)` stays a sum until `simp_intervals` makes it
`ia(4,6,com)`. For the arithmetic at once, as before (prototype 2 with the
hook, otherwise the old way), load with
`:lisp (defparameter cl-user::*ia-way* :auto)` first. `rtest_ia.mac` needs
`:auto`. See "Prototype 3b" under "Ways into Maxima".

**2026-12-30. Prototype 3, a new way, if you ask for it.** The default was
then unchanged (prototype 2 with the hook, otherwise the old way). Following
Barton Willis's suggestion, prototype 3 does not change Maxima's `+`, `*`
and `^` (or `:` and the top-level step). Maxima treats an interval as one unknown
quantity, so `ia(1,2) + ia(3,4)` stays a sum, and `simp_intervals(expr)`
does the interval arithmetic: `simp_intervals(ia(1,2) + ia(3,4))` is
`ia(4,6,com)`. Each interval carries a hidden tag, not shown, so after
`x: ia(1,2)$`, `x - x` is `0`, while `ia(1,2) - ia(1,2)` (two intervals)
stays, and `simp_intervals` makes it `ia(-1,1,com)`. Set equality is
`interval_equal(x, y)`. To use it, before loading `IAstart.cld.lisp`:

    :lisp (defparameter cl-user::*ia-way* :prototype-3)

Loading says which way is in use and how to switch. Where Maxima's own
simplifier would act on an interval before `simp_intervals` can, small
pre-steps come first (`prototype3-presteps.cld.lisp`): the empty interval
absorbs in `+`, `*` and `^` (Maxima's `0*x = 0`, `x - x = 0`, `x/x = 1`
and `x^0 = 1` hold for numbers, not for the empty interval), and `atan2`,
`max`, `min`, `floor`, `ceiling` and `signum` of intervals are held for
`simp_intervals` (Maxima's own decide by sign, which lost decorations and,
for `ia(minf,inf)`, ran out of stack), and where Maxima cancels a function
against its inverse (`sqrt(x)^2 = x`, `exp(log(x)) = x`,
`log(x^2) = 2*log(x)`) in a way that drops part of the domain, the
expression is held too. With them, the whole ITF1788 suite
through Maxima gives the same as the old way, and Maxima's own test suite
passes with prototype 3 loaded. Prototype 3 has its own tests,
`rtest_ia_p3.mac`. See "Ways into Maxima".

**2026-12-29. Exceptions: `ia_exceptions` and `interval_exceptions()`.**
An IEEE 1788 exception (UndefinedOperation, PossiblyUndefinedOperation,
IntvlPartOfNaI) still gives the operation's result, and by default still
prints its message, as before. New: `ia_exceptions: silent$` drops the
message, and `ia_exceptions: stop$` makes it a Maxima error, which
`errcatch` catches. Whatever the setting, `interval_exceptions()` lists the
exceptions met so far, such as `[UndefinedOperation]`, as IEEE 754 keeps
its flags, and `interval_clear_exceptions()` starts the list again. See
"Exceptions" under "Use". Also fixed: with decorations on,
`interval_from_exact("[3,1]")` and `interval_decode` of octets that are no
interval now give `ia(nai)`, as `interval_from_text` does; they gave
`ia(empty)`, which is a real interval, not a sign of bad input.

**2026-12-29. Prototype 2 is the default where Maxima has the hook.**
`IAstart.cld.lisp` now chooses how IA joins Maxima's `+`, `*` and `^`. A
Maxima built with the proposed number-like hook (`register-number-like`; in
no Maxima release yet) gets prototype 2 (`ia-core.cld.lisp`): Maxima's own
simplifier adds, multiplies and raises intervals as numbers and calls IA for
the arithmetic. Any other Maxima gets the old way, IA's own simplifiers for
`+`, `*` and `^`, now in their own file, `old-way.cld.lisp`. Loading says
which, and `ia_way` tells you (`prototype_2` or `old_way`). Prototype 2 now
carries decorations, turns a point into a number as the old way does
(`ia(1,1)*x` is `x`), and joins `%pi` and `%e` into an interval; for these
the hook was extended (see "Ways into Maxima"). Two things are the old
way's only: `[a,b]` lists as intervals, and `emptyset` as an operand. In
prototype 2, write `ia(a,b)`; `emptyset` is still shown for an empty result.
Fixed the same day: loading `Claude-code/intervalA-ops.cld.lisp` by itself,
as earlier updates said to, left `+`, `*` and `^` without IA, so
`ia(1,2) - ia(1,2)` was `0` (Maxima cancelling two equal terms) and
`ia(1,2) + ia(3,4)` was not added. That file now chooses and loads the way
itself, so loading it alone works again, as does `IAstart.cld.lisp`.

**2026-12-29. Decorations in Maxima, on by default.** Intervals now carry
IEEE 1788 decorations: `ia(1,2)` is `ia(1,2,com)`, and each result shows its
decoration (`com`, `dac`, `def` or `trv`; see "Decorations" under "Use").
An interval that cannot exist, such as `ia(3,1)`, is now NaI, `ia(nai)`,
with the same message as before. `ia_decorations: false$` gives the bare
intervals of before, unchanged: `ia(4,6)`, and `ia(empty)` for `ia(3,1)`.
Decorations are on whenever IA is loaded; `kill(all)` leaves the switch as
it is.
New functions: `interval_decoration`, `interval_part`, `interval_new_dec`,
`interval_set_dec` and `interval_naip`. A point result becomes a number only
when it is `com`, so `ia(1,1)*x` is still `x`, but `sqrt(ia(-1,0))` is
`ia(0,0,trv)`. The tests in `rtest_ia.mac` up to its new decorations section run
with `ia_decorations: false`. (Prototype 2 was bare at first; it has
decorations since the next update.)
Also: every power Maxima simplifies goes through IA's `^` hook
(`ia-expt-2`), which simplified the arguments and then had Maxima simplify
them again; now they are simplified once.

**2026-12-28. Division is tight; reverse functions take 1788's short form.**
The whole ITF1788 suite now also runs through Maxima, each case typed as a
user would (`tests/itl-maxima.cld.lisp`). It showed that `a/b` was not
tight: Maxima stores `a/b` as `a*b^(-1)`, so IA took the reciprocal and then
multiplied, rounding twice (`ia(-30.0,-15.0)/ia(3.0,5.0)` gave
`[-10.000000000000002, -2.9999999999999996]`, and 1 over a very small number
overflowed to `inf`). A quotient of intervals is now divided at once by the
tight 1788 division; all 495 division cases are exact. Dividing by a plain
number is tight too: `ia(1,2)/3.0b0` and `ia(1.0,2.0)/3.0` no longer go
through a reciprocal rounded by Maxima. And the reverse
functions, such as `interval_sqr_rev(C)`, can now be called without X, as in
1788 (X is then `ia(minf,inf)`); before, that was a Lisp error.

**2026-12-28. Maxima knows the sign of an interval.** `is(ia(1,2) < 3)` is
now `true` (it was `unknown`), `sign(ia(1,2))` is `pos`, `sign(ia(0,2))` is
`pz`, and so on, from the ends: an answer holds for every point of the
interval, so `is(ia(1,4) < 3)` stays `unknown`. This uses a hook Maxima
already has (the `sign-function` property, as for `floor`), so no change to
Maxima is needed. Commands that ask about signs now get an answer:
`integrate(1/x, x, ia(1,2), 3)` no longer asks a question, and
`limit(ia(1,2)*x, x, inf)` is `inf`. Also fixed: `sign(ia(1,inf))` and
`is(ia(1,inf) > 0)` stopped with an error after symbol ends were removed
(earlier the same day), because Maxima's sign code takes a limit of anything
containing `inf`, and the limit puts a symbol in its place for a moment.
Inside a limit such an interval is now held; typed `ia(a,b)` is still an
error.

**2026-12-28. Maxima intervals are bare IEEE 1788 intervals.** IEEE 1788
has two kinds of interval: bare, and decorated (carrying a mark such as
`com` or `trv` that records how it was computed). NaI, "Not an Interval",
exists only for decorated ones. A Maxima interval has no decoration, so it
is a bare interval, and follows the bare rules: an interval that cannot
exist, such as `ia(3,1)`, `ia(inf,inf)`, `ia(true,2)` or the list `[5,1]`
used as an interval, is `ia(empty)`, with the UndefinedOperation message.
Typing `ia(nai)` gives the same, as the text `"[nai]"` does. (NaI as
`ia(nai)` was tried earlier the same day and taken out again, because it
mixed decorated behaviour into bare intervals.) Decorated intervals, with
NaI, may come to Maxima later as a separate form; the library already has
them (`d-interval-sqrt` and the rest). In the ITF1788 run through Maxima,
the four `numsToInterval` cases that expect empty are now right.
`setrange(x, 3, 1)` still returns `false` and sets no range.

**2026-12-28. No more symbol ends; constant ends are enclosed.** The ends of
`ia(a,b)` must now be real numbers, `inf`, `minf`, or real constants.
`ia(a,b)` or `ia(0, x+1)` is an error ("the ends must be real numbers, inf,
minf or real constants"), so `ia(p,q) - ia(p,q)` can no longer be taken for
0. This replaces the held intervals of 2026-12-27 (below): named ranges with
symbol ends, `subst` into a held `ia(a,b)`, and `ia_subst` are gone. A
constant end such as `sqrt(2)`, `log(3)`, `2^(1/3)` or `asin(1/2)` is enclosed
by IA's own interval arithmetic, and the double just outside it is used, as
for `%pi` and `%e`: `ia(0, sqrt(2))` is `ia(0, 1.4142135623730951)`, whose
upper end is above the square root of 2. A constant IA cannot enclose, such
as `gamma(1/3)`, is an error that asks for a number. A quoted `'ia(a,b)` is
checked the same way.

**2026-12-28. Claude's files are commented.** Every function in the
`.cld.lisp` files (library, Maxima interface and test runners) now has a
docstring saying what it does; nothing else changed, and all the tests give
the same results.

**2026-12-27. In Lisp, `interval-mult` is now `interval-multiply`.**
Maxima's `orthopoly` package has its own `interval-mult`, with other
arguments, so whichever loaded second broke the other. IA and `orthopoly` now
load together in either order. (`interval-mult-tight` and the Maxima function
`interval_mult` keep their names.)

**2026-12-27. `interval(a,b)` is a second name for `ia(a,b)`**, with the
same checks and results (shown as `ia(a,b)`). In wxMaxima, intervals are shown
as `[1 … 2]`, as wxMaxima shows `interval(1,2)` (suggested by R. Fateman), with
the bracket turned outward at an infinite end: `ia(minf,5)` is `]−∞ … 5]`.
Plain Maxima still shows `ia(1,2)`. (Note: Maxima's `orthopoly` package uses
`interval(c, r)` for a center and a radius; IA's `interval(a, b)` is low and
high.) Also: Claude's function `check-arg` was renamed `ia-check-arg`,
because Maxima has a macro of that name (reported by Barton), and loading
gives no compiler warnings now.

**2026-12-27. Files moved into folders.** Stewart Breier's `.lsp` files are
now in `SJB-code/`, Claude's `.cld.lisp` files in `Claude-code/`, and the tests
in `tests/`; the start file `IAstart.cld.lisp` stays in the top folder (see
"Files"). In Maxima, load IA with `load("IAstart.cld.lisp")$`; if you loaded
`intervalA-ops.cld.lisp` directly, it is now `Claude-code/intervalA-ops.cld.lisp`.
The test commands now start with `tests/` (see "Test Suite").

**2026-12-27. The switch `ia_ops`.** `ia_ops: false$` gives back Maxima's own
operators and functions, as if this package were not loaded; `ia_ops: true$`
turns the interval versions on again (see "Use"). With the switch off,
Maxima's own test suite gives the same results as without this package
(15,551 tests, the same 1 failure). Since a fix on 2026-12-27 (`rat` and
`taylor` forms, which IA's check for held intervals did not expect), it does
so with the switch on too: before it, 47 more of Maxima's tests failed. Also, `subst` into a held `ia(a, b)` now
checks the new ends, as typing does (reported by Barton).

**2026-12-27. Intervals with symbol ends (reported by Barton).** Two separate
intervals such as `ia(p,q) - ia(p,q)` are no longer cancelled to 0 as if they
were variables: they are held as typed, and computed once the ends are
numbers (`subst([p=1,q=2], ia(p,q) - ia(p,q))` is `ia(-1,1)`). A named range
can now have symbol ends: after `x: ia(p,q)`, `x - x` is 0, as for
`x: ia(1,2)`, and `x + 1` becomes `ia(2,3)` once `p: 1` and `q: 2`, or in
`subst([p=1,q=2], x + 1)`.

**2026-12-24. Stewart Breier's code replaces Claude's, function by function.**
Everything now loads IA through `ia.cld.lisp`, which loads Claude's
`intervalsC.cld.lisp` first, as scaffolding, and then `intervals.lsp`. In Lisp
the definition loaded last wins, so a function in `intervals.lsp` replaces the
one of the same name everywhere, including in Maxima. `sbcl --script
ia-report.cld.lisp` lists which functions are his and which are still
scaffolding. His `+ - * /`, powers, hull and intersection now compute
exactly with rationals and round outward once at the end: the tightest double
interval for float inputs, the exact answer for exact inputs (see "Testing").

**2026-12-21. Files renamed: load `intervalA-ops.cld.lisp`.** The files Claude
writes now end in `.cld.lisp` (they ended in `.lisp`), so in Maxima use
`load("intervalA-ops.cld.lisp")$`. The Maxima tests are now `rtest_ia.mac`,
in Maxima's own test format (an input, then its expected result), run with
`batch("rtest_ia.mac", test)`; it replaces `ops-tests.lisp`.

**2026-12-21. Intervals are real, and sums of sums combine.** `realpart`,
`imagpart` and `conjugate` now know an interval is real: `realpart(ia(1,2))`
is `ia(1,2)`, `imagpart(ia(1,2))` is `0`, and so
`realpart(ia(1,2)+%i*ia(3,4))` is `ia(1,2)` and `rectform` multiplies complex
expressions with interval parts. A sum containing other sums, such as
`(ia(1,2)+x)+(ia(0,1)+y)`, now combines its intervals (`y+x+ia(1,3)`), and
likewise a product of products. Like terms with interval coefficients are
collected, as Maxima collects `2*x+3*x`: `%i*ia(3,4)+%i*ia(-1,1)` is
`%i*ia(2,5)` and `x+ia(0,1)*x` is `ia(1,2)*x`. So complex intervals written
`ia(a,b)+%i*ia(c,d)` add, subtract and (with `expand` or `rectform`) multiply.

**2026-12-20. Intervals are stored as the noun `%ia`** (suggested by Barton).
Inside Maxima an interval is now `((%ia simp) a b)`, a value, rather than
`(($ia simp) a b)`, a call to the function `ia` that could be evaluated again.
Nothing changes in what you type or see: `ia(1,2)` still prints as `ia(1,2)`,
also with `display2d:false` and in `string()`, and reads back in. `ia(a,b)`
typed with symbols stays the function call, so it is checked once `a` and `b`
have values. Only Lisp code that looks for `$ia` needs changing.

**2026-12-20. Point results are numbers.** When an operator or function gives a
single point `[a, a]`, Maxima now shows the number `a` instead of `ia(a,a)`, so
Maxima's own simplifier can finish the job: `ia(1,1)*x` is `x`, `ia(0,0)*x` is
`0`, `0*ia(1,2)` is `0` and `exp(ia(0,0))` is `1`. The interval arithmetic
is done first, so a result that is not exactly a point stays an interval:
`ia(0.1,0.1)+0.2` is `ia(0.3,0.30000000000000004)`. Still intervals: `ia(a,a)`
typed on its own, a float point next to a symbol (`ia(0.1,0.1)*x`, whose
rounding would be lost as `0.1*x`), a bigfloat result whose ends differ after
rounding at `fpprec`, `setrange`, and the `interval_` named functions.

**2026-12-19. Please update, then restart Maxima.** Earlier versions made some
of Maxima's own functions fail (reported by Barton). With this version,
`run_testsuite()` gives the same result with or without the package.

- **Intervals are now written `ia(1,3)`, not `interval(1,3)`**, because Maxima's
  `orthopoly` package uses the name `interval` for something else. Change
  `interval(` to `ia(` in your files: the old form is no longer calculated, and
  gives no error message. Names such as `interval_add` are the same as before.
- `[a,b]` counts as an interval next to `+ - * / ^`, but only in arithmetic you
  type; `interval_lists: false` turns it off. (The old way only, since
  2026-12-29; see "Ways into Maxima".)
- `interval_add`, `interval_sub`, `interval_mult`, `interval_div`,
  `interval_hull`, `interval_intersect`, `interval_sqr` and `interval_recip`
  return an interval, not the list `[lo,hi]`. Use `interval_inf` and
  `interval_sup` to get the ends.
- `∩` comes after `+ - * / ^`, so `A + B ∩ C` is `(A + B) ∩ C`. `∪` is new.
- `-inf` is accepted as an end, and means `minf`.
- Ends must be real numbers, `inf`, `minf` or real constants (`%pi`, `%e`,
  `sqrt(2)`, ...), which are enclosed. `ia(%i,2)` and `ia(p,q)` are errors.

## Files

The top folder:

- `IAstart.cld.lisp`: the start file: `load("IAstart.cld.lisp")$` in Maxima loads everything IA needs
- `README.md`, `LICENSE` (MIT), `references.txt`

`SJB-code/`: Stewart Breier's code:

- `intervals.lsp`, `lisp-h.lsp`: Stewart Breier's core library (developed with SBCL), loaded after the scaffolding, so its functions are the ones in use. Since 2026-12-24 its operations (defined with `def-interval-op`) turn their inputs into exact rationals, compute exactly, and round the answer outward once to the type that came in: exact in, exact out; singles or doubles in, doubles out (`type-rank`, `typein`, `exact`, `round-up`, `round-down`, and `incfloat`/`decfloat` in `lisp-h.lsp`). Answers that go through `log` and `exp` (`X^Y` with a non-integer exponent) are doubles even for exact inputs. Operations take their intervals as ends, `(interval-add 1 2 3 4)`, or as lists, `(interval-add '(1 2) '(3 4))` (`flatten-intervals`). `interval-sqrt` is his too (2026-12-25): the low end rounded down and the high end rounded up (`sqrt-low`, `sqrt-high`), exact roots of perfect squares (`perfect-square-p`, `exact-root-new`), and the negative part of an interval ignored, as IEEE 1788 says. Bigfloat ends are his too: `bigfloat-p`, `bigfloat-way-in` (a bigfloat as the exact rational it equals) and `bigfloat-way-out` (rounded outward at a given precision).
- `imagine.lsp`: complex intervals as rectangles (`rect-add`, `rect-sub`, `rect-mult`, `rect-div`) and as circles, written {center; radius} (`circle-add`, `circle-sub`, `circle-mult`, `circle-recip`, `circle-div`); work in progress
- `axioms.lsp` (begun 2026-12-29, in progress): checks of the ring axioms for interval addition, following R. Fateman's list: closure (`closure-int?`), associativity (`assoc-int?`), commutativity (`commut-int?`), the identity `[0,0]` (`additive-identity-int?`), with `interval?` for valid ends and `equal-int?`; the inverse (`additive-inverse-int?`, which holds for points only) is written but commented out for now. Associativity holds for exact and infinite ends and the empty interval, and fails for doubles by one rounding step, as expected (both sides still enclose the exact sum). Not loaded by `ia.cld.lisp`; load it after IA. Tested on random intervals by `tests/axioms-tests.cld.lisp`.

`Claude-code/`: Claude's code:

- `ia.cld.lisp`: loads IA: `intervalsC.cld.lisp`, then `intervals.lsp`, whose functions replace the scaffolding's of the same name. Everything else loads it.
- `intervalsC.cld.lisp`: Claude's library, now the scaffolding. Its section 0 is the core library from `intervals.lsp` and `lisp-h.lsp`, migrated and corrected on 2026-12-18; the rest is the IEEE 1788 functions, with the tightest double results (see "IEEE 1788 functions" below).
- `intervalA-maxima.cld.lisp`: named functions for Maxima
- `intervalA-ops.cld.lisp`: operator support (`+`, `-`, `*`, `/` and whole-number powers work) and named intervals
- `intervalA-maxima-2.cld.lisp`: interval exponents, `sqrt`, `exp`, `log`, `abs`, the trigonometric and hyperbolic functions and their inverses, `floor`, `ceiling`, `signum`, `max`, `min`, `atan2`, the constants `%pi`, `%e`, and the other IEEE 1788 operations as named functions in Maxima (loaded by `intervalA-ops.cld.lisp`)
- `imagine-maxima.cld.lisp`: connects `imagine.lsp` to Maxima as `rect_add`, `rect_sub`, `rect_mult` and `rect_div`, on rectangles written `ia(a,b)+%i*ia(c,d)` (loaded by `intervalA-ops.cld.lisp`): `rect_div(ia(1,2)+%i*ia(3,4), 1+%i)` is `ia(2,3)+%i*ia(1/2,3/2)`; and the circles as disks, written `disk(c, r)` (every z with |z - c| <= r), with `disk_add`, `disk_sub`, `disk_mult`, `disk_recip` and `disk_div`: `disk_recip(disk(2, 1))` is `disk(2/3, 1/3)`. A number is a disk of radius 0; dividing by a disk that contains or touches 0 gives the empty interval, as `rect_div` does
- `IAstart.cld.lisp`: a shortcut to the `IAstart.cld.lisp` in the top folder, so that `load("IAstart.cld.lisp")$` also works from inside `Claude-code/`
- `ia-walk-3b.cld.lisp`: prototype 3b, the default way, loaded by `IAstart.cld.lisp` unless `cl-user::*ia-way*` asks for another: anything with an interval in it is held as typed (one pass over the arguments of `+` and `*`, after R. Fateman's partition), and `simp_intervals` first combines terms and factors with the same hidden tag as one quantity, then does the interval arithmetic (see "Ways into Maxima" below)
- `ia-walk.cld.lisp`: prototype 3, loaded with `cl-user::*ia-way*` set to `:prototype-3`: Maxima's own `+ * ^`, a hidden tag on each interval, and `simp_intervals(expr)`, which does the interval arithmetic with IA's simplifiers on for the moment (see "Ways into Maxima" below)
- `prototype3-presteps.cld.lisp`: prototype 3's pre-steps, small simplifiers that come before Maxima's own where its rule would act on an interval before `simp_intervals` can: empty absorbs on `+`, `*` and `^` (`ia-plus-empty`, `ia-times-empty`, `ia-expt-zero`), holds on `atan2`, `max`, `min`, `floor`, `ceiling` and `signum` (`def-ia-hold`), and domain holds on `*`, `^`, `log`, `sin`, `cos`, `cosh` and `tanh` (`ia-log-hold`, `def-ia-inverse-hold`), with what each does and why, and how to add one; loaded by `ia-walk.cld.lisp`
- `ia-core.cld.lisp`: prototype 2, how IA joins Maxima's `+ * ^` when Maxima has the number-like hook; loaded by `IAstart.cld.lisp` on such a Maxima with `:auto`
- `old-way.cld.lisp`: the old way, IA's own simplifiers for `+ * ^` (`ia-plus`, `ia-times`, `ia-expt-2` as the hook); loaded by `IAstart.cld.lisp` with `:auto` on any other Maxima (or with `cl-user::*ia-way*` set to `:old-way`), and by prototypes 3 and 3b for `simp_intervals`
- `maxima-core-intervals.cld.lisp`: prototype 1, kept to show why it was not taken; not loaded by any file
- `ia-report.cld.lisp`: lists which functions are Stewart Breier's and which are still scaffolding (`sbcl --script Claude-code/ia-report.cld.lisp`)

`tests/`: the tests (written by Claude):

- `IA-tests.cld.lisp`: tests for the library
- `intervalsC-tests.cld.lisp`: tests for `intervalsC.cld.lisp` that ITF1788 does not cover (text output, exact text, interchange encoding, the errors found in the review of 2026-12-18, and a random check that each reverse operation gives back x)
- `axioms-tests.cld.lisp`: runs each check in `SJB-code/axioms.lsp` on 1,000 random intervals of each kind (seed 1788) and compares it with what interval arithmetic says for that law; also checks that each check can say false
- `hw-rounding-tests.cld.lisp`: tests for the hardware rounding switch: the switch off and on give the same ends, the compiled code has no negated or fused multiply, and the rounding mode comes back
- `imagine-tests.cld.lisp`: tests for `imagine.lsp`: 60 checks of rectangles and circles, and 1 known problem (`sbcl --script tests/imagine-tests.cld.lisp`)
- `rtest_ia.mac`: tests for the Maxima operators, functions, named intervals and complex rectangles, in Maxima's test format (the old way and prototype 2)
- `rtest_ia_p3.mac`: tests for prototype 3: the hidden tag, `x - x`, and `simp_intervals`
- `rtest_ia_p3b.mac`: tests for prototype 3b: what is held, the tag in `simp_intervals` (`x - x`, `x*x`, `x/x`), the empty interval, functions
- `axioms-p3-tests.cld.lisp`: the checks of `SJB-code/axioms.lsp` on prototype 3's (or 3b's) results in Maxima, on random intervals
- `json-1788.cld.lisp`: runs a JSON file of tests; by default `mpfr-tests.json`, whose expected answers come from MPFR
- `mpfr-tests-gen.py`: makes `mpfr-tests.json` (Python with `gmpy2`; only needed to make new cases)
- `itl-tests.cld.lisp`: runs the external ITF1788 test cases on the library's operations
- `itl-1788.cld.lisp`: runs the whole ITF1788 suite on `intervalsC.cld.lisp`
- `itl-maxima.cld.lisp`: runs the whole ITF1788 suite through Maxima, each case typed as a user would (`x1 + x2`, `sqrt(x1)`, `interval_hull(x1, x2)`, ...)
- `compare-mpmath.cld.py`: compares `intervalsC.cld.lisp` with mpmath's interval arithmetic on random intervals (Python with `mpmath`, and SBCL)

## Use

The files load each other from their own folder, so you can run these from
anywhere; give the path to the file if you are not in the project folder.

    sbcl --noinform --non-interactive --load tests/IA-tests.cld.lisp

In Maxima, load `IAstart.cld.lisp`, which loads `intervalA-ops.cld.lisp` and,
through it, the other Maxima files, and then joins IA to Maxima's `+ * ^` by
prototype 3b, the default, or another way if asked for (see "Ways into
Maxima"). The examples in this section and in "Examples" compute at once, as
with `:auto` (prototype 2 or the old way); in prototype 3b or 3, give the
expression to `simp_intervals`. The operators, the functions and the named functions all
work:

    load("IAstart.cld.lisp")$
    ia(1,2) - ia(1,2);             /* ia(-1,1,com) */
    interval_sub([1,2], [1,2]);    /* ia(-1,1,com) */

Loading only `intervalA-maxima.cld.lisp` gives the named functions, such as
`interval_sub`, but not the operators: `23.0*ia(-2,8)` would stay as typed.

The switch `ia_ops` turns the interval operators off and on:

    ia_ops: false$                 /* Maxima's own + - * / ^, sin, ... and ":" */
    ia(1,2) + ia(3,4);             /* ia(3,4,com)+ia(1,2,com), left alone */
    ia_ops: true$                  /* the interval versions again (the default) */
    ia(1,2) + ia(3,4);             /* ia(4,6,com) */

While it is off, named ranges are kept but not applied, and `ia(...)`, the
named functions (`interval_add`, ...), `∩`, `∪` and the disks still work.

### Decorations

IEEE 1788 has two kinds of interval: bare, and decorated. A decoration
records how an interval was computed, from strongest to weakest:

- `com`: every operation was defined and continuous on its inputs, and the
  result is bounded
- `dac`: the same, but the result may be unbounded
- `def`: every operation was defined, but one may not be continuous (as
  `floor` at a jump)
- `trv`: nothing is known; some operation may have been used outside its
  domain (as `sqrt` below 0)
- `ill`: NaI, "Not an Interval", shown as `ia(nai)`

The switch `ia_decorations` turns them on and off. It is true by default:
loading IA sets it to true, and `kill(all)` leaves it as it is.

    ia(1,2);                       /* ia(1,2,com) */
    ia(1,inf);                     /* ia(1,inf,dac) */
    ia(1,2,def) + ia(3,4);         /* ia(4,6,def): the weakest decoration wins */
    sqrt(ia(-1,4));                /* ia(0,2,trv) */
    ia(3,1);                       /* ia(nai), with a message */
    ia(nai) + 1;                   /* ia(nai) */
    ia_decorations: false$
    ia(1,2) + ia(3,4);             /* ia(4,6), bare */
    ia(3,1);                       /* ia(empty), with a message */

While it is on:

- `ia(a,b)` is `com`, or `dac` if unbounded (1788 `newDec`). `ia(a,b,dec)`
  sets the decoration, weakened if it does not fit (1788 `setDec`): an
  unbounded interval cannot be `com`, and `ill` gives NaI. The empty
  interval, `ia(empty)`, is always `trv`.
- A number counts as a `com` point, and an interval made while the switch
  was off counts as `com` (or `dac`). A point result becomes a number only
  when it is `com`; a `trv` point such as `sqrt(ia(-1,0))`, `ia(0,0,trv)`,
  stays an interval so that its decoration is kept.
- Each result has the weakest of its inputs' decorations and the
  operation's own, as 1788 sets them for each operation (`d-interval-add`
  and the rest in `intervalsC.cld.lisp`). Intersection, hull (`∩`, `∪`),
  the reverse functions and cancellation always give `trv`.
- NaI gives NaI from every operation. The numeric functions of NaI
  (`interval_mid`, ...) are `und`, and its comparisons (`interval_subset`,
  `interval_emptyp`, ...) are `false`.
- `interval_decoration(X)` gives the decoration (1788 `decorationPart`),
  `interval_part(X)` the bare interval (`intervalPart`; for NaI the empty
  interval, with a message), `interval_new_dec(X)` and
  `interval_set_dec(X, dec)` decorate one (`newDec`, `setDec`), and
  `interval_naip(X)` tells whether X is NaI (`isNaI`).
- Text and interchange carry the decoration: `interval_to_text(ia(1,inf))`
  is `"[1, Inf]_dac"`, `interval_from_text("[1,2]_def")` is
  `ia(1.0,2.0,def)`, and `interval_encode` gives 17 octets.

While it is off, a typed decoration is ignored, NaI is the empty interval,
and everything is as before 2026-12-29. The sign of an interval (`is`,
`sign`) does not depend on its decoration.

### Exceptions

IEEE 1788 names three exceptions that IA can meet. Each one is signalled,
and the operation still gives its result, so a computation goes on:

| Exception | When | Result |
|---|---|---|
| UndefinedOperation | the input makes no interval: `ia(3,1)`, `interval_from_text("[3,1]")`, `interval_from_exact("[3,1]")`, `interval_decode` of octets that are no interval, the decoration `ill` | `ia(nai)` (bare: `ia(empty)`) |
| PossiblyUndefinedOperation | text whose exact ends are reversed but round to an interval: `interval_from_text("[0.30000000000000001, 0.3]")` | the interval |
| IntvlPartOfNaI | `interval_part(ia(nai))` | `ia(empty)` |

`ia_exceptions` says how an exception is shown:

    ia_exceptions: message$   /* the default: print it and go on */
    ia_exceptions: silent$    /* go on, printing nothing */
    ia_exceptions: stop$      /* a Maxima error: errcatch(ia(3,1)) is [] */

(`stop`, not `error`: `error` is a Maxima variable, the last error message.)
Whatever the setting, IA keeps a list of the exceptions met, once each, in
the order first met, as IEEE 754 keeps its flags:

    interval_clear_exceptions()$
    ia(3,1)$  interval_part(ia(nai))$
    interval_exceptions();    /* [UndefinedOperation, IntvlPartOfNaI] */

`kill(all)` leaves the switch and the list as they are; loading IA sets
`ia_exceptions` back to `message`.

## .lsp / .cld.lisp Convention

.lsp files are mostly written by me, and the .cld.lisp files are almost completely written by Claude.

## Progress report

Current work is on updating my files so that they take over the Claude scaffolding.

**Core library** (section 0 of `intervalsC.cld.lisp`, from `intervals.lsp`)

- Addition, subtraction, multiplication, division, reciprocal, square and
  whole-number powers (`interval-expt`, positive, zero and negative)
- Interval exponents, X^Y = {x^y}, as `interval-interval`: exact corner values
  (`expt-i`) when all four ends are rational and both exponents whole numbers;
  otherwise exp(Y × log X) (suggested by R. J. Fateman; X and Y each appear
  once, so there is no dependency problem), now computed by the tight
  `interval-pow`. A base entirely below 0 gives the empty
  interval, since `x^y` is only real for whole-number `y`; a base that crosses 0
  is clipped to start at 0; a whole-number point exponent goes to
  `interval-expt`, so negative bases still work there. For a base of [0,0],
  `0^y` is 0 for y > 0, while `0^0` and `0^negative` are undefined (IEEE `pow`);
  `[0,0]^0` as a point exponent is 1 (IEEE `pown`)
- Intersection and hull
- Unbounded intervals using `inf` and `minf`, including 0 × inf = 0
- Division by intervals containing zero
- A constructor, `nums-to-interval`, that returns empty for invalid bounds
- Empty inputs (`nil nil`) handled; the hull of an empty and a non-empty interval
  is the non-empty one
- Reversed endpoints, `inf` as a lower end and `minf` as an upper end give an
  empty result from every operation (`bad-interval-p`), in Maxima too, with
  a message.
- Set semantics: [1,2] - [1,2] gives [-1,1]
- `point-simplify`: the number a for a single point [a, a] (the float end, if
  there is one), otherwise the interval; used by Maxima for point results
- Exact arithmetic for integers and ratios
- Floats: each end is computed exactly and rounded outward once, to the
  nearest double (the tightest result); past the largest double it is `inf`

**Maxima interface**

- `interval_add`, `interval_sub`, `interval_mult`, `interval_div`,
  `interval_hull`, `interval_intersect`, `interval_sqr`, `interval_recip`
  (tight; the library's `interval-add` and the rest). Each returns an interval, such as
  `ia(4,6)`, so results can be used in further calculations
- The other IEEE 1788 operations as named functions:
  - numbers: `interval_inf`, `_sup`, `_mid`, `_rad`, `_midrad`, `_wid`,
    `_mag`, `_mig` (`und` where 1788 gives NaN, as for the empty interval)
  - comparisons: `interval_emptyp`, `_entirep`, `_equal`, `_subset`, `_less`,
    `_precedes`, `_interior`, `_strict_less`, `_strict_precedes`, `_disjoint`,
    `_commonp`, `_singletonp`, `_member(x, X)`, and `interval_overlap`
    (`meets`, `overlaps`, `contains`, ...)
  - functions: `interval_pown(X, n)`, `_rootn(X, n)`, `_pow`, `_hypot`,
    `_fma`, `_exp2`, `_exp10`, `_expm1`, `_log2`, `_log10`, `_logp1`,
    `_rsqrt`, `_trunc`, `_round_ties_to_even`, `_round_ties_to_away`,
    `_cancel_minus`, `_cancel_plus`
  - reverse operations, called as `f_rev(C, X)`, or `f_rev(C)` for X
    everything, `ia(minf,inf)`: `interval_abs_rev`,
    `_sqr_rev`, `_cosh_rev`, `_sin_rev`, `_cos_rev`, `_tan_rev`,
    `_pown_rev(C, n)`, `_mul_rev(B, C, X)`, `_mul_rev_to_pair(B, C)`,
    `_pow_rev1`, `_pow_rev2`
  - text: `interval_from_text("[1.2345]")`, `interval_to_text(X)`,
    `interval_to_text(X, digits)`, `interval_to_text(X, digits, uncertain)`,
    `interval_to_exact(X)` and `interval_from_exact(s)`; interchange octets:
    `interval_encode(X)`, `interval_decode(list)`
- Decorations (`ia_decorations`, on by default): see "Decorations" under
  "Use"
- 1788 exceptions show as a message, and the operation still returns its
  result: `ia(3,1)` prints
  `interval: UndefinedOperation in ia: ends 3, 1` and gives
  `ia(nai)` (`ia(empty)` with `ia_decorations: false`). `ia_exceptions`
  chooses message, silent or stop: see "Exceptions" under "Use"
- Conversion of Maxima's ratios and infinities
- Point results: when an operator or function gives a single point, Maxima
  shows the number, so `ia(1,1)*x` is `x` and `exp(ia(0,0))` is `1`
  (`result-value`, using `point-simplify`). See the update of 2026-12-20 above
  for what stays an interval.
- Bigfloats: a bigfloat end comes in as its exact value (`bigfloat-way-in`).
  When any input was a bigfloat, the result goes out as bigfloats at the current
  `fpprec`, the low end rounded down and the high end rounded up
  (`bigfloat-way-out`)
- No changes to Maxima's source files. Loading `intervalA-ops.cld.lisp` does change
  how a running Maxima works; see "How it connects to Maxima" below.

**Testing**

Since 2026-12-24 the tests run on `intervals.lsp`'s functions where it has
them, and on the scaffolding elsewhere. Results on 2026-12-25, with the exact
rounding in `intervals.lsp`: IA-tests 232 ok, 0 FAIL; `intervalsC-tests.cld.lisp`
86 ok, 0 FAIL; the MPFR cases all exact; the 559 ITF1788 cases all exact; the
whole ITF1788 suite 9,119 exact, 0 wider, 0 wrong, and the 18 known narrower
(the same as the scaffolding alone); imagine-tests 60 ok; `rtest_ia.mac`
405/406. The one Maxima check that failed then (reading `(%log %sin)` as a
Lisp list) passes now. On 2026-12-29, with decorations in Maxima:
`rtest_ia.mac` 513/513, and the whole ITF1788 suite through Maxima 9,097
exact (7,423 bare, 1,674 decorated), 0 wider, 0 wrong (see "Test Suite").

The counts below were measured on the scaffolding alone, before 2026-12-24.

- 227 passing checks for the library (232 since 2026-12-24)
- 2,383 cases whose expected answers were computed by
  [MPFR](https://www.mpfr.org/) (through `gmpy2`), independently of this
  library: 34 functions on random, very large, very small, unbounded and
  hard-to-round inputs. All exact, as were 75,582 more from other random seeds
  (2026-12-18). Not covered: `fma`, decorations, reverse operations, and the
  rounding, comparison and set operations, which ITF1788 tests.

      sbcl --script tests/json-1788.cld.lisp

- 559 cases from the [ITF1788 test suite](https://github.com/oheim/ITF1788)
  (bare `add`, `sub`, `mul`, `div`, `recip`, `sqr`, `intersection`,
  `convexHull`): all 559 exact (411 before the migration of 2026-12-18). With a local copy of the suite:

      sbcl --script tests/itl-tests.cld.lisp /path/to/ITF1788/

- 530 checks for the Maxima operators, functions, named intervals, complex
  rectangles and disks, decorations and exceptions, in `rtest_ia.mac`
  (Maxima's test format); all but the last 46 run with `ia_decorations: false`. Run from this folder:

      maxima --very-quiet --batch-string=':lisp (defparameter cl-user::*ia-way* :auto)
      load("IAstart.cld.lisp")$ batch("tests/rtest_ia.mac", test)$'

  A float result is compared as text, because Maxima's test runner compares
  floats only approximately; named intervals and `[a,b]` lists are tested
  through `ia_typed("...")`, which evaluates its input as the prompt does.

- 22,000 random double intervals (2,000 each for `add`, `sub`, `mult`,
  `div`, `sqr`, `sqrt`, `exp`, `log`, `sin`, `cos`, `tan`), compared with
  the exact result (400 bits) rounded outward and with mpmath's interval
  arithmetic (2026-12-22): every result is the tightest double interval; none
  is too narrow. mpmath gives a wider result in 2 `sin`, 2 `cos` and 99 `tan`
  cases. With SBCL and `mpmath` installed:

      python3 tests/compare-mpmath.cld.py

- 60 checks for the rectangles and circles of `imagine.lsp`
  (`sbcl --script tests/imagine-tests.cld.lisp`), including 1000 random points
  for each operation, which must land inside the answer. Since 2026-12-25
  `circle-mult` takes |c| rounded up (`abs-up`, through `interval-sqrt`), so
  `{1+i; 0}·{0; 1}` contains the point 1+i and |3+4i| is exactly 5; before,
  `abs` rounded |c| to the nearest float, sometimes down. One known problem:
  a center with float parts is an error in `circle-mult`.

- The whole ITF1788 suite on `intervalsC.cld.lisp`, and 86 further checks (`sbcl --script tests/intervalsC-tests.cld.lisp`): see "IEEE 1788
  functions" below.

**Operator support**

- `+`, `-`, `*`, `/`, whole-number powers and interval exponents work on
  intervals, numbers and symbols:

      load("IAstart.cld.lisp")$
      ia(1,2) + ia(3,4);          /* ia(4,6,com) */
      ia(1,2) + a;                /* a + ia(1,2,com) */
      ia(5,7) - ia(1,2);          /* ia(3,6,com) */
      ia(-2,1) * ia(3,4);         /* ia(-8,4,com) */
      ia(1,2) / ia(3,4);          /* ia(1/4,2/3,com) */
      ia(-3,2)^2;                 /* ia(0,9,com) */
      1/ia(0,4);                  /* ia(1/4,inf,trv): 1/x is not defined at 0 */
      ia(-3,2)^3;                 /* ia(-27,8,com) */
      ia(-2,3)^4;                 /* ia(0,81,com) */
      ia(1,2)^(-2);               /* ia(1/4,1,com) */

- Named intervals are considered objects; they follow interval rules, except in an
x - x case, whereby they cancel, as same-objects.

      x: ia(1, 3)$      /* or setrange(x, 1, 3)$ */
      y: ia(5, 6)$
      x - x;          /* 0 */
      x + y;          /* ia(6,9,com) */
      x - y;          /* ia(-5,-2,com) */
      2*x - x;        /* ia(1,3,com) */

  Assigning again replaces the range: `x: x + 1` gives `x` the range
  [2,4] (`ia(2,4,com)`), and `x: 5` makes `x` an ordinary variable again. `kill(x)` or
  `unsetrange(x)` removes the range. An assignment whose value is an
  expression keeps the names in it: after `s: x + y`, `s - x` is `y`, so
  `ia(5,6,com)`. Only a variable assigned at top level gets a range;
  function parameters, `block` locals and subscripted variables (`a[1]`)
  hold the interval as an ordinary value, so there `w - w` is
  `ia(-2,2,com)`. A named range is not listed in `values`. With a range set, `x*x` gives the tight square
  (`setrange(x,-3,2)$ x*x;` is `ia(0,9,com)`), because Maxima turns it into
  `x^2` first.

- An end may be a real constant, which IA encloses itself:
  `ia(0, sqrt(2))` is `ia(0, 1.4142135623730951, com)`, and `ia(-sqrt(2), 0)` has
  the double just below the square root as its low end. An end with a
  variable in it, as in `ia(p,q)`, is an error.
- `∩` (intersection) as an operator: `ia(1,3) ∩ ia(2,4)` is
  `ia(2,3,trv)` (1788 decorates intersection and hull `trv`); with
  symbols, `x ∩ y` stays as typed.
- `∪` (union) as an operator, the same as `interval_hull`:
  `ia(2,4) ∪ ia(3,5)` is `ia(2,5,trv)`. When the two do not meet,
  the result also covers the gap: `ia(1,2) ∪ ia(3,4)` is
  `ia(1,4,trv)`.
- Order of operations: the same as for numbers, `^`, then `*` and `/`, then `+`
  and `-` (`-X^2` is `-(X^2)`, and `A - B - C` is `(A - B) - C`). `∩` comes
  after all of these, then `∪`, then comparisons such as `=`. So `A + B ∩ C`
  is `(A + B) ∩ C`, `X^2 ∩ B` is `(X^2) ∩ B`, and `A ∪ B ∩ C` is
  `A ∪ (B ∩ C)`. Use parentheses for any other grouping.
- `[a,b]` as an interval (the old way only): loading `intervalA-ops.cld.lisp` sets and prints
  `interval_lists: true`. Then `+ - * / ^` (and `∩`, `∪`) read a list of two
  numbers as an interval: `[minf,2]*[3,5]` is `ia(minf,10,dac)`. A list on its
  own, a list of any other length, and a list combined with a symbol
  (`x*[1,2]`) stay ordinary Maxima lists. This applies only to
  arithmetic you type, including variables that hold a list. `[x,y]` works once
  `x` and `y` both have values; until then it is an ordinary list. A line that calls
  another function, such as `mean([1,2])` or your own `f([1,2],[3,4])`, gets
  Maxima's ordinary lists, so inside functions write `ia(a,b)`.
  `interval_lists: false` turns it off everywhere.
- `minf` is minus infinity. `-inf` is also accepted as an end and becomes
  `minf`: `ia(-inf,2)` is `ia(minf,2,dac)`.
- `%pi` and `%e` can be ends: `ia(%pi,4)` is
  `ia(3.141592653589793,4,com)`, the low end being the double just below
  pi. The same goes for `setrange`.

**Intervals in algebraic expressions (current work)**

An interval can replace a variable in a polynomial or a rational expression,
by `subst`, `ev`, a function definition or a named range:

      subst(ia(1,2), x, x^2 - 3*x + 2);        /* ia(-3,3,com) */
      f(t) := t^2 + 3*t + 1$  f(ia(-3,2));     /* ia(-8,16,com) */
      subst(ia(1,2), x, (x+1)/(x+2));          /* ia(1/2,1,com) */
      ia(2,3)^ia(1,2);                         /* ia(2,9,com) */
      ia(2,3)^(5 - ia(0,1));                   /* ia(16,243,com) */

The limitations found so far:

| Limitation | Example |
|---|---|
| An expression with a symbol that has no range is left unevaluated | `ia(1,2)^x`, and `ia(1,2)^(5 - x + ia(1,2))` becomes `ia(1,2)^(ia(6,7)-x)` |
| `%pi` and `%e` stand in as two doubles that enclose them, so results are slightly wider than the true range | `sin(%pi*ia(0,1))` gives `ia(-3.2e-16,1.0,com)` |
| `tan` of an interval that may contain a pole is the whole line, not two pieces | `tan(ia(1,2))` gives `ia(minf,inf,trv)` |
| Functions outside IEEE 1788 are left unevaluated | `gamma`, `erf`, `sec` of an interval |
| The dependency problem: each occurrence of a variable is independent, so the result can be much wider than the true range | `x^2 - 3*x + 2` on [1,2] gives `[-3,3]`; the true range is about `[-0.25,0]` |
| Named ranges apply everywhere, including to the output of other commands | after `setrange(p,1,2)`, `solve(p^2=4)` shows `[ia(1,2) = -2, ...]` |
| Only partly tried | `integrate` and `limit` work where they need the sign of an interval (see the update of 2026-12-28); `diff`, lists, matrices and plotting are not yet tried |

**How it connects to Maxima**

Loading IA changes the running Maxima in the places below. It does not edit Maxima's files. The arithmetic itself is the
library's: `interval-add-tight`, `interval-mult-tight` and
`interval-div-tight` are other names for `interval-add`,
`interval-multiply` and `interval-div` in `intervals.lsp`, which are
tight.

| Lisp definition | What it does |
|---|---|
| `ia-core-add`, `ia-core-times`, `ia-core-expt`, registered with `register-number-like` (prototype 2) | `+`, `*` and `^` when Maxima's own simplifier meets intervals, with `%pi` and `%e` joining them |
| `ia-plus`, hooked on Maxima's `mplus` (the old way) | `+` and `-` of intervals (`interval-add-tight`) |
| `ia-times`, hooked on Maxima's `mtimes` (the old way) | `*` of intervals (`interval-mult-tight`) |
| `ia-expt` | whole-number powers of an interval (IEEE 1788 `pown`, `interval-pown`); `^(-1)` is the reciprocal (`1/x`); called by `ia-expt-2` |
| `ia-quotient`, hooked on Maxima's `mquotient` | `a/b` of intervals, numbers and constants, at once by the tight 1788 division (`interval-div-tight`), before Maxima turns it into `a*b^(-1)`, which would round twice |
| `ia-expt-2` (in `intervalA-maxima-2.cld.lisp`), hooked on `mexpt` in the old way, and called by `ia-core-expt` in prototype 2 | an interval or number raised to an interval, or to `%pi`/`%e`, and `sqrt` and other fractional number powers of an interval (IEEE 1788 `pow`, `interval-pow`, exact for perfect powers); `%e^X` is `exp`; whole-number powers, including `ia(n,n)`, still go to `ia-expt` |
| `ia-sin`, `ia-cos`, `ia-tan`, `ia-log`, `ia-abs`, `ia-asin`, `ia-acos`, `ia-atan`, `ia-sinh`, `ia-cosh`, `ia-tanh`, `ia-asinh`, `ia-acosh`, `ia-atanh`, `ia-floor`, `ia-ceiling`, `ia-signum`, hooked on `%sin`, `%cos`, ..., `$floor`, `$ceiling`, `%signum` | the function of a numeric interval; anything else is passed to Maxima's own simplifier |
| `ia-max`, `ia-min`, `ia-atan2`, hooked on `$max`, `$min`, `%atan2` | the same, for functions of several arguments |
| `$ia` | the typed `ia(a,b)` or `ia(a,b,dec)` itself: checks numbers, encloses constant ends (`end-value`, `constant-enclosure`), decorates the result while `ia_decorations` is true, gives `ia(nai)` (bare: `ia(empty)`), with a message, for a reversed or impossible pair, and is an error for an end with a variable in it; returns the noun `((%ia simp) a b)`, which prints as `ia(a,b)` (properties `verb`, `noun` and `reversealias` on `$ia` and `%ia`) |
| `simp-ia-held` and `simp-ia-noun`, the simplifiers of `$ia` and `%ia` | a quoted `'ia(a,b)` is checked as typing it would be, so its ends cannot get past the checks |
| `ia-sign`, the `sign-function` of `%ia` | the sign of an interval for Maxima's sign code (`is`, `sign`, `<`, `>`, and the sign questions of `integrate`, `limit`, `solve`), from its ends |
| `toplevel-macsyma-eval` | **redefines a Maxima internal** (from `src/macsys.lisp`): after each input is evaluated, named ranges are substituted by `$ival` |
| `ia_ops` | the switch: `ia_ops: false$` puts back Maxima's own simplifiers and top-level step (and, in prototype 2, takes back the registration) |
| `ia_hw_rounding` | the switch for hardware rounding (false by default; SBCL only): `+ - * /` and `sqrt` of intervals with double ends use the hardware's directed rounding, with the same answers; setting it true first checks the hardware against the exact way |
| `ia_way` | read-only: `prototype_3b` (the default), `prototype_3`, `old_way` or `prototype_2`, the way `IAstart.cld.lisp` loaded |
| `ia-keep-after-kill` (`intervalA-ops.cld.lisp`) | when IA puts a simplifier on an operator, it is also put in Maxima's saved property list of the operator, so `kill("*")` (or `kill(all)` after `put("*", ...)`) keeps IA's simplifier, or prototype 3's pre-step, instead of putting Maxima's own back |
| `ia-plus-empty`, `ia-times-empty` (prototype 3, `prototype3-presteps.cld.lisp`), on `mplus`, `mtimes` | pre-steps on `+` and `*`: the empty interval (or NaI) among the arguments is the result; on `*`, held where `x^a*x^b = x^(a+b)` would lose a restriction (`sqrt(x)*sqrt(x)`); anything else to Maxima's `simplus`, `simptimes` |
| `ia-expt-zero` (prototype 3, `prototype3-presteps.cld.lisp`), on `mexpt` | the pre-step on `^`: an empty (or NaI) base or exponent is the result, `x^0` for an interval `x` by IEEE 1788 `pown`; held where `(x^a)^b = x^(a*b)` or `exp(log(z)) = z` would lose a restriction; anything else to Maxima's `simpexpt` |
| `ia-log-hold`, `ia-sin-hold`, `ia-cos-hold`, `ia-cosh-hold`, `ia-tanh-hold` (prototype 3, `prototype3-presteps.cld.lisp`), on `%log`, `%sin`, `%cos`, `%cosh`, `%tanh` | domain holds: `log(x^2)` (and `log` of a product, for `logexpand` `all` or `super`), `sin(asin(z))`, `cos(acos(z))`, `cosh(acosh(z))` and `tanh(atanh(z))` held for `simp_intervals` when the interval may reach out of the domain; anything else to Maxima's own |
| `ia-atan2-hold`, `ia-max-hold`, `ia-min-hold`, `ia-floor-hold`, `ia-ceiling-hold`, `ia-signum-hold` (prototype 3, `def-ia-hold`), on `%atan2`, `$max`, `$min`, `$floor`, `$ceiling`, `%signum` | holds: the function of numbers and intervals is held for `simp_intervals` (for `atan2`, not when `y = x` or `y = -x`); anything else to Maxima's own |
| `$simp_intervals` (prototype 3, `ia-walk.cld.lisp`) | `simp_intervals(expr)`: puts IA's simplifiers on for the moment (`with-ia-simplifiers`) and simplifies `expr` again, `x*y^-1` as one division |

The last one is the delicate one. Maxima cancels `x - x` before the ranges are
applied, which is why the substitution has to come last. The original function
is saved in `*orig-toplevel*` and still called first, so Maxima's own error
handling keeps working, and loading the file twice does not wrap it twice.

Things to know:

- Tested only with Maxima 5.50.0. A later release could change that function.
- Maxima's `unit` package (in `share/contrib`) also redefines
  `toplevel-macsyma-eval`. Use one or the other.
- The results shown as `%o1`, `%o2`... already hold intervals, so reuse the
  names rather than the labels.
- Loading the file changes how Maxima simplifies `+`, `*` and `^` for that session.

## IEEE 1788 functions (`intervalsC.cld.lisp`)

`intervalsC.cld.lisp` has an implementation of the operations of IEEE 1788 for
binary64 (double) endpoints, written by Claude. It keeps to the library's
conventions: an interval is passed as two arguments `lo hi` and comes back as a
list `(lo hi)`, the empty interval is `nil`, and `inf` / `minf` stand for the
infinities. If every input is an integer or ratio, results that are exact stay
exact (`(interval-sqrt 4 9)` is `(2 3)`); otherwise the ends are doubles.

**How the results are made tight.** Each function is computed on exact
rationals: a series with a proven bound on what is left over, giving a bracket
`[l, h]` that holds the true value at `p` bits. If `l` and `h` round to the
same double, that double is the answer; if not, the work is repeated at twice
the precision (64, 128, ... up to 4096 bits). This is Ziv's strategy. The
result is the correctly rounded value at each end, rounded outward, so the
interval is the tightest one in doubles. Nothing is taken on trust from the C
math library.

**What it has**

- Arithmetic: `interval-add-tight`, `-sub-tight`, `-mult-tight`,
  `-div-tight`, `-recip-tight`, `-sqr-tight`, `interval-fma`, `interval-neg`,
  `-pos`. Since 2026-12-24 the `-tight` names only call the library's
  `interval-add` and the rest, which are tight; they are kept because the
  Maxima interface and the test runners use them.
- Powers and roots: `interval-sqrt`, `-rsqrt`, `-pown`, `-pow`, `-rootn`,
  `-hypot`, and the tight `X^Y` (`interval-interval-tight`).
- Exponentials and logarithms: `interval-exp`, `-exp2`, `-exp10`, `-expm1`,
  `-log`, `-log2`, `-log10`, `-logp1`.
- Trigonometric: `interval-sin`, `-cos`, `-tan`, `-asin`, `-acos`, `-atan`,
  `-atan2`; hyperbolic: `interval-sinh`, `-cosh`, `-tanh`, `-asinh`, `-acosh`,
  `-atanh`.
- Rounding and others: `interval-floor`, `-ceil`, `-trunc`,
  `-round-ties-to-even`, `-round-ties-to-away`, `-sign`, `-abs`, `-min`,
  `-max`.
- Reverse operations (the `x` in `X` with `f(x)` in `C`): `interval-abs-rev`,
  `-sqr-rev`, `-pown-rev`, `-sin-rev`, `-cos-rev`, `-tan-rev`, `-cosh-rev`,
  `-mul-rev`, `-mul-rev-to-pair` (two-output division), `-pow-rev1`,
  `-pow-rev2`.
- Cancellation: `interval-cancel-minus`, `-cancel-plus`.
- Numeric functions: `interval-inf`, `-sup`, `-mid`, `-rad`, `-mid-rad`,
  `-wid`, `-mag`, `-mig`.
- Comparisons: `interval-empty-p`, `-entire-p`, `-equal-p`, `-subset-p`,
  `-less-p`, `-precedes-p`, `-interior-p`, `-strict-less-p`,
  `-strict-precedes-p`, `-disjoint-p`, `-common-p`, `-singleton-p`,
  `-member-p`, and `interval-overlap` (the 13 cases such as `:overlaps`,
  `:contains`).
- Exact sums and dot products, rounded to nearest: `interval-sum`, `-sum-abs`,
  `-sum-sqr`, `-dot`.
- Constructors: `interval-from-nums` and `text-to-interval`, which reads the
  1788 text forms: `"[1.2345]"` (rounded outward), `"[1,+infinity]"`,
  `"[-1/10, 1/10]"`, `"[0x1.8p3, 4]"`, `"[empty]"`, `"[entire]"`, `"[,]"`, and
  the uncertain form `"3.56?1"` (3.56 plus or minus 0.01; `?u`, `?d` and `??`
  too).
- Exceptions: `undefined-operation`, `possibly-undefined-operation` and
  `interval-part-of-nai`, raised with `signal` by the constructors, `set-dec`
  and `interval-part`. Unhandled, they change nothing: the call still returns
  its result (empty or NaI), as the standard asks. To see them, bind a
  handler: `(handler-bind ((interval-exception (lambda (c) (print c))))
  (text-to-interval "[3,1]"))`.
- Formats: `interval-to-text` (decimal, rounded outward so that reading it
  back contains the interval; `[l, u]` or the uncertain form `m?r`; any
  number of digits), `interval-to-exact` and `exact-to-interval` (hex for
  doubles, ratios otherwise; the round trip is exact), and the interchange
  encoding `interval-encode` / `interval-decode` (16 octets: the IEEE 754
  binary64 encodings of the two ends, most significant octet first, plus one
  octet for a decoration). The octet order and the decoration octet values
  follow my reading of 1788 and have not been checked against its text.
- Decorations: a decorated interval is the list `(lo hi dec)`, `dec` one of
  `com`, `dac`, `def`, `trv`, or `ill` for NaI (not an interval). `new-dec`,
  `set-dec`, `interval-part`, `decoration-part`, `nai-p`,
  `d-interval-from-nums` and `d-text-to-interval`, and a decorated version of
  each operation, named with a `d-` in front (`d-interval-sqrt`,
  `d-interval-div`, ...).

**Testing.** `itl-1788.cld.lisp` runs all 19 files of the
[ITF1788 test suite](https://github.com/oheim/ITF1788) (about 9,500 cases):

    sbcl --script tests/itl-1788.cld.lisp /path/to/ITF1788/

Results: 9,119 exact, 18 narrower than the expected answer, 0 wider, 0 wrong,
0 Lisp errors. The 74 cases that expect an exception raise it, except one,
`"[1.0000000000000001, 1.0000000000000002]"`, where the suite expects
`PossiblyUndefinedOperation` but the ends are in order (its decorated twin
expects none), so none is raised. The 18 narrower ones (10 bare and 8 decorated cases, in `cosRevBin`, `sinRevBin`, `tanRevBin`, `pownRev` and `powRev2`)
were checked at high precision with mpmath: they contain the true answer and
are the tightest doubles, where the suite's expected answer is a little looser.
406 cases are skipped: 403 are for functions that are not in IEEE 1788 (`sec`,
`csc`, `cot`, `acot`, `sech`, `csch`, `coth`, `acoth`), and 3 are one malformed
test and two comment lines. The function values were also checked against mpmath at 450 digits for
about 8,000 points, including `sin` near 1e300 and results in the subnormal
range: all were the correctly rounded doubles.

**Conformance notes**

These describe the choices `intervalsC.cld.lisp` makes, in the terms IEEE 1788
uses. They are notes, not a formal conformance statement: they have not been
checked against the text of the standard.

- Flavor: set-based (the only one 1788 defines).
- Interval type: inf-sup, with binary64 (double) ends. As an extension, ends
  may also be exact integers and ratios; if all inputs are exact, results that
  are exact stay exact.
- Accuracy: tightest, for every operation. Each end is the correctly rounded
  double, outward (Ziv's strategy on exact rationals); tested against ITF1788
  and against mpmath at 450 digits.
- Empty interval: `nil` for a bare interval, `(nil nil trv)` decorated. NaI is
  `(nil nil ill)`, decorated only.
- Unbounded ends: `minf` and `inf`; a single interval for every result
  (1/[-1,1] is [-inf, inf]); the two-piece answer comes from
  `interval-mul-rev-to-pair`.
- Exceptions: Common Lisp conditions raised with `signal`, so that by default
  the operation goes on and returns its result.
- Decorations: com, dac, def, trv, ill, for every operation (`d-` functions);
  in Maxima, on by default (`ia_decorations`).
- Text: input in the 1788 forms (`text-to-interval`), output rounded outward
  (`interval-to-text`), exact text both ways, and the binary64 interchange
  encoding.
- Not provided: other formats, mixed-format operations, and bigfloat as a
  1788 type.
- In Maxima (decided 2026-12-29): the 1788 type is inf-sup binary64. Exact
  and bigfloat ends are kept as extensions, and `ia(1,2)` keeps exact ends.
  Bigfloat results are correct enclosures, tight at `fpprec` for `+ - * /`
  and whole-number powers, but only as tight as a double for `sqrt`, `exp`,
  `log`, the trigonometric and hyperbolic functions, and other powers.
  Making those tight at `fpprec` is planned, so that bigfloats could become
  a second 1788 type.

**Not done**

- Only binary64, so there are no mixed-format operations. Bigfloats are
  handled by the Maxima interface (exact on the way in, rounded outward at
  `fpprec` on the way out), not yet as a second 1788 format (see
  "Conformance notes").
- Speed: a function value takes about 5 ms, since each is computed with
  exact rationals.
- No claim of conformance: this has been tested against ITF1788, not checked
  against the text of the standard.

## Floating-point handling

- Integer and ratio endpoints are computed exactly.
- Float results are the tightest doubles: each end is computed exactly (a
  float is the rational it equals) and rounded outward once. Single floats
  give double results.
- Until 2026-12-18 the core library (`intervals.lsp`) widened float results
  outward by |x| × 2ε after the float operation; that was replaced in the
  migration, since it could miss the true value with mixed floats and ratios.
- Bigfloat endpoints are computed exactly as rationals and rounded outward to
  bigfloats at `fpprec` on the way out.
- **Hardware rounding** (2027-01-02, off by default, SBCL only). With
  `ia_hw_rounding: true$` in Maxima, or `(ia-hw-rounding t)` in Lisp, `+ - *
  /` and `sqrt` of intervals whose ends are all finite doubles use the
  hardware's directed rounding. The hardware rounds these correctly in every
  rounding mode, so the answers are the same as with the switch off; only the
  speed changes (µs per call on ordinary doubles: `add` 1.8 to 0.11, `mult`
  6.8 to 0.13). Exact ends, `inf` and `minf` take the exact path as before.
  Each operation sets the mode to round up and puts the caller's mode back
  afterwards, even after an error, so the rest of Maxima never rounds up. The
  low end uses R. Fateman's trick: rounded down is minus the rounded-up
  result of the negatives, so one mode setting gives both ends. (The negation
  is written `0 - x`: SBCL compiles `(-a)*c` to one instruction that negates
  after rounding, which would round the low end up; the tests check the
  compiled code for it.) Turning the switch on first compares the two ways on
  test cases, and it stays off if they differ or the Lisp is not SBCL.

**Known limitations**

- With `interval_empty_form: false`, an empty result cannot be used as input.
- In a typed product, each factor is treated as independent, so
  `ia(-3,2)*ia(-3,2)` is `ia(-6,9,com)`; `ia(-3,2)^2` is
  the tight `ia(0,9,com)`.
- `sqrt` and fractional powers of an interval below 0: a wholly negative base is
  the empty interval, and an interval that crosses 0 is clipped to start at 0.
  Odd roots of negative numbers (the cube root of -8) are not evaluated that way.
- `X^Y` with a base entirely below 0 is the empty interval, and a base that
  crosses 0 is clipped to start at 0 (the convention for real powers: IEEE 1788
  defines `pow` for a positive base, and `pown` for whole-number exponents).
- Maxima's `orthopoly` package uses `interval(c, r)` to mean center and radius.
  Intervals here are written `ia(a,b)`, so the two can be used together. (Until
  2026-12-19 they were also called `interval`, and the two clashed.)
- Maxima's own testsuite (Maxima 5.50.0, SBCL): with `intervalA-ops.cld.lisp`
  loaded, `run_testsuite()` and the share tests,
  `run_testsuite(share_tests=only)`, give the same results as without it.
- The float results of `sqrt`, `exp`, `log`, `sin`, `cos`, `tan` and fractional
  powers are the tightest doubles (see "IEEE 1788 functions"), but they are
  doubles, so with bigfloat inputs they are good to about 16 digits, at any
  `fpprec` (to do 7).
- A number typed as a power, as in `ia(1.0,2.0)*10.0^-1`, is computed by
  Maxima, rounded to nearest, before IA sees it. Typed as a quotient,
  `ia(1.0,2.0)/10.0`, it is divided by IA, rounded outward.
- `%pi` and `%e` are replaced only where they stand next to an interval as a
  plain term or factor, so `ia(1,2)+%pi-%pi` gives
  `ia(4.14...,5.14...,com) - %pi`, and `ia(1,2)*%pi/%pi` gives
  `ia(3.14...,6.28...,com)/%pi`. Both are true, but not simplified.

**Known errors**

None known. The errors found in the review of 2026-12-17 are fixed: bigfloat
ends in `+` and `*`, `{0}^negative` with a float zero, an empty interval first
in a sum or product of three terms, and `ia(a,b)+1` (in Maxima); and, in
the migration of the core library (2026-12-18), a float zero end with an
infinite end in an even power, a square below 0, mixed ratio and float inputs
missing the true value, the hull of two empty intervals (now `nil`), and the
missing docstrings of `def-interval-op` functions. Each has a check in
`IA-tests.cld.lisp` or `rtest_ia.mac` (then `ops-tests.lisp`).

A line-by-line review of `intervalsC.cld.lisp` (2026-12-18) found and fixed more,
each with a check in `intervalsC-tests.cld.lisp`. The serious ones:

- `interval-sin-rev` and `interval-cos-rev` could miss solutions for very
  large x (seen from about 10^26 up), giving the empty interval.
- `interval-pow-rev1` could do the same for exact ends far below the smallest
  double.
- `exact-to-interval` rounded the high end down for a hexadecimal number with
  more digits than a double holds, and accepted reversed ends.
- `interval-decode` accepted NaN, reversed ends and unknown decorations.
- `interval-tan` gave a Lisp error for an exact end within about 10^-27 of a
  pole.

The others were results one double too wide (some exact powers and square
roots), 0 counted as a solution where it is only approached (`pownRev`,
`mulRev`), invalid text accepted, and slowness (`powRev1` with a point
exponent took 45 seconds).

**What remains** (after the review of 2026-12-18)

- A second reader: Claude wrote most of `intervalsC.cld.lisp` and also reviewed it.
- The interchange encoding is not checked against the text of IEEE 1788
  (clause 14): the decoration byte values, and how NaI is encoded, are from
  memory.
- The numeric and comparison functions (`interval-mid`, `interval-subset-p`,
  ...) do not check for reversed ends.
- Reverse trigonometric operations are slow for extreme x: `interval-tan-rev`
  near 10^300 takes about 15 seconds.
- For an exact argument far smaller than any double, such as exp(10^-2000), an
  end can be one double too wide (it still contains the true value).
- A float infinity is understood only by `interval-from-nums`; use `inf` and
  `minf` elsewhere.

## Ways into Maxima

IA can join Maxima's `+`, `*` and `^` in four ways. By default
(`cl-user::*ia-way*` is `:prototype-3b`) `IAstart.cld.lisp` loads prototype
3b. With `:auto` it loads prototype 2 on a Maxima with the number-like hook,
otherwise the old way. Loading says which, with how to switch, and `ia_way`
tells you later. To switch, set it and load again:

    :lisp (defparameter cl-user::*ia-way* :auto)   /* or :prototype-3, :old-way, :prototype-3b */
    load("IAstart.cld.lisp")$

Intervals made in one way still work after switching.

**Prototype 3, if asked for: `Claude-code/ia-walk.cld.lisp`.** Barton Willis
suggested (2026-12-30) a stand-alone function for the interval arithmetic,
so that Maxima's simplifier and evaluator are not changed; the same idea is
R. Fateman's IEVAL (maxima-discuss, 2007), and the hidden tag is Barton
Willis's (maxima-discuss, 2009). Maxima's own `+`, `*`, `^`, functions, `:`
and top-level step are left in place. To Maxima an interval is an unknown
quantity: `ia(1,2) + ia(3,4)` stays a sum. `simp_intervals(expr)` then
simplifies `expr` again with IA's simplifiers on for the moment, so every
`+`, `*`, `^` and function of numbers and intervals in it is done by IA, and
anything with a symbol stays: `simp_intervals(z + ia(1,2) + ia(3,4))` is
`z + ia(4,6,com)`.

Each interval has a hidden tag as its last argument (a symbol made by
`gensym`), not shown in output, `string()` or `tex()`; `args()` shows it.
Each `ia()` makes a new one, so two intervals made separately do not cancel,
while one interval assigned to `x` is one quantity: `x - x` is `0`, `x*x` is
`x^2`, and `simp_intervals(x^2)` with `x: ia(-1,1)` is the tight
`ia(0,1,com)`. This is sound: an interval stands for one unknown real
number, what Maxima does to an expression holds for every real number, and
`simp_intervals` then encloses the value (inclusion monotonicity). Each
result is a new interval, with a new tag.

Things to know:

- `is(x = y)` is false for two intervals made separately; set equality is
  `interval_equal(x, y)`.
- Writing an expression out (`string`, `save`) and reading it back gives
  each interval a new tag.
- No named ranges or `[a,b]` lists: `x: ia(1,2)` is an ordinary assignment,
  and `setrange(x, 1, 2)` means it; Maxima adds lists as lists.
- Pre-steps (`Claude-code/prototype3-presteps.cld.lisp`). Maxima
  simplifies an expression as soon as it is typed, before `simp_intervals`
  is called, and for a few operations its rule is not IEEE 1788's on an
  interval. A pre-step is a small simplifier that comes first on one
  operator, catches those cases, and hands everything else on to Maxima's
  own, unchanged. Three kinds:
  - **Empty absorbs**, on `+`, `*` and `^`: Maxima's `0*x = 0`,
    `x - x = 0`, `x/x = 1` and `x^0 = 1` hold for every real number, so for
    an interval, but not for the empty interval, which holds none. With
    `e: ia(empty)`, `0*e`, `e - e`, `e/e`, `e^0` and `x + e` are all
    `ia(empty)` (and with NaI, `ia(nai)`). An interval to the power `0` is
    IA's `pown`, so `ia(minf,15,dac)^0` is `ia(1,1,dac)`.
  - **Holds**, on `atan2`, `max`, `min`, `floor`, `ceiling` and `signum`:
    Maxima's own decide by the sign of an interval, which lost decorations
    (`signum(ia(-5,-2,trv))` was `-1`), made `atan2(ia(0,0), ia(0,0))` an
    error, and for `ia(minf,inf)` sent `floor`, `ceiling`, `max` and `min`
    into Maxima's `limit` code until it ran out of stack. Now such a
    function of numbers and intervals is held as typed, and `simp_intervals`
    does it by IEEE 1788 in one step: `simp_intervals(atan2(ia(0,0),
    ia(0,0)))` is `ia(empty)`. For `atan2(x, x)` and `atan2(-x, x)`,
    Maxima's exact rule is kept, since it knows they are one quantity:
    with `x: ia(1,2)`, `atan2(x, x)` is `%pi/4`.
  - **Domains**, on `*`, `^`, `log`, `sin`, `cos`, `cosh` and `tanh`:
    Maxima cancels a function against its inverse (`sqrt(x)^2 = x`,
    `sqrt(x)*sqrt(x) = x`, `exp(log(x)) = x`, `sin(asin(x)) = x`), which
    holds for complex numbers but drops the part of the real line where
    1788's `sqrt`, `log`, `asin`, ... are not defined. With
    `x: ia(-1,4)`, `sqrt(x)^2` was `ia(-1,4,com)`; 1788 gives
    `ia(0,4,trv)`. And with `logexpand` true (the default) Maxima makes
    `log(w^2)` into `2*log(w)`, which for `w: ia(-2,-1)` was empty: a
    wrong answer, since `log` of `[1,4]` is not. Where the rewrite would
    drop a restriction the interval reaches, the expression is held, and
    `simp_intervals` works it out from the inside: `simp_intervals(sqrt(x)^2)`
    is `ia(0,4,trv)`, and `simp_intervals(log(w^2))` is
    `ia(0,1.386...,com)`. Where it drops none, Maxima's rewrite stays,
    which is exact and knows `x` is one quantity: with `u: ia(2,3)`,
    `sqrt(u)^2` is `ia(2,3)`, and `x*x` is `x^2`, so
    `simp_intervals(x*x)` is `ia(0,16)` (1788 multiplying two separate
    intervals gives `ia(-4,16)`).

  With them, the ITF1788 suite through Maxima gives 9097 exact and 0 WRONG,
  as the old way does, and Maxima's own test suite (15,551 tests) passes
  with prototype 3 loaded. It runs about 12% slower: 96 s without IA,
  108 s with prototype 3 (means of two runs each, taken in turn). For
  comparison, prototype 2 on the patched Maxima: 112 s without IA, 123 s
  with it (about 10%).
- `ia_ops` has no effect in prototype 3: Maxima's own simplifiers are
  always in place, and `simp_intervals` uses IA's whatever `ia_ops` is.

**Prototype 3b, the default: `Claude-code/ia-walk-3b.cld.lisp`.** A
separate prototype from prototype 3. Prototype 3 lets Maxima's own simplifier work on an
interval and blocks the rules that are not IEEE 1788's with pre-steps;
prototype 3b blocks everything instead. Anything with an interval in it is
held as typed, and anything without one goes through Maxima as usual; a
number and an interval are not combined either, so `1 + ia(1,2)` stays
until `simp_intervals`. The holds follow R. Fateman's partition: one pass
over the arguments of `+` or `*` splits them into those with no interval,
which Maxima combines, and those with one, which are held. Powers and
functions with an interval in an argument are held, and the empty interval
and NaI absorb in `+`, `*` and `^`.

So that an interval used twice is still one quantity, `simp_intervals` uses
the hidden tag: before computing, terms and factors with the same tag are
combined, by rules that are exact for one real number and keep 1788's
domains. With `x: ia(-1,4)`:

- `x - x` is `0`, and `2*x + x - 3*x` is `0`;
- `x*x` is `pown(x,2)`, `ia(0,16,com)` (two separate intervals give
  `ia(-4,16)`);
- `x/x` is `ia(1,1,trv)`, since `x/x` is not defined at `0`; with
  `y: ia(1,2)`, `y/y` is `1`;
- `x^a * x^b` is combined only when that drops no restriction:
  `sqrt(x)*sqrt(x)` stays two square roots, `ia(0,4,trv)`, while
  `sqrt(x)/x` is `x^(-1/2)`, `ia(1/2,inf,trv)`;
- the same works for products and whole-number powers of intervals:
  `x*y - x*y` and `(x+1)^2 - (x+1)^2` are `0`.

Two intervals typed separately have different tags, so
`ia(1,2) - ia(1,2)` is `ia(-1,1,com)`. With prototype 3b, the ITF1788 suite
through Maxima gives 9097 exact and 0 WRONG, as the old way does, the axiom
checks find nothing unexpected, and Maxima's own test suite (15,551 tests)
gives the same results with it loaded as without it. What no hold can reach is the same as in prototype 3: `ratsimp`,
`radcan` and `factor`, `subst` into an expression made before the interval
was put in, and Lisp code that calls a simplifier directly. Maxima's test
suite takes about 10.5% more CPU time with prototype 3b loaded: 89.8 s
without IA, 99.3 s with it (means of three runs each, taken in turn,
2027-01-01).

**The old way: `Claude-code/old-way.cld.lisp`.** IA replaces Maxima's
simplifiers for `+`, `*` and `^` with its own (`ia-plus`, `ia-times`,
`ia-expt-2`): each looks for intervals among its arguments, computes with
them, and hands anything else to Maxima's own. It runs on any Maxima, and it
is what IA uses when Maxima has no number-like hook.

**Prototype 2: `Claude-code/ia-core.cld.lisp`.** R. Fateman suggested
(2026-12-27) the other way round: let Maxima's own simplifier treat an
interval as a kind of number, and call IA only for the arithmetic. A
proposed change to Maxima's source (`src/mutils.lisp` and `src/simp.lisp`)
lets a package register an operator as "number-like":

    (register-number-like '%ia :add f :times g :expt h :joins '($%pi $%e))

Maxima's own `simplus`, `simptimes` and `simpexpt` then add, multiply and
raise such forms as they do numbers, calling the package's functions for the
arithmetic. Since 2026-12-29 the change also hands a sum's or product's
number part to the package once, as `x + 0` or `x * 1`, so that `ia(1,1)*x`
becomes `x`; and the symbols named in `:joins` join an interval as numbers
do, so `%pi*ia(1,2)` is one interval. With it, all 530 tests in
`tests/rtest_ia.mac` pass, decorations included, and the whole ITF1788 suite
through Maxima gives the same results as the old way.

Two conveniences of the old way are not in prototype 2, because Maxima's
own simplifier deals with them before any interval code is asked:

- `[a,b]` lists are not intervals: Maxima's list arithmetic applies, so
  `[1,2]*[3,4]` is `[3,8]`. Write `ia(1,2)*ia(3,4)`.
- `emptyset` is not read as an operand. With `interval_empty_form:
  emptyset`, an empty result is still shown as `emptyset`.

Also, `0` times `ia(empty)` is `0` (IEEE 1788 says empty), because Maxima
makes `0*x` into `0` before it asks the hook; no test covers that.

The change to Maxima is not part of any Maxima release and is not published
here: it is to be proposed to the Maxima project on its mailing list, and a
link will be added once it is posted.

To choose the old way on a Maxima that has the hook, before loading:

    :lisp (defparameter cl-user::*ia-way* :old-way)
    load("IAstart.cld.lisp")$

`ia_ops: false$` and `ia_ops: true$` switch either way off and on.

**Prototype 1: `Claude-code/maxima-core-intervals.cld.lisp`** ran on an
ordinary Maxima. It added intervals to Maxima's `mnump` (its test for "is
this a number?") and reloaded Maxima's simplifier so that it saw the change.
`+` and `*` then worked, but every other use of `mnump` saw intervals too,
and some read an interval as a fraction: `ia(1,2)^2` gave `1/4`. It is kept
to show why `mnump` should be left alone.

## To do

### Next up, in priority order

1. [ ] Intervals as numbers that can stand in anywhere a number can, in this
   order: ~~whole-number powers (`X^3`, `X^(-2)`)~~ (done); ~~`interval^interval`~~
   (done, with double-precision bracketing and exact results for perfect
   powers); ~~enclosures for `%pi`, `%e`~~ (done); ~~`sqrt`, `abs`, `exp`, `log`~~
   (done); ~~`sin`, `cos`, `tan`~~ (done); ~~`asin`, `acos`, `atan`, the
   hyperbolic functions~~ (done). The `intervalsC.cld.lisp` code
   (written by Claude) is checked against mpmath, MPFR and ITF1788, and was
   read line by line by Claude on 2026-12-18; nobody else has reviewed it yet. ~~∩ (intersection) operator~~ (done).
   In prototype 3b, the default (2026-12-30), an interval can stand anywhere
   in an expression: anything with one in it is held, and `simp_intervals`
   computes it with the functions above.
2. [x] Overflow in the core library: very large float results give `inf` or
   `minf` (since the migration, 2026-12-18).
3. [x] `unsetrange`: a way to remove a named range (`kill(x)` does not).
4. [x] `x: ia(1,3)` gives `x` a named range, as `setrange` does, so
   `x - x` is 0 (2026-12-18).
5. [x] Fail politely, not with a Lisp error, on odd input: `ia()` and
   `ia(1,2,3)` give a Maxima error message, an end of `true` or `false`
   gives the empty interval with a message, and `ia(nil,nil)` (symbols)
   is an error (it was kept as typed until 2026-12-28).
6. [x] Small library additions: `interval-inf`, `-sup`, `-mid`, `-wid`,
   `-member-p` (contains), `-singleton-p`, `-empty-p`, `-entire-p`, in
   `intervalsC.cld.lisp`. (A sum of any number of intervals is
   `(reduce ...)` over `interval-add`; the 1788 `interval-sum` is the exact
   sum of numbers.)
7. [ ] Bigfloat versions of `sqrt`, `exp`, `log`, `sin`, `cos`, `tan` and
   fractional powers, so that their results are good to `fpprec` digits.
   (Decided 2026-12-18: not for now; bigfloat inputs give double results.
   Decided 2026-12-29: do it later, so that bigfloats can be a second 1788
   type.)
8. [ ] ~~Mixed floats and ratios in one call~~ (done in the migration);
    ~~two-piece division~~ (done: `interval-mul-rev-to-pair`); complex
    intervals (an extra, not part of IEEE 1788; next).

9. [x] Speed of `exp`, `log`, `sin` and `tan` (done 2027-01-02). Measured 2026-12-22 (µs per
   call on doubles): `add` 2.3, `mult` 5.7, `div` 4.6, `sqrt` 25, `tan` 450,
   `sin` 730, `exp` 4,900, `log` 4,650 (mpmath: 4 to 43; C++ Boost.Interval:
   about 0.1). Most of the time in `exp` went to reducing fractions (bignum
   GCD, 90%), and a point computed `exp` four times. `exp` done 2027-01-01:
   its series and squaring now work in whole units of 2^-f (no fractions),
   and a point is computed once; 4,211 to 62 µs on a point, with the same
   results (`exp2`, `expm1`, `sinh`, `tanh` gain too). `log` done the same
   way 2027-01-01 (its `atanh` series): 4,213 to 71 µs on a point, with the
   same results (`log2`, `log10`, `logp1`, `atanh`, `asinh`, `acosh` gain
   too; `pow` 28,032 to 1,151). `+ - * /` and `sqrt` can use the hardware's
   rounding (`ia_hw_rounding`, 2027-01-02; off by default). `sin`, `cos`,
   `tan`, `asin`, `acos`, `atan` and `atan2` done the same way 2027-01-02
   (their series run once over a bracket, in whole units, and a point is
   computed once), with the same results: µs on a point, `sin` 2,506 to 94,
   `cos` 2,595 to 111, `tan` 2,424 to 116, `asin` 10,004 to 165, `acos`
   11,694 to 206, `atan` 3,601 to 137, `atan2` 12,554 to 140; `sinh` near 0
   253 to 22.

10. [x] Circles that are sure to contain the answer: in `circle-mult`, |c|
    rounded up (`abs-up`, the upper end of `interval-sqrt`) instead of `abs`
    (done 2026-12-25). Still open: centers with float parts (see the known
    problem in `imagine-tests.cld.lisp`).

11. [x] Show intervals as `[1 … 2]` in wxMaxima, as it shows `interval(1,2)`
    (R. Fateman, 2026-12-27; done the same day). IA gives `ia(a,b)` the XML
    that wxMaxima draws as an interval. Seen in wxMaxima 26.12.2:
    `ia(1,2)` shows as `[1 … 2]`, `ia(minf,5)` as `]−∞ … 5]` and
    `ia(1,inf)` as `[1 … ∞[`.

12. [ ] Named functions should see named ranges. Fixed in prototype 3b,
    the default, where `x: ia(1,3)` gives `x` the interval itself:
    `interval_mid(x)` is `2` (checked 2026-12-31). Still open with `:auto`
    (the old way or prototype 2): there `x` is a named range, and
    `sqrt(x)` is `ia(1,1.7320508075688774,com)`, but `interval_mid(x)` is an
    error ("expected an interval ...; found x"), and so are the other
    `interval_` functions. Operators work because named ranges are put in
    after the input line has been evaluated, and a named function checks
    its argument before that (found 2026-12-28).

13. [x] Decorations in prototype 2 (`ia-core.cld.lisp`), so that it gives
    the same decorated results as the old way (done 2026-12-29).

### Done

- [x] `+`, `-` and `*` operators in Maxima
- [x] `/` and `^` for the exponents `-1` and `2`: `ia-expt` hooked on `mexpt`
- [x] Whole-number powers: `interval-expt` in the library, hooked into `ia-expt`.
  Checked against an independent exact-rational reference (computed in SymPy)
  for every pair of endpoints from `minf` to `inf` and exponents -3 to 4
- [x] Functions of intervals in Maxima: `sqrt`, `exp`, `log`, `abs`, `sin`, `cos`,
  `tan`, `%pi`, `%e` (`intervalA-maxima-2.cld.lisp`, `intervalsC.cld.lisp`). Float
  results were first enclosures moved outward by 4 units in the last place;
  since 2026-12-18 they are the tightest doubles (see "IEEE 1788 functions")
- [x] Interval exponents: `interval-interval` and `expt-i` in the library, hooked
  into `ia-expt`. Checked against SymPy's exact powers with `oo` (1392 of 5184
  endpoint combinations compared, the rest being reversed input, `[inf,inf]`
  ends or negative bases with a whole-number exponent) and against
  high-precision mpmath samples
- [x] Interval exponents by exp(Y × log X) (option C, from R. J. Fateman): exact
  corners when everything is rational with whole-number exponents, otherwise
  exp(Y × log X). Checked against SymPy over the endpoint grid with `0^0` and
  `0^negative` undefined (no escapes)
- [x] Bigfloat endpoints in Maxima: `bigfloat-p`, `bigfloat-way-in` and
  `bigfloat-way-out` in the library (outward rounding at any precision; 10,000
  random cases at 56, 100 and 166 bits), wired into the Maxima interface, with
  17 checks in `rtest_ia.mac` (then `ops-tests.lisp`)
- [x] Files load their partners from their own folder, so everything runs from any folder
- [x] Library operations return empty for reversed or impossible endpoints
- [x] Empty intervals in Maxima: an empty result shows as `ia(empty)` (a
  typed `ia(3,1)`, with a message). The switch `interval_empty_form` changes this to
  `emptyset` or `false`. (`false` is output only: it cannot be typed back in.
  `emptyset` is read as an operand only while that form is selected, and
  only in the old way.)
- [x] `numsToInterval` constructor (used by `setrange` in Maxima)
- [x] Named intervals: `setrange`, with ranges applied after each input
- [x] The core library migrated into `intervalsC.cld.lisp` and corrected
  (2026-12-18): exact computation with one outward rounding, so results are
  the tightest doubles; ITF1788 add, sub, mul, div, recip, sqr, pown, pow,
  intersection and convexHull all exact

### Longer term: IEEE 1788

Ticked items are in `intervalsC.cld.lisp` (see "IEEE 1788 functions"), passing
ITF1788, and reachable from Maxima.

- [x] Constants and other constructors: empty, entire, textToInterval, setDec
- [x] Validation and exceptions: invalid endpoints, NaI, signals
- [x] Negation, fused multiply-add
- [x] Elementary functions: square root, powers, exponentials, logarithms,
      trigonometric and hyperbolic functions, rounding, absolute value, min, max
- [x] Reverse operations, including two-output division
- [x] Cancellative operations
- [x] Numeric functions: inf, sup, mid, wid, rad, mag, mig
- [x] Comparisons: isEmpty, isEntire, equal, subset, less, precedes,
      interior, strictLess, strictPrecedes, disjoint
- [x] Decorations
- [x] Recommended extras: overlap, rootn, expm1, logp1, hypot, rSqrt,
      isCommonInterval, isSingleton, isMember
- [x] Exact sums and dot products
- [x] Text and interchange formats
- [x] Conformance documentation: notes, not a formal statement (see
      "Conformance notes" above)

The list of remaining items is based on a third-party summary of IEEE 1788
and has not been checked against the standard's text.

## Credits and license

Started by Stewart Breier, who developed it with guidance from Claude (an AI), which
suggested some of the code, wrote most of the tests, the external test runner
and much of the Maxima interface code.

Later developments, switched to asking Claude to program, with Stewart Breier guiding it.

MIT License; see `LICENSE`.
