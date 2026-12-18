# IA: interval arithmetic in Common Lisp, with a Maxima interface

My goal with IA is to develop interval arithmetic (IA) following the IEEE 1788
guidelines. This is a partial implementation and does not claim conformance.
You may consider it an "On the road to. . .IEEE 1788." If exact specifications
concern you, you should be aware that these have limitations in Lisp. This came
up in the discussion on the Maxima email list, with citations in my references.txt.

## Files

- `intervals.lsp`: the library (developed with SBCL)
- `lisp-h.lsp`: small helper functions for the library (loaded by `intervals.lsp`)
- `intervalA-maxima.lisp`: named functions for Maxima
- `intervalA-ops.lisp`: operator support (`+`, `-`, `*`, `/` and whole-number powers work) and named intervals
- `intervalA-maxima-2.lisp`: interval exponents, `sqrt`, `exp`, `log`, `abs`, `sin`, `cos`, `tan` and the constants `%pi`, `%e` in Maxima (loaded by `intervalA-ops.lisp`)
- `intervalsC.lisp`: the library functions behind them: tight enclosures for fractional powers, `interval-sqrt`, `-abs`, `-exp`, `-log`, `-sin`, `-cos`, `-tan`, and enclosures of pi and e (loaded by `intervalA-maxima-2.lisp`)
- `IA-tests.lisp`: tests for the library
- `ops-tests.lisp`: tests for the Maxima operators (run inside Maxima)
- `itl-tests.lisp`: runs the external ITF1788 test cases

## Use

The files load each other from their own folder, so you can run these from
anywhere; give the path to the file if you are not in the project folder.

    sbcl --noinform --non-interactive --load IA-tests.lisp

In Maxima:

    load("./intervalA-maxima.lisp")$
    interval_sub([1,2], [1,2]);    /* [-1, 1] */

## .lsp / .lisp Convention

.lsp files are mostly written by me, and the .lisp files are almost completely written by Claude.

## Progress report

Progress has been made with the operators: `+`, `-`, `*`, `/`, whole-number
powers (`X^3`, `X^(-2)`, ...) and interval exponents (`X^Y`), and the functions `sqrt`, `exp`, `log`, `abs`, `sin`, `cos`, `tan` and the constants `%pi` and `%e` on intervals. Current work is on the limitations of intervals standing in for
values in algebraic expressions (see below).

**Core library**

- Addition, subtraction, multiplication, division, reciprocal, square and
  whole-number powers (`interval-expt`, positive, zero and negative)
- Interval exponents, X^Y = {x^y}, as `interval-interval`: exact corner values
  (`expt-i`) when all four ends are rational and both exponents whole numbers;
  otherwise exp(Y × log X), using the enclosures of `interval-log` and
  `interval-exp` (suggested by R. J. Fateman; X and Y each appear once, so
  there is no dependency problem). A base entirely below 0 gives the empty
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
  empty result from every operation (`bad-interval-p`)
- Set semantics: [1,2] - [1,2] gives [-1,1]
- Exact arithmetic for integers and ratios
- Outward rounding for floats, going to infinity past the largest double

**Maxima interface**

- `interval_add`, `interval_sub`, `interval_mult`, `interval_div`,
  `interval_hull`, `interval_intersect`, `interval_sqr`, `interval_recip`
- Conversion of Maxima's ratios and infinities
- Bigfloats: a bigfloat end comes in as its exact value (`bigfloat-way-in`).
  When any input was a bigfloat, the result goes out as bigfloats at the current
  `fpprec`, the low end rounded down and the high end rounded up
  (`bigfloat-way-out`)
- No changes to Maxima's source files. Loading `intervalA-ops.lisp` does change
  how a running Maxima works; see "How it connects to Maxima" below.

**Testing**

- 236 passing checks for the library
- 559 cases from the [ITF1788 test suite](https://github.com/oheim/ITF1788)
  (bare `add`, `sub`, `mul`, `div`, `recip`, `sqr`, `intersection`,
  `convexHull`): all results contain the expected interval, 411 of them
  exactly. With a local copy of the suite:

      sbcl --script itl-tests.lisp /path/to/ITF1788/

- 152 checks for the Maxima operators and named intervals, shown as command,
  output and expected output. Run from this folder:

      maxima --very-quiet --batch-string='load("ops-tests.lisp")$'


**Operator support**

- `+`, `-`, `*`, `/`, whole-number powers and interval exponents work on
  intervals, numbers and symbols:

      load("./intervalA-ops.lisp")$
      interval(1,2) + interval(3,4);    /* interval(4,6) */
      interval(1,2) + a;                /* a + interval(1,2) */
      interval(5,7) - interval(1,2);    /* interval(3,6) */
      interval(-2,1) * interval(3,4);   /* interval(-8,4) */
      interval(1,2) / interval(3,4);    /* interval(1/4,2/3) */
      interval(-3,2)^2;                 /* interval(0,9) */
      1/interval(0,4);                  /* interval(1/4,inf) */
      interval(-3,2)^3;                 /* interval(-27,8) */
      interval(-2,3)^4;                 /* interval(0,81) */
      interval(1,2)^(-2);               /* interval(1/4,1) */

- Named intervals (experimental), so that a name cancels with itself. Give a
  name a range, then use it in ordinary expressions:

      setrange(x, 1, 3)$
      setrange(y, 5, 6)$
      x - x;          /* 0 */
      x + y;          /* interval(6,9) */
      x - y;          /* interval(-5,-2) */
      2*x - x;        /* interval(1,3) */

  The name must not have a value (`kill(x)` clears one), and setting it again
  replaces its range. There is no way yet to remove a range, other than
  restarting Maxima. With a range set, `x*x` gives the tight square
  (`setrange(x,-3,2)$ x*x;` is `interval(0,9)`), because Maxima turns it into
  `x^2` first.
- Not yet working: possibly ∩ (intersection)

**Intervals in algebraic expressions (current work)**

An interval can replace a variable in a polynomial or a rational expression,
by `subst`, `ev`, a function definition or a named range:

      subst(interval(1,2), x, x^2 - 3*x + 2);        /* interval(-3,3) */
      f(t) := t^2 + 3*t + 1$  f(interval(-3,2));     /* interval(-8,16) */
      subst(interval(1,2), x, (x+1)/(x+2));          /* interval(1/2,1) */
      interval(2,3)^interval(1,2);                   /* interval(2,9) */
      interval(2,3)^(5 - interval(0,1));             /* interval(16,243) */

The limitations found so far:

| Limitation | Example |
|---|---|
| An expression with a symbol that has no range is left unevaluated | `interval(1,2)^x`, and `interval(1,2)^(5 - x + interval(1,2))` becomes `interval(1,2)^(interval(6,7)-x)` |
| `%pi` and `%e` stand in as two doubles that enclose them, so results are slightly wider than the true range | `sin(%pi*interval(0,1))` gives `interval(-1.2e-15,1)` |
| `tan` of an interval that may contain a pole is the whole line, not two pieces | `tan(interval(1,2))` gives `interval(minf,inf)` |
| Other functions are left unevaluated | `asin`, `atan`, `sinh`, `cosh`, `tanh`, `gamma` of an interval |
| The dependency problem: each occurrence of a variable is independent, so the result can be much wider than the true range | `x^2 - 3*x + 2` on [1,2] gives `[-3,3]`; the true range is about `[-0.25,0]` |
| Named ranges apply everywhere, including to the output of other commands | after `setrange(p,1,2)`, `solve(p^2=4)` shows `[interval(1,2) = -2, ...]` |
| Not yet tried | `diff`, `integrate`, `limit`, lists, matrices, plotting |

**How it connects to Maxima**

Loading `intervalA-ops.lisp` changes the running Maxima in four places. It
does not edit Maxima's files.

| Lisp definition | What it does |
|---|---|
| `ia-plus`, hooked on Maxima's `mplus` | `+` and `-` of intervals |
| `ia-times`, hooked on Maxima's `mtimes` | `*` of intervals |
| `ia-expt`, hooked on Maxima's `mexpt` | whole-number powers of an interval (through `interval-expt`); `^(-1)` is the reciprocal, and since Maxima stores `a/b` as `a*b^(-1)`, this is also how `/` works |
| `ia-expt-2` (in `intervalA-maxima-2.lisp`), also on `mexpt`, replacing `ia-expt` as the hook | an interval or number raised to an interval, or to `%pi`/`%e` (the library's `interval-interval`); `sqrt` and other fractional number powers of an interval (`interval-interval-tight`, exact for perfect powers); `%e^X` is `exp`; whole-number powers still go to `ia-expt` |
| `ia-sin`, `ia-cos`, `ia-tan`, `ia-log`, `ia-abs`, hooked on `%sin`, `%cos`, `%tan`, `%log`, `mabs` | the function of a numeric interval; anything else is passed to Maxima's own simplifier |
| `$interval` | the typed `interval(a,b)` itself: checks numbers, and gives the empty interval for a reversed pair |
| `toplevel-macsyma-eval` | **redefines a Maxima internal** (from `src/macsys.lisp`): after each input is evaluated, named ranges are substituted by `$ival` |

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

## Floating-point handling

- Integer and ratio endpoints are computed exactly.
- Float results are widened outward by |x| × 2ε after the operation
  (a float zero by the smallest positive float).
- Bounds are not the tightest possible, which the standard asks of the
  basic operations.
- Bigfloat endpoints are computed exactly as rationals and rounded outward to
  bigfloats at `fpprec` on the way out.

**Known limitations**

- Containment is not guaranteed when one call mixes floats and ratios.
- Very large float results can overflow with an error.
- `interval(nil,nil)` is not yet handled politely.
- `sin`, `cos`, `tan`, `exp`, `log` and fractional powers are computed in double
  precision, so with bigfloat inputs their results are correct enclosures but
  good to only about 16 digits, whatever `fpprec` is.
- Dividing by a plain bigfloat or float, as in `interval(1,2)/3.0b0`: Maxima
  computes `3.0b0^(-1)` itself, rounded to nearest, before the interval code sees
  it, so the result can miss the true value. `interval(1,2)/interval(3.0b0,3.0b0)`
  is a correct enclosure.
- With `interval_empty_form: false`, an empty result cannot be used as input.
- In a typed product, each factor is treated as independent, so
  `interval(-3,2)*interval(-3,2)` is `interval(-6,9)`; `interval(-3,2)^2` is
  the tight `interval(0,9)`.
- `sqrt` and fractional powers of an interval below 0: a wholly negative base is
  the empty interval, and an interval that crosses 0 is clipped to start at 0.
  Odd roots of negative numbers (the cube root of -8) are not evaluated that way.
- `X^Y` with a base entirely below 0 is the empty interval, and a base that
  crosses 0 is clipped to start at 0 (the convention for real powers: IEEE 1788
  defines `pow` for a positive base, and `pown` for whole-number exponents).
- Maxima's `orthopoly` package uses `interval(c, r)` to mean center and
  radius. Don't use these operators with `orthopoly_returns_intervals` on.
- The float results of `sqrt`, `exp`, `log`, `sin`, `cos`, `tan` and fractional
  powers are moved outward by 4 units in the last place (8 for `tan`, 1 for
  `sqrt`). That margin is several times the error measured for the C math
  library on one machine (macOS, arm64); it is a safety factor, not a proof.
- `%pi` and `%e` are replaced only where they stand next to an interval as a
  plain term or factor, so `interval(1,2)+%pi-%pi` gives
  `interval(4.14...,5.14...) - %pi`, and `interval(1,2)*%pi/%pi` gives
  `interval(3.14...,6.28...)/%pi`. Both are true, but not simplified.
- With `interval_empty_form: emptyset`, the functions and `^` do not recognise
  `emptyset` as an interval (`sin(emptyset)` stays as typed); `+` and `*` do.
- An interval exponent gives float results, a little wider than the true
  range, wherever exp(Y × log X) is used, including infinite ends
  (`interval(2,3)^interval(1,inf)` is `interval(1.999999999999998, inf)`); the
  tests there check containment, not exact values. Roots and other fractional
  number powers (`sqrt(interval(4,9))` is `interval(2,3)`) stay exact through
  `interval-interval-tight`.

**Known errors**

Found in a review on 2026-12-17; not yet fixed. Fixed since: bigfloat ends in
`+` and `*` (bigfloats are now handled), and `{0}^negative` with a float zero
(now empty).

| Error | Example |
|---|---|
| A sum or product of three or more terms with an empty interval first gives a Lisp error | `interval(3,1)+interval(1,2)+interval(3,4)` |
| An interval with symbolic ends gives a Lisp error in `+` and `*` | `interval(a,b)+1`; `setrange(t,0,%pi)` then `t+1` |
| A float zero end with an infinite end gives a Lisp error in an even power (library only; the Maxima `^` avoids it for interval exponents) | `(interval-expt 0.0d0 'inf 2)` |
| A square can come back with a low end just below 0 | `(interval-expt 0.0d0 3.0d0 2)` gives `(-5.0d-324 9.000000000000002d0)` |
| Mixed ratio and float inputs can miss the true value | `(interval-add 1/3 1/3 -0.3333333333333333d0 -0.3333333333333333d0)` gives `(-5.0d-324 5.0d-324)`; the true sum is about 1.85e-17 |
| The hull of two empty intervals is `(nil nil)`, not `nil` | `(interval-hull nil nil nil nil)` |
| Functions made with `def-interval-op` have no docstring: the macro puts the string inside its `unless` | `(documentation 'interval-add 'function)` is `nil` |

## To do

### Next up, in priority order

1. [ ] Intervals as numbers that can stand in anywhere a number can, in this
   order: ~~whole-number powers (`X^3`, `X^(-2)`)~~ (done); ~~`interval^interval`~~
   (done, with double-precision bracketing and exact results for perfect
   powers); ~~enclosures for `%pi`, `%e`~~ (done); ~~`sqrt`, `abs`, `exp`, `log`~~
   (done); ~~`sin`, `cos`, `tan`~~ (done). Still to do: `asin`, `acos`, `atan`,
   the hyperbolic functions, and a review of the new `intervalsC.lisp` code
   (written by Claude; checked against mpmath, not yet read line by line).
   Possibly an ∩ (intersection) operator.
2. [ ] Overflow: very large float results (products, quotients, squares,
   reciprocals) should give `inf` or `minf`, not a Lisp error. The rounding
   functions already handle an infinite float; what is left is to mask SBCL's
   float traps in `def-interval-op` and `interval-sqr`.
3. [ ] `unsetrange`: a way to remove a named range (`kill(x)` does not).
4. [ ] Decide the syntax `x: interval(1,3)` for named intervals, so that
   `x - x` gives 0 there too.
5. [ ] Fail politely, not with a Lisp error, on `interval(nil,nil)`.
6. [ ] Small library additions: `inf`, `sup`, `mid`, `wid`, `contains`,
   `is-singleton`, `empty`, `entire`, and `interval-sum` for any number of
   intervals.
7. [ ] Bigfloat versions of `sqrt`, `exp`, `log`, `sin`, `cos`, `tan` and
   fractional powers, so that their results are good to `fpprec` digits.
8. [ ] Mixed floats and ratios in one call; two-piece division; complex
    intervals (an extra, not part of IEEE 1788).

### Done

- [x] `+`, `-` and `*` operators in Maxima
- [x] `/` and `^` for the exponents `-1` and `2`: `ia-expt` hooked on `mexpt`
- [x] Whole-number powers: `interval-expt` in the library, hooked into `ia-expt`.
  Checked against an independent exact-rational reference (computed in SymPy)
  for every pair of endpoints from `minf` to `inf` and exponents -3 to 4
- [x] Functions of intervals in Maxima: `sqrt`, `exp`, `log`, `abs`, `sin`, `cos`,
  `tan`, `%pi`, `%e` (`intervalA-maxima-2.lisp`, `intervalsC.lisp`). Float
  results are enclosures: moved outward by 4 units in the last place (8 for
  `tan`). Containment checked against mpmath at high precision, about 3000 random
  intervals per function, and 31 Maxima checks in `ops-tests.lisp`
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
  17 checks in `ops-tests.lisp`
- [x] Files load their partners from their own folder, so everything runs from any folder
- [x] Library operations return empty for reversed or impossible endpoints
- [x] Empty intervals in Maxima: a typed `interval(3,1)` or an empty result shows
  as `interval(empty)`. The switch `interval_empty_form` changes this to
  `emptyset` or `false`. (`false` is output only: it cannot be typed back in.
  `emptyset` is read as an operand only while that form is selected.)
- [x] `numsToInterval` constructor (used by `setrange` in Maxima)
- [x] Named intervals: `setrange`, with ranges applied after each input

### Longer term: IEEE 1788

- [ ] Constants and other constructors: empty, entire, textToInterval, setDec
- [ ] Validation and exceptions: invalid endpoints, NaI, warnings
- [ ] Negation, fused multiply-add
- [ ] Elementary functions: square root, powers, exponentials, logarithms,
      trigonometric and hyperbolic functions, rounding, absolute value, min, max
- [ ] Reverse operations, including two-output division
- [ ] Cancellative operations
- [ ] Numeric functions: inf, sup, mid, wid, rad, mag, mig
- [ ] Comparisons: isEmpty, isEntire, equal, subset, less, precedes,
      interior, strictLess, strictPrecedes, disjoint
- [ ] Decorations
- [ ] Recommended extras: overlap, rootn, expm1, logp1, hypot, rSqrt,
      isCommonInterval, isSingleton, isMember
- [ ] Exact sums and dot products
- [ ] Text and interchange formats
- [ ] Conformance documentation

The list of remaining items is based on a third-party summary of IEEE 1788
and has not been checked against the standard's text.

## Credits and license

By Stewart Breier, developed with guidance from Claude (an AI), which
suggested some of the code, wrote most of the tests, the external test runner
and much of the Maxima interface code.

MIT License; see `LICENSE`.

## Contributing

Contributions are welcome, including from beginners. The comparison
operations are open for contribution. See
[CONTRIBUTING.md](CONTRIBUTING.md) to get started.

