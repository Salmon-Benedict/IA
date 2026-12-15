# IA: interval arithmetic in Common Lisp, with a Maxima interface

The goal is to develop interval arithmetic (IA) following the IEEE 1788
guidelines. This is a partial implementation and does not claim conformance.
You may consider it an "On the road to. . .IEEE 1788."

## Files

- `intervals.lsp`: the library (developed with SBCL)
- `intervalA-maxima.lisp`: named functions for Maxima
- `intervalA-ops.lsp`: operator support (`+`, `-` and `*` work) and named intervals
- `IA-tests.lsp`: tests for the library
- `ops-tests.lsp`: tests for the Maxima operators (run inside Maxima)
- `itl-tests.lisp`: runs the external ITF1788 test cases

## Use

The files load each other from their own folder, so you can run these from
anywhere; give the path to the file if you are not in the project folder.

    sbcl --noinform --non-interactive --load IA-tests.lsp

In Maxima:

    load("./intervalA-maxima.lisp")$
    interval_sub([1,2], [1,2]);    /* [-1, 1] */

## Progress report

Progress has been made with the operators. The current step is to check the
references regarding operator handling. How does this approach compare with
others? What could be better? Is there a way around going through operator
Maxima functions?

**Core library**

- Addition, subtraction, multiplication, division, reciprocal and square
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
- No changes to Maxima's source files. Loading `intervalA-ops.lsp` does change
  how a running Maxima works; see "How it connects to Maxima" below.

**Testing**

- 146 passing checks for the library
- 559 cases from the [ITF1788 test suite](https://github.com/oheim/ITF1788)
  (bare `add`, `sub`, `mul`, `div`, `recip`, `sqr`, `intersection`,
  `convexHull`): all results contain the expected interval, 411 of them
  exactly. With a local copy of the suite:

      sbcl --script itl-tests.lisp /path/to/ITF1788/

- 66 checks for the Maxima operators and named intervals, shown as command,
  output and expected output. Run from this folder:

      maxima --very-quiet --batch-string='load("ops-tests.lsp")$'


**Operator support**

- `+`, `-` and `*` work on intervals, numbers and symbols:

      load("./intervalA-ops.lsp")$
      interval(1,2) + interval(3,4);    /* interval(4,6) */
      interval(1,2) + a;                /* a + interval(1,2) */
      interval(5,7) - interval(1,2);    /* interval(3,6) */
      interval(-2,1) * interval(3,4);   /* interval(-8,4) */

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
  restarting Maxima. `x*x` is not handled until `^` is.
- Not yet working: `/`, `^`, and possibly ∩ (intersection)

**How it connects to Maxima**

Loading `intervalA-ops.lsp` changes the running Maxima in three places. It
does not edit Maxima's files.

| Lisp definition | What it does |
|---|---|
| `ia-plus`, hooked on Maxima's `mplus` | `+` and `-` of intervals |
| `ia-times`, hooked on Maxima's `mtimes` | `*` of intervals |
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
- Loading the file changes how Maxima simplifies `+` and `*` for that session.

## Floating-point handling

- Integer and ratio endpoints are computed exactly.
- Float results are widened outward by |x| × 2ε after the operation
  (a float zero by the smallest positive float).
- Bounds are not the tightest possible, which the standard asks of the
  basic operations.

**Known limitations**

- Containment is not guaranteed when one call mixes floats and ratios.
- Very large float results can overflow with an error.
- Maxima bigfloats are not yet handled.
- `interval(nil,nil)` and bigfloat endpoints are not yet handled politely.
- With `interval_empty_form: false`, an empty result cannot be used as input.
- In products, each factor is treated as independent, so `X*X` can be wider
  than the true square.
- Maxima's `orthopoly` package uses `interval(c, r)` to mean center and
  radius. Don't use these operators with `orthopoly_returns_intervals` on.

## To do

### Next up, in priority order

1. [ ] Overflow: very large float results (products, quotients, squares,
   reciprocals) should give `inf` or `minf`, not a Lisp error.
2. [ ] `/` and `^` operators in Maxima, so that `X*X` can be as tight as the true
   square. The division cases are in Table 1 of Marco Antoniotti's
   "Interval Arithmetic". Possibly an ∩ (intersection) operator.
3. [ ] `unsetrange`: a way to remove a named range (`kill(x)` does not).
4. [ ] Decide the syntax `x: interval(1,3)` for named intervals, so that
   `x - x` gives 0 there too.
5. [ ] Fail politely, not with a Lisp error, on `interval(nil,nil)` and on
   bigfloat endpoints.
6. [ ] Small library additions: `inf`, `sup`, `mid`, `wid`, `contains`,
   `is-singleton`, `empty`, `entire`, and `interval-sum` for any number of
   intervals.
7. [ ] Bigfloat endpoints (needs directed rounding on Maxima bigfloats).
8. [ ] Mixed floats and ratios in one call; two-piece division; complex
    intervals (an extra, not part of IEEE 1788).

### Done

- [x] `+`, `-` and `*` operators in Maxima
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
