# Welcome

Thanks for your interest. Contributions of any size are welcome: code, tests,
bug reports, documentation, and questions. Beginners are welcome too.

## The goal

Interval arithmetic in Common Lisp, following the IEEE 1788 guidelines, with a
Maxima interface.

## Open for contribution: comparisons

One set of work is open at the moment:

`isEmpty`, `isEntire`, `equal`, `subset`, `less`, `precedes`, `interior`,
`strictLess`, `strictPrecedes`, `disjoint`

- Follow the library's style: names like `interval-subset`, taking endpoints
  `(a b c d)`, with `inf` and `minf` for unbounded ends.
- An empty interval is currently returned as `nil`. To pass one in, use
  `nil nil` for its two endpoints.
- The file `libieeep1788_bool.itl` in the
  [ITF1788 test suite](https://github.com/oheim/ITF1788) has test cases.
  Check that file's license header before copying from it.

One function with its tests makes a fine pull request. Bug reports on the rest
of the library are welcome too. Please hold other new features for now.

## Before you start

Please open an issue saying which functions you're taking, so that two people
don't work on the same thing. This is a small project, so replies may take a
few days.

## Running the tests

You need SBCL; the Maxima parts also need Maxima.

    sbcl --noinform --non-interactive --load IA-tests.lisp

Every line should say `ok`.

If you change the Maxima operators, also run `ops-tests.lisp` from inside
Maxima (the command is in the README).

## Sending a change

1. Fork the repository and make a branch.
2. Make your change, and add a `check` to `IA-tests.lisp` that covers it.
3. Run the tests.
4. Open a pull request saying what changed and why.

## Guidelines

- **Containment comes first:** a result must contain every true value.
- If you used an AI tool, say so in the pull request. Please understand and
  test what you submit.
- Don't copy code from projects whose license is incompatible with MIT
  (such as GPL code).
- Be kind and patient with each other.

Contributions are licensed under the MIT License, like the rest of the project.
