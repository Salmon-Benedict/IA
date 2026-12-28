#!/usr/bin/env python3
"""Compare intervalsC.cld.lisp with mpmath.iv on random double intervals.

For each case the best possible answer is the exact result (400 bits, or the
endpoints for tan, which mpmath.iv over-widens) rounded outward to doubles.
Each library's ends are counted as tightest, wider (by how many ulps), or
too narrow (wrong).  Needs SBCL and mpmath.  Run from this folder:

    python3 compare-mpmath.cld.py          # 2000 cases per operation
    python3 compare-mpmath.cld.py 200      # quicker

Exits with status 1 if any of this library's results is too narrow.
"""
import collections, math, os, pickle, random, subprocess, sys, tempfile
from fractions import Fraction
from mpmath import iv, mp

mp.prec = 400
HERE = os.path.dirname(os.path.abspath(__file__))
OPS = ['add', 'sub', 'mult', 'div', 'sqr', 'sqrt', 'exp', 'log', 'sin', 'cos', 'tan']
LISP_NAMES = {'mult': 'multiply'}   # interval-mult was renamed interval-multiply


def make_cases(n):
    random.seed(1788)
    def logrand(lo, hi):
        return random.choice([-1, 1]) * 10 ** random.uniform(lo, hi)
    def pair(gen):
        a, b = gen(), gen()
        return (min(a, b), max(a, b))
    def narrow(x, w):
        return (x, x + abs(w))
    cases = []
    for op in OPS:
        for i in range(n):
            kind = i % 3
            if op in ('add', 'sub', 'mult'):
                g = lambda: logrand(-15, 15)
                cases.append((op, pair(g), pair(g)))
            elif op == 'div':          # denominators that do not contain 0
                s = random.choice([-1, 1])
                cases.append((op, pair(lambda: logrand(-15, 15)),
                              pair(lambda: s * 10 ** random.uniform(-10, 10))))
            elif op in ('sqrt', 'log'):
                cases.append((op, pair(lambda: 10 ** random.uniform(-20, 20)), None))
            elif op == 'exp':
                x = (pair(lambda: random.uniform(-700, 700)) if kind == 0 else
                     narrow(random.uniform(-50, 50), 10 ** random.uniform(-12, 0)))
                cases.append((op, x, None))
            elif op in ('sin', 'cos', 'tan'):
                if kind == 0:
                    x = pair(lambda: random.uniform(-10, 10))
                elif kind == 1:
                    x = narrow(random.uniform(-1e3, 1e3), 10 ** random.uniform(-12, 0))
                else:
                    big = 1e6 if op == 'tan' else 1e15
                    x = narrow(random.uniform(-big, big), 10 ** random.uniform(-3, 1))
                cases.append((op, x, None))
            else:  # sqr
                cases.append((op, pair(lambda: logrand(-15, 15)), None))
    return cases


LISP_RUNNER = r'''
(load (merge-pathnames "../Claude-code/ia.cld.lisp" "@DIR@"))
(defun d (r) (coerce r 'double-float))
(defun out (x) (cond ((null x) "nil") ((symbolp x) (string-downcase (symbol-name x)))
                     (t (format nil "~a" (rational x)))))
(with-open-file (in "@IN@")
  (with-open-file (o "@OUT@" :direction :output :if-exists :supersede)
    (loop for c = (read in nil) while c do
      (let* ((f (intern (string-upcase (concatenate 'string "interval-" (first c)))))
             (res (handler-case (apply f (mapcar #'d (rest c))) (error () :err))))
        (if (eq res :err) (format o "err err~%")
            (format o "~a ~a~%" (out (first res)) (out (second res))))))))
'''


def run_ours(cases, tmp):
    def r(x):
        f = Fraction(x)
        return f"{f.numerator}/{f.denominator}"
    cfile, ofile, lfile = (os.path.join(tmp, n) for n in ('cases.lisp', 'ours.txt', 'run.lisp'))
    with open(cfile, 'w') as fh:
        for op, a, b in cases:
            args = [r(a[0]), r(a[1])] + ([r(b[0]), r(b[1])] if b else [])
            name = LISP_NAMES.get(op, op)          # the Lisp function is interval-<name>
            fh.write(f'("{name}" {" ".join(args)})\n')
    with open(lfile, 'w') as fh:
        fh.write(LISP_RUNNER.replace('@DIR@', HERE + '/').replace('@IN@', cfile).replace('@OUT@', ofile))
    subprocess.run(['sbcl', '--noinform', '--non-interactive', '--load', lfile],
                   check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    return [line.split() for line in open(ofile)]


def exact(raw):
    """An mpf (or raw mpf tuple) as an exact Fraction, or +-inf."""
    x = mp.mpf(raw)
    if mp.isinf(x):
        return math.inf if x > 0 else -math.inf
    m, e = x.man_exp
    q = Fraction(m) * Fraction(2) ** e
    return -abs(q) if x < 0 else abs(q)


def down(q):
    if math.isinf(q):
        return q
    f = float(q)
    return math.nextafter(f, -math.inf) if Fraction(f) > q else f


def up(q):
    if math.isinf(q):
        return q
    f = float(q)
    return math.nextafter(f, math.inf) if Fraction(f) < q else f


def mpmath_iv(op, a, b, prec):
    iv.prec = prec
    x = iv.mpf(list(a))
    y = iv.mpf(list(b)) if b else None
    return {'add': lambda: x + y, 'sub': lambda: x - y, 'mult': lambda: x * y,
            'div': lambda: x / y, 'sqr': lambda: x ** 2, 'sqrt': lambda: iv.sqrt(x),
            'exp': lambda: iv.exp(x), 'log': lambda: iv.log(x), 'sin': lambda: iv.sin(x),
            'cos': lambda: iv.cos(x), 'tan': lambda: iv.tan(x)}[op]()


def reference(op, a, b):
    """Exact bounds of the true range, as Fractions (or +-inf)."""
    if op == 'tan':                       # increasing between poles
        x0, x1 = mp.mpf(a[0]), mp.mpf(a[1])
        if mp.floor((x0 - mp.pi / 2) / mp.pi) != mp.floor((x1 - mp.pi / 2) / mp.pi):
            return -math.inf, math.inf
        return exact(mp.tan(x0)), exact(mp.tan(x1))
    lo, hi = mpmath_iv(op, a, b, 400)._mpi_
    return exact(lo), exact(hi)


def ulps(a, b, cap=1000):
    if math.isinf(a) or math.isinf(b):
        return cap
    n = 0
    while a < b and n < cap:
        a = math.nextafter(a, math.inf)
        n += 1
    return n


def end(s):
    return {'inf': math.inf, 'minf': -math.inf}[s] if s in ('inf', 'minf') else float(Fraction(s))


def main():
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 2000
    cases = make_cases(n)
    with tempfile.TemporaryDirectory() as tmp:
        ours = run_ours(cases, tmp)
    stats = collections.defaultdict(collections.Counter)
    bad = []
    for (op, a, b), o in zip(cases, ours):
        rlo, rhi = reference(op, a, b)
        best = (down(rlo), up(rhi))
        m = mpmath_iv(op, a, b, 53)._mpi_
        results = {'mpmath': (float(exact(m[0])), float(exact(m[1])))}
        if o[0] == 'err':
            stats[('ours', op)]['error'] += 1
            bad.append((op, a, b, 'error'))
            continue
        results['ours'] = (end(o[0]), end(o[1]))
        for who, (lo, hi) in results.items():
            c = stats[(who, op)]
            for v, ideal, low_end in ((lo, best[0], True), (hi, best[1], False)):
                if v == ideal:
                    c['tight'] += 1
                elif (v < ideal) == low_end:
                    c['wider'] += 1
                    c['ulps'] += ulps(*((v, ideal) if low_end else (ideal, v)))
                else:
                    c['narrow'] += 1
                    if who == 'ours':
                        bad.append((op, a, b, 'lo' if low_end else 'hi', v, ideal))
    print(f"{len(cases)} cases ({n} per operation); ends counted separately.")
    print(f"{'op':5} | {'ours: tightest / wider / too narrow':38} | mpmath.iv (53 bits)")
    for op in OPS:
        def show(who):
            c = stats[(who, op)]
            total = c['tight'] + c['wider'] + c['narrow']
            avg = f" (avg {c['ulps'] / c['wider']:.1f} ulp)" if c['wider'] else ""
            err = f", {c['error']} errors" if c['error'] else ""
            return f"{100 * c['tight'] / max(total, 1):6.2f}% / {c['wider']}{avg} / {c['narrow']}{err}"
        print(f"{op:5} | {show('ours'):38} | {show('mpmath')}")
    print("wider than 1000 ulp is counted as 1000.")
    if bad:
        print(f"\n{len(bad)} results from this library are too narrow or errors; first 10:")
        for x in bad[:10]:
            print(" ", x)
        sys.exit(1)
    print("\nNo result from this library is too narrow.")


if __name__ == '__main__':
    main()
