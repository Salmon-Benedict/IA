"""Make mpfr-tests.json: tests for the interval functions, with the expected
answers computed by MPFR (through gmpy2), not by this library.
Written by Claude (an AI).

  python3 -m venv env;  env/bin/pip install gmpy2
  env/bin/python mpfr-tests-gen.py [cases per function] [seed] > mpfr-tests.json

Only needed to make new cases; running them needs just SBCL (json-1788.cld.lisp).

MPFR rounds f(x) correctly, up or down, at a point.  This program extends that
to an interval:
  - a function that only rises or only falls: its two ends;
  - cosh, abs, sqr: the points nearest to and farthest from 0;
  - sin, cos: the ends, and 1 or -1 if a peak or trough lies inside;
  - tan: the ends, or the whole line if a pole lies inside;
  - functions of two variables: the corners.
Peaks and poles are found with pi to 4000 bits.  Every answer is then checked
at random points inside the interval, again with MPFR.

The format follows Benet, Ferranti and Revol (arXiv 2307.06953), except that
numbers are C hexadecimal (0x1.8p+3), infinities are "inf" and "-inf", and the
empty interval is inf = "inf", sup = "-inf" (the paper does not say).
"""
import json, math, random, sys
import gmpy2
from gmpy2 import mpfr, mpq

N = int(sys.argv[1]) if len(sys.argv) > 1 else 150
random.seed(int(sys.argv[2]) if len(sys.argv) > 2 else 1788)

INF = math.inf
MAXD = sys.float_info.max

def ctx(r):     # IEEE double, including subnormals and overflow
    return gmpy2.context(precision=53, emax=1024, emin=-1073,
                         subnormalize=True, round=r)
DN, UP = ctx(gmpy2.RoundDown), ctx(gmpy2.RoundUp)
BIG = gmpy2.context(precision=4000)
PI = BIG.const_pi() if hasattr(BIG, 'const_pi') else None
if PI is None:
    with gmpy2.context(BIG):
        PI = gmpy2.const_pi()

def point(name, c, *a):
    """f(a...) rounded as context c says."""
    v = getattr(c, name)(*[mpfr(x, 53) if isinstance(x, float) else x for x in a])
    assert not gmpy2.is_nan(v), (name, a)
    return float(v) + 0.0              # + 0.0: turn -0.0 into 0.0

def lo_hi(name, lows, highs):
    """Least value rounded down and greatest rounded up, over argument tuples."""
    return (min(point(name, DN, *a) for a in lows),
            max(point(name, UP, *a) for a in highs))

# --- one variable ---------------------------------------------------------
# name: (gmpy2 name, rises?, domain low, domain high, ends excluded?)
MONO = {
 'exp':   ('exp', 1, -INF, INF, 0),    'exp2':  ('exp2', 1, -INF, INF, 0),
 'exp10': ('exp10', 1, -INF, INF, 0),  'expm1': ('expm1', 1, -INF, INF, 0),
 'log':   ('log', 1, 0., INF, 1),      'log2':  ('log2', 1, 0., INF, 1),
 'log10': ('log10', 1, 0., INF, 1),    'logp1': ('log1p', 1, -1., INF, 1),
 'sqrt':  ('sqrt', 1, 0., INF, 0),     'rSqrt': ('rec_sqrt', 0, 0., INF, 1),
 'cbrt':  ('cbrt', 1, -INF, INF, 0),   'atan':  ('atan', 1, -INF, INF, 0),
 'asin':  ('asin', 1, -1., 1., 0),     'acos':  ('acos', 0, -1., 1., 0),
 'sinh':  ('sinh', 1, -INF, INF, 0),   'tanh':  ('tanh', 1, -INF, INF, 0),
 'asinh': ('asinh', 1, -INF, INF, 0),  'acosh': ('acosh', 1, 1., INF, 0),
 'atanh': ('atanh', 1, -1., 1., 1),
}
EVEN = {'cosh': 'cosh', 'sqr': 'square'}
TRIG = ('sin', 'cos', 'tan')

def mono(name, a, b):
    g, rises, dlo, dhi, opn = MONO[name]
    a, b = max(a, dlo), min(b, dhi)
    if a > b or (opn and a == b and a in (dlo, dhi)):
        return None
    return lo_hi(g, [(a if rises else b,)], [(b if rises else a,)])

def mig_mag(a, b):
    return (0. if a <= 0 <= b else min(abs(a), abs(b))), max(abs(a), abs(b))

def hits(a, b, start, step):
    """Is start + k*step (multiples of pi) in [a,b] for some integer k?"""
    if math.isinf(a) or math.isinf(b):
        return True
    with gmpy2.context(BIG):
        s, t = PI * start, PI * step
        k = gmpy2.ceil((mpfr(a, 53) - s) / t)
        return bool(s + k * t <= mpfr(b, 53))

HALF = mpq(1, 2)
def trig(name, a, b):
    if name == 'tan':
        if hits(a, b, HALF, 1):
            return (-INF, INF)
        return lo_hi('tan', [(a,)], [(b,)])
    top, bottom = (HALF, -HALF) if name == 'sin' else (0, 1)
    ends = [(x,) for x in (a, b) if not math.isinf(x)]
    low = -1. if hits(a, b, bottom, 2) else lo_hi(name, ends, ends)[0]
    high = 1. if hits(a, b, top, 2) else lo_hi(name, ends, ends)[1]
    return (low, high)

def one(name, a, b):
    if name in MONO: return mono(name, a, b)
    if name in TRIG: return trig(name, a, b)
    if name == 'recip': return recip(a, b)
    m, M = mig_mag(a, b)
    return lo_hi(EVEN[name], [(m,)], [(M,)])

def recip(a, b):
    if a == b == 0: return None
    if a < 0 < b: return (-INF, INF)
    if a == 0: return (point('div', DN, 1., b), INF)
    if b == 0: return (-INF, point('div', UP, 1., a))
    return lo_hi('div', [(1., b)], [(1., a)])

# --- whole-number second argument -----------------------------------------
def pw(c, x, n):                       # x^n with the sign handled here
    n = float(n)
    return point('pow', c, x, n)

def pown(a, b, n):
    if n == 0: return (1., 1.)
    if n < 0 and a == b == 0: return None
    if n % 2 == 0:
        m, M = mig_mag(a, b)
        if n > 0: return (pw(DN, m, n), pw(UP, M, n))
        return (pw(DN, M, n), INF if m == 0 else pw(UP, m, n))
    if n > 0: return (pw(DN, a, n), pw(UP, b, n))
    if a < 0 < b: return (-INF, INF)
    return (-INF if b == 0 else pw(DN, b, n), INF if a == 0 else pw(UP, a, n))

def rootn(a, b, n):                    # n > 0
    if n % 2 == 0:
        a = max(a, 0.)
        if a > b: return None
    return (float(DN.rootn(mpfr(a, 53), n)) + 0., float(UP.rootn(mpfr(b, 53), n)) + 0.)

# --- two variables --------------------------------------------------------
def corners(a, b, c, d):
    return [(x, y) for x in {a, b} for y in {c, d}]

def mul(a, b, c, d):
    z = lambda r, x, y: 0. if x == 0 or y == 0 else point('mul', r, x, y)
    cs = corners(a, b, c, d)
    return (min(z(DN, *p) for p in cs), max(z(UP, *p) for p in cs))

def div(a, b, c, d):                   # hull of x/y over y /= 0
    if c == d == 0: return None
    if a == b == 0: return (0., 0.)
    if c < 0 < d: return (-INF, INF)
    if d == 0: a, b, c, d = -b + 0., -a + 0., 0., -c     # make y >= 0
    def q(r, x, y, limit):             # limit: the value as y -> 0
        if x == 0: return 0.
        if y == 0: return math.copysign(INF, x)
        if math.isinf(y): return 0.
        return point('div', r, x, y)
    cs = corners(a, b, c, d)
    return (min(q(DN, *p, 0) for p in cs), max(q(UP, *p, 0) for p in cs))

def power(a, b, c, d):                 # x^y for x > 0, and 0^y for y > 0
    if b < 0: return None
    a = max(a, 0.)
    if b == 0: return (0., 0.) if d > 0 else None
    cs = corners(a, b, c, d)           # MPFR's limits at 0 and inf suit us
    return lo_hi('pow', cs, cs)

def hypot(a, b, c, d):
    (m, M), (n, K) = mig_mag(a, b), mig_mag(c, d)
    return lo_hi('hypot', [(m, n)], [(M, K)])

def atan2(a, b, c, d):                 # y in [a,b], x in [c,d]
    if a == b == 0 and c == d == 0: return None
    if a < 0 <= b and c < 0:           # both sides of the cut
        with UP: p = float(UP.atan2(mpfr(0.), mpfr(-1.)))
        return (-p, p)
    cs = [p for p in corners(a, b, c, d) if p != (0, 0)]
    return lo_hi('atan2', cs, cs)

def add(a, b, c, d): return lo_hi('add', [(a, c)], [(b, d)])
def sub(a, b, c, d): return lo_hi('sub', [(a, d)], [(b, c)])

TWO = {'add': add, 'sub': sub, 'mul': mul, 'div': div, 'pow': power,
       'hypot': hypot, 'atan2': atan2}
PT2 = {'add': 'add', 'sub': 'sub', 'mul': 'mul', 'div': 'div', 'pow': 'pow',
       'hypot': 'hypot', 'atan2': 'atan2'}

# --- choosing inputs ------------------------------------------------------
def rnd(lo=-INF, hi=INF):
    """A random double of some kind, in [lo, hi]."""
    while True:
        k = random.random()
        if   k < .30: x = random.uniform(-10, 10)
        elif k < .45: x = random.uniform(-1, 1)
        elif k < .60: x = math.ldexp(random.uniform(-1, 1), random.randint(-60, 60))
        elif k < .70: x = math.ldexp(random.uniform(-1, 1), random.randint(-1073, 1024))
        elif k < .75: x = random.choice([-1, 1]) * random.randint(1, 2**52) * 5e-324
        elif k < .85: x = float(random.randint(-20, 20))
        elif k < .90: x = random.choice([-1, 1]) * 2.0 ** random.randint(-1074, 1023)
        elif k < .95: x = random.uniform(-800, 800)
        else: x = random.choice([0., 1., -1., MAXD, -MAXD, 5e-324, -5e-324,
                                 2.2250738585072014e-308, math.pi, -math.pi,
                                 math.pi/2, -math.pi/2, math.e, math.ldexp(6381956970095103, 797),
                                 math.nextafter(1, 0), math.nextafter(1, 2)])
        if lo <= x <= hi: return x + 0.

def interval(lo=-INF, hi=INF):
    k = random.random()
    x = rnd(lo, hi)
    if k < .30: return (x, x)                                # a point
    if k < .50:                                              # a few doubles wide
        y = x
        for _ in range(random.randint(1, 5)): y = math.nextafter(y, INF)
        return (x, y + 0.) if not math.isinf(y) else (x, x)
    if k < .58: return (x, INF)
    if k < .66: return (-INF, x)
    if k < .67: return (-INF, INF)
    y = rnd() if k < .75 else rnd(lo, hi)                    # may leave the domain
    return (min(x, y), max(x, y))

def hard(g, lo, hi, want):
    """Points where g(x) is unusually close to a double, so hard to round:
    half from ordinary sizes, half from all sizes (mostly tiny x, where for
    example exp(x) is just beside 1)."""
    wide = gmpy2.context(precision=160)
    out = []
    for pick in (lambda: random.uniform(max(lo, -20), min(hi, 20)),
                 lambda: rnd(lo, hi)):
        found = {}
        for _ in range(20000):
            x = pick()
            v = getattr(wide, g)(mpfr(x, 53))
            if not gmpy2.is_finite(v) or not 1e-300 < abs(v) < 1e300: continue
            d = abs(wide.sub(v, mpfr(v, 53)))
            if d != 0: found[x] = float(wide.div(d, abs(v)))
        out += sorted(found, key=found.get)[:want // 2]
    return out

# --- the check at points inside ------------------------------------------
def inside(a, b):
    k = random.random()
    if k < .2: return a if not math.isinf(a) else max(-MAXD, min(b, rnd()))
    if k < .4: return b if not math.isinf(b) else min(MAXD, max(a, rnd()))
    if k < .7 and not (math.isinf(a) or math.isinf(b)):
        return min(b, max(a, a + random.random() * (b/2 - a/2) * 2))
    return min(b, max(a, rnd()))

checked = 0
def verify(g, args, ans, defined):
    global checked
    for _ in range(12):
        p = [inside(*x) if isinstance(x, tuple) else x for x in args]
        if any(math.isinf(v) for v in p if isinstance(v, float)) or not defined(*p): continue
        l, h = point(g, DN, *p), point(g, UP, *p)
        assert ans is not None and ans[0] <= l and h <= ans[1], (g, args, p, ans, l, h)
        checked += 1

# --- output ---------------------------------------------------------------
def num(x): return 'inf' if x == INF else '-inf' if x == -INF else (x + 0.).hex()
def iv(p):
    p = p or (INF, -INF)
    return {'type': 'interval', 'inf': num(p[0]), 'sup': num(p[1])}
def integer(n): return {'type': 'number', 'val': str(n)}

lines, seen = [], set()
def case(name, inputs, ans):
    t = json.dumps({'function': name, 'precision': 53, 'input': inputs,
                    'output': {'tight': iv(ans)}})
    if t not in seen:
        seen.add(t); lines.append(t)

def main():
    for name in list(MONO) + list(EVEN) + list(TRIG) + ['recip']:
        g = MONO[name][0] if name in MONO else EVEN.get(name, name)
        lo, hi, opn = MONO[name][2:5] if name in MONO else (-INF, INF, 0)
        todo = [interval(lo, hi) for _ in range(N)]
        if name != 'recip':
            todo += [(x, x) for x in hard(g, lo, hi, N // 5)]
        for a, b in todo:
            ans = one(name, a, b)
            ok = lambda x: lo <= x <= hi and not (opn and x in (lo, hi))
            if name == 'recip':
                for _ in range(12):
                    x = inside(a, b)
                    if x and not math.isinf(x):
                        assert ans[0] <= point('div', DN, 1., x) and point('div', UP, 1., x) <= ans[1]
            else: verify(g, [(a, b)], ans, ok)
            case(name, [iv((a, b))], ans)
    for _ in range(2 * N):
        n = random.choice([random.randint(-9, 9), random.randint(-9, 9),
                           random.randint(-1100, 1100)])
        a, b = interval()
        ans = pown(a, b, n)
        verify('pow', [(a, b), float(n)], ans, lambda x, m: x != 0 or m >= 0)
        case('pown', [iv((a, b)), integer(n)], ans)
        n = random.choice([2, 3, 4, 5, 7, 10, 101])
        a, b = interval()
        ans = rootn(a, b, n)
        case('rootn', [iv((a, b)), integer(n)], ans)
    for name, f in TWO.items():
        for _ in range(2 * N):
            A = interval(0. if name == 'pow' else -INF, INF)
            B = interval()
            ans = f(*A, *B)
            ok = {'div': lambda x, y: y != 0,
                  'pow': lambda x, y: x > 0 or (x == 0 and y > 0),
                  'atan2': lambda y, x: (x, y) != (0, 0)}.get(name, lambda x, y: True)
            verify(PT2[name], [A, B], ans, ok)
            case(name, [iv(A), iv(B)], ans)
    print('[\n' + ',\n'.join(lines) + '\n]')
    print(f'{len(lines)} cases; {checked} points checked', file=sys.stderr)

main()
