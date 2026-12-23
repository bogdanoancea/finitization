# Checks that g_n(n-1|theta)=0 has one root in the parameter space.
# Run mfps_root_dump.R first (writes exprs.csv), then this script with Python + mpmath.
import csv, mpmath as mp
mp.mp.dps = 400
def f_of(expr, var):
    import re
    from fractions import Fraction
    # the printed coefficients are rounded doubles (e.g. 0.16666666666666665741);
    # replace each by the simple rational it rounds, so the expression is exact
    def rat(m):
        fr = Fraction(m.group(0)).limit_denominator(10**9)
        return f"mp.mpf({fr.numerator})/mp.mpf({fr.denominator})"
    e = re.sub(r'\d+\.\d+(?:[eE][-+]?\d+)?', rat, expr).replace('^', '**')
    code = compile(e, 'e', 'eval')
    return lambda t: eval(code, {'log': mp.log, 'mp': mp, var: t})
def h_log(n, th):   # closed form: (n+1)(l - S_n) + (-r)^n/n
    r = th/(1-th); l = mp.log(1-th)
    S = mp.fsum((-r)**m/m for m in range(1, n+1))
    return (n+1)*(l - S) + (-r)**n/n
rows = list(csv.DictReader(open('exprs.csv')))
worst = 0
for row in rows:
    fam, n = row['fam'], int(row['n'])
    var = {'pois':'theta','log':'theta','binom':'p','negbinom':'q'}[fam]
    f = f_of(row['expr'], var)
    hi = mp.mpf(50) if fam == 'pois' else 1 - mp.mpf(10)**-15
    # grid: geometric near 0, uniform in the middle, geometric near the upper end
    pts = sorted(set([mp.mpf(10)**(-k/4) for k in range(1, 61)] +
                     [hi*i/4000 for i in range(1, 4000)] +
                     ([1 - mp.mpf(10)**(-k/4) for k in range(1, 61)] if fam != 'pois' else [])))
    pts = [p for p in pts if 0 < p < hi]
    vals = [f(p) for p in pts]
    roots = []
    for a, b, fa, fb in zip(pts, pts[1:], vals, vals[1:]):
        if fa == 0: roots.append(a)
        elif fa*fb < 0:
            roots.append(mp.findroot(f, (a, b), solver='bisect' if False else 'anderson'))
    # closed form
    par = row['par']
    cf = {'pois': lambda: mp.mpf(1),
          'binom': lambda: 1/(mp.mpf(par) - n + 1),
          'negbinom': lambda: 1/(mp.mpf(par) + n),
          'log': lambda: mp.findroot(lambda t: h_log(n, t), mp.mpf(row['mfps']))}[fam]()
    pk = mp.mpf(row['mfps'])
    # extra check: the log closed form agrees with the package expression up to a nonzero factor
    if fam == 'log':
        for t in [mp.mpf('0.05'), mp.mpf('0.3'), mp.mpf('0.8')]:
            ratio = f(t) / (h_log(n, t)*(-1)**(n-1)/mp.log(1-t))
            assert abs(ratio - 1) < mp.mpf(10)**-45, (n, t, ratio)
    d1 = abs(roots[0] - cf) if roots else None
    worst = max(worst, abs(pk - cf))
    print(f"{fam:9s} n={n:2d} par={par:>3s}  #roots={len(roots)}  root={mp.nstr(roots[0],15) if roots else '-':>18s}  "
          f"|root-closed|={mp.nstr(d1,3) if d1 is not None else '-':>8s}  |pkg-closed|={mp.nstr(abs(pk-cf),3)}")
print("max |package MFPS - closed form| =", mp.nstr(worst, 3))
