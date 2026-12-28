// The index, recalculated in the browser. Same steps and names as R/01_engine.R.
const Model = (() => {
  const ok = v => v !== null && v !== undefined && !Number.isNaN(v);
  const mean = a => { let s = 0, n = 0; for (const v of a) if (ok(v)) { s += v; n++; } return n ? s / n : null; };
  const ACTOR = { inf: [0, 2, 4, 18, 20, 22], user: [6, 8, 10, 12, 14, 16], inst: [1, 3, 5, 7, 9, 11], agent: [13, 15, 17, 19, 21, 23] };
  const SUBS = [[0, 1, 2], [3, 4, 5], [6, 7, 8], [9, 10, 11]];
  // Read a value from one column of the table of usual scores, on the straight line between two rows
  function readOff(l, x, y) { let i = 0; while (i < x.length - 2 && l >= x[i + 1]) i++; return y[i] + (l - x[i]) * (y[i + 1] - y[i]) / (x[i + 1] - x[i]); }
  // Usual score of each item, given the country's average on its other items
  function usual(x, tab) {
    let s = 0, n = 0; for (const v of x) if (ok(v)) { s += v; n++; }
    return x.map((v, j) => ok(v) ? readOff((s - v) / (n - 1), tab.x[j], tab.y[j]) : null);
  }
  // Level-adjusted item = the country's level + distance from the usual score (share 1); as published (share 0)
  function adjust(x, u, share) { const g = mean(x); return x.map((v, j) => ok(v) ? v + share * (g - u[j]) : null); }
  // Points lost grow with the distance to the weakest item. k = 1 is the published penalty.
  const loss = (d, k) => k < 1e-9 ? 0 : d - (1 - Math.exp(-k * d)) / k;
  function penalise(z, k) { const m = Math.min(...z.filter(ok)); return z.map(v => ok(v) ? v - loss(v - m, k) : null); }
  function country(x, tab, share, k) {
    const u = usual(x, tab), z = adjust(x, u, share), h = penalise(z, k), s = x.map((v, j) => ok(v) ? v - u[j] : null);
    const sub = SUBS.map(g => { const q = mean(g.map(j => h[j])); return q === null ? null : 100 * q; });
    let weak = -1, far = -1; z.forEach((v, j) => { if (!ok(v)) return; if (weak < 0 || v < z[weak]) weak = j; if (far < 0 || s[j] < s[far]) far = j; });
    return { x, u, s, z, h, sub, level: mean(x), dee: mean(sub), weak, far };
  }
  function side(v, tab, a, b, share, k, on) {
    const cols = ACTOR[a].concat(ACTOR[b]), all = on ? adjust(v, usual(v, tab), share) : v; let z = cols.map(j => all[j]); if (on) z = penalise(z, k);
    return 100 * mean([mean(z.slice(0, 6)), mean(z.slice(6))]);
  }
  // Points of DEE gained if one pillar rises by `step`, table of usual scores unchanged
  function gains(x, tab, share, k, step) {
    const base = country(x, tab, share, k).dee;
    return x.map((v, j) => { if (!ok(v)) return null; const y = x.slice(); y[j] = Math.min(1, v + step); return country(y, tab, share, k).dee - base; });
  }
  function run(D, rows, share, k, sides) {
    return rows.map(i => { const c = country(D.x[i], D.tp, share, k);
      c.de = side(D.v[i], D.tv, 'inf', 'user', share, k, sides); c.ee = side(D.v[i], D.tv, 'inst', 'agent', share, k, sides);
      c.metric = [c.dee, c.de, c.ee].concat(c.sub); return c; });
  }
  function cor(a, b) {
    let n = 0, sa = 0, sb = 0, saa = 0, sbb = 0, sab = 0;
    for (let i = 0; i < a.length; i++) if (ok(a[i]) && ok(b[i])) { n++; sa += a[i]; sb += b[i]; saa += a[i] * a[i]; sbb += b[i] * b[i]; sab += a[i] * b[i]; }
    return (sab - sa * sb / n) / Math.sqrt((saa - sa * sa / n) * (sbb - sb * sb / n));
  }
  const cormat = cols => cols.map(a => cols.map(b => cor(a, b)));
  const offdiag = R => { let s = 0, n = 0; R.forEach((r, i) => r.forEach((v, j) => { if (j < i) { s += v; n++; } })); return s / n; };
  function rank(a) { const o = a.map((v, i) => [v, i]).sort((p, q) => q[0] - p[0]), r = Array(a.length);
    for (let i = 0; i < o.length;) { let j = i; while (j < o.length && o[j][0] === o[i][0]) j++; for (let t = i; t < j; t++) r[o[t][1]] = (i + j + 1) / 2; i = j; } return r; }
  const sd = a => { const m = mean(a), z = a.filter(ok); return Math.sqrt(z.reduce((s, v) => s + (v - m) ** 2, 0) / (z.length - 1)); };
  return { ok, mean, usual, readOff, loss, country, gains, run, cor, cormat, offdiag, rank, sd };
})();
if (typeof module !== 'undefined') module.exports = Model;
