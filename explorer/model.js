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
  // Three rules for a weakness: 0 = published penalty, 1 = soft minimum, 2 = dependency map. Same steps as combine() in R/01_engine.R
  const HALF = .2, ARROW = [[0, 1], [0, 2], [0, 3], [1, 2], [1, 3], [2, 3], [1, 0], [2, 0], [3, 0], [2, 1], [3, 1], [3, 2]], SIX = '111111000000', need = {};     // arrows between the four groups, as a row of switches
  const relies = a => need[a] || (need[a] = SUBS.flatMap((g, b) => g.map(() => ARROW.flatMap((e, i) => a[i] === '1' && e[1] === b ? SUBS[e[0]] : []))));
  const softMin = (z, a, t) => { let m = Infinity, s = 0, n = 0; z.forEach(v => { if (ok(v) && v < m) m = v; }); z.forEach((v, j) => { if (ok(v)) { s += a[j] * Math.exp(-t * (v - m)); n += a[j]; } }); return n ? m - Math.log(s / n) / t : null; };
  function combine(z, k, rule = 0, arrows = SIX) {
    const nz = SUBS.map(g => g.filter(j => ok(z[j])).length), ng = nz.filter(n => n).length, a = z.map((v, j) => ok(v) ? 1 / ng / nz[Math.floor(j / 3)] : 0), lowest = l => l.reduce((b, j) => ok(z[j]) && (b < 0 || z[j] < z[b]) ? j : b, -1), all = z.map((_, j) => j);
    if (rule === 1 && k > 1e-9) { const t = k * Math.LN2 / HALF, m = z[lowest(all)], e = z.map((v, j) => ok(v) ? a[j] * Math.exp(-t * (v - m)) : 0), n = e.reduce((p, q) => p + q), pc = v => v === null ? null : 100 * v;
      return { h: z, sub: SUBS.map(g => pc(softMin(g.map(j => z[j]), g.map(j => a[j]), t))), dee: pc(softMin(z, a, t)), w: e.map(v => v / n), a, ref: null }; }
    const L = rule === 2 ? relies(arrows) : null, ref = L ? L.map((l, j) => { const r = lowest(l); return r < 0 ? j : r; }) : all.map(() => lowest(all)), w = a.slice(), h = z.map((v, j) => { if (!ok(v)) return null; const d = Math.max(0, v - z[ref[j]]); if (rule !== 1) { const g = a[j] * (1 - Math.exp(-k * d)); w[j] -= g; w[ref[j]] += g; } return v - loss(d, k); });
    const sub = SUBS.map(g => { const q = mean(g.map(j => h[j])); return q === null ? null : 100 * q; }); return { h, sub, dee: mean(sub), w, a, ref };
  }
  function country(x, tab, share, k, rule = 0, arrows = SIX) {
    const u = usual(x, tab), z = adjust(x, u, share), s = x.map((v, j) => ok(v) ? v - u[j] : null), q = combine(z, k, rule, arrows);
    let weak = -1, far = -1; z.forEach((v, j) => { if (!ok(v)) return; if (weak < 0 || v < z[weak]) weak = j; if (far < 0 || s[j] < s[far]) far = j; });
    // Dependency map: the pillar that takes the most weight from those that rely on it. free = no pillar is held back
    let free = false; if (rule === 2) { let m = 1 + 1e-9, b = -1; z.forEach((v, j) => { if (ok(v) && q.w[j] / q.a[j] > m) { m = q.w[j] / q.a[j]; b = j; } }); if (b < 0) free = true; else weak = b; }
    return { x, u, s, z, ...q, level: mean(x), weak, far, free };
  }
  function side(v, tab, a, b, share, k, on) {
    const cols = ACTOR[a].concat(ACTOR[b]), all = on ? adjust(v, usual(v, tab), share) : v; let z = cols.map(j => all[j]); if (on) z = penalise(z, k);
    return 100 * mean([mean(z.slice(0, 6)), mean(z.slice(6))]);
  }
  // Points of DEE gained if one pillar rises by `step`, table of usual scores unchanged
  function gains(x, tab, share, k, step, rule, arrows) {
    const base = country(x, tab, share, k, rule, arrows).dee;
    return x.map((v, j) => { if (!ok(v)) return null; const y = x.slice(); y[j] = Math.min(1, v + step); return country(y, tab, share, k, rule, arrows).dee - base; });
  }
  function run(D, rows, share, k, sides, rule, arrows) {                                   // sides: the option for DE and EE uses the published penalty
    return rows.map(i => { const c = country(D.x[i], D.tp, share, k, rule, arrows);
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
  return { ok, mean, usual, readOff, loss, combine, country, ARROW, SIX, gains, run, cor, cormat, offdiag, rank, sd };
})();
if (typeof module !== 'undefined') module.exports = Model;
