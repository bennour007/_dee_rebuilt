// Checks the browser calculation against the R results: node explorer/test.js
const fs = require('fs'), M = require('./model.js'), D = JSON.parse(fs.readFileSync(__dirname + '/data.json')), R = JSON.parse(fs.readFileSync(__dirname + '/reference.json'));
const at = y => D.year.map((v, i) => v === y ? i : -1).filter(i => i >= 0), order = ['DEE', 'DE', 'EE', 'DTI', 'DUC', 'DMSP', 'DTE'];
const set = { none: [0, 0, false], published: [0, 1, false], proposed: [1, 1, false], stronger: [1, 2, false], halfway: [.5, 1, false], pub_sides: [0, 1, true], prop_sides: [1, 1, true] };
let worst = 0; for (const [n, a] of Object.entries(set)) { const z = M.run(D, at(2024), ...a), gap = Math.max(...R[n].flatMap((r, i) => order.map((m, q) => Math.abs(r[m] - z[i].metric[q])))); if (!(gap >= 0)) throw Error('missing value in ' + n); console.log(n.padEnd(10), gap.toExponential(1)); worst = Math.max(worst, gap); }
// The two other rules: index, sub-indices and weights
const RULES = { soft: [1, 1, 1], soft_strong: [.5, 2.5, 1], map: [1, 1, 2], map_strong: [.5, 2.5, 2], map_changed: [1, 1, 2, '101111001000'], pfb_weights: [1, 1, 0] };
for (const [n, a] of Object.entries(RULES)) { const z = M.run(D, at(2024), a[0], a[1], false, a[2], a[3]), gap = Math.max(...R[n].flatMap((r, i) => [r.DEE - z[i].dee, r.DTI - z[i].sub[0], r.DUC - z[i].sub[1], r.DMSP - z[i].sub[2], r.DTE - z[i].sub[3], ...z[i].w.map((w, j) => 100 * (w - r['w' + (j + 1)]))].map(Math.abs))); if (!(gap >= 0)) throw Error('missing value in ' + n); console.log(n.padEnd(12), gap.toExponential(1)); worst = Math.max(worst, gap); }
for (let y = 2017; y < 2025; y++) { const z = M.run(D, at(y), 1, 1, true), p = M.run(D, at(y), 0, 1, false); if (z.length !== 173 || z.some(c => c.metric.some(v => !Number.isFinite(v)))) throw Error('bad year ' + y);
  if (z.some(c => c.weak !== c.far)) throw Error('lowest adjusted pillar is not the furthest below usual'); at(y).forEach((r, i) => { worst = Math.max(worst, Math.abs(p[i].dee - D.workbook[r])); }); }
if (worst > 2e-3) throw Error('Browser and R disagree: ' + worst); console.log('OK, all years, largest difference', worst.toExponential(1));
