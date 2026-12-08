// Prove It: A course-long game about building a validity argument.
// Plain JS, no libraries. Progress is saved only in this browser (localStorage).
// The 1,200 pilot students and their answers are simulated from a fixed seed,
// so every player works with the same data. All statistics are computed live.
(() => {
  const host = document.getElementById('validity-quest');
  const NODE = typeof module !== 'undefined';
  if (!host && !NODE) return;

  // ===================================================================
  // 1. The screener and its simulated pilot data
  // ===================================================================
  let seed = 2027;
  const rnd = () => { seed |= 0; seed = (seed + 0x6D2B79F5) | 0; let t = Math.imul(seed ^ (seed >>> 15), 1 | seed); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  const norm = () => Math.sqrt(-2 * Math.log(1 - rnd())) * Math.cos(2 * Math.PI * rnd());

  const SCALE = ['Never', 'Rarely', 'Sometimes', 'Often', 'Almost always'];
  const AREAS = ['Worry', 'Body signs', 'Avoidance', 'Calm and coping'];
  // [text, area, reverse-keyed?, a, mean threshold shift]
  const ITEMS = [
    ['I worry about things at school.', 0, false, 1.9, 0.0],
    ['I worry about tests.', 0, false, 1.6, -0.4],
    ['I worry about exams.', 0, false, 1.6, -0.35],
    ['I worry that something bad will happen.', 0, false, 1.7, 0.4],
    ['I can’t stop thinking about my worries.', 0, false, 2.0, 0.5],
    ['My heart beats fast for no reason.', 1, false, 1.4, 0.9],
    ['I get stomach aches when I’m nervous.', 1, false, 1.3, 0.3],
    ['I feel shaky or tense.', 1, false, 1.6, 0.7],
    ['I have trouble falling asleep because of worries.', 1, false, 1.5, 0.4],
    ['I get headaches at school.', 1, false, 0.9, 0.5],
    ['I avoid speaking up in class.', 2, false, 1.2, 0.1],
    ['I stay home to avoid things that scare me.', 2, false, 1.5, 1.2],
    ['I avoid places with a lot of people.', 2, false, 1.3, 0.8],
    ['I like my math class.', 2, false, 0.12, 0.0],
    ['I skip activities because I feel nervous.', 2, false, 1.6, 0.9],
    ['I feel calm at school.', 3, true, 1.4, 0.0],
    ['I can calm myself down when I’m upset.', 3, true, 1.2, 0.2],
    ['I feel relaxed at school.', 3, true, 1.5, 0.0],
    ['I have someone I can talk to when I’m worried.', 3, true, 0.9, 0.6],
    ['I feel good about myself.', 3, true, 1.1, 0.1],
  ];
  const J = ITEMS.length, N = 1200, K = 5;
  // The scoring file the team sent: Q18 should be reversed but wasn't.
  const SENT_REVERSE = ITEMS.map((it, j) => it[2] && j !== 17);

  const theta = [], R = [];
  for (let i = 0; i < N; i++) {
    const t = norm(); theta.push(t);
    const row = new Int8Array(J);
    for (let j = 0; j < J; j++) {
      const [, , rev, a, shift] = ITEMS[j];
      let eta = rev ? -t : t;
      if (j === 13) eta = norm();
      // graded response model with thresholds around the shift
      // Q12 (stay home): "Often" sits in a very narrow band, so students rarely choose it.
      const b = (j === 11 ? [-1.6, -0.5, 0.45, 0.6] : [-1.6, -0.5, 0.5, 1.5]).map((x) => x + shift);
      const u = rnd();
      let k = 0;
      for (let c = 0; c < 4; c++) if (u < 1 / (1 + Math.exp(-a * (eta - b[c])))) k = c + 1;
      // Q3 (exams) is a near-copy of Q2 (tests): most students answer both the same way.
      if (j === 2 && rnd() < 0.7) k = row[1];
      row[j] = k;
    }
    R.push(row);
  }

  // ===================================================================
  // 2. Statistics
  // ===================================================================
  // keyRev: which items are reverse-scored; kept: which items count.
  function score(keyRev, kept) {
    const idx = []; for (let j = 0; j < J; j++) if (kept[j]) idx.push(j);
    const X = idx.map((j) => { const c = new Float64Array(N); for (let i = 0; i < N; i++) c[i] = keyRev[j] ? 4 - R[i][j] : R[i][j]; return c; });
    const tot = new Float64Array(N);
    X.forEach((c) => { for (let i = 0; i < N; i++) tot[i] += c[i]; });
    return { idx, X, tot };
  }
  const meanOf = (a) => { let s = 0; for (let i = 0; i < a.length; i++) s += a[i]; return s / a.length; };
  const varOf = (a) => { const m = meanOf(a); let s = 0; for (let i = 0; i < a.length; i++) s += (a[i] - m) ** 2; return s / (a.length - 1); };
  const corr = (x, y) => { const mx = meanOf(x), my = meanOf(y); let a = 0, b = 0, c = 0; for (let i = 0; i < x.length; i++) { const dx = x[i] - mx, dy = y[i] - my; a += dx * dy; b += dx * dx; c += dy * dy; } return a / Math.sqrt(b * c); };

  function stats(keyRev, kept) {
    const { idx, X, tot } = score(keyRev, kept);
    const k = idx.length, varX = varOf(tot), sd = Math.sqrt(varX);
    let sumv = 0;
    const items = idx.map((j, q) => {
      const c = X[q], v = varOf(c); sumv += v;
      const rest = new Float64Array(N); for (let i = 0; i < N; i++) rest[i] = tot[i] - c[i];
      return { j, mean: meanOf(c), sd: Math.sqrt(v), r: corr(c, rest) };
    });
    const alpha = (k / (k - 1)) * (1 - sumv / varX);
    return { k, mean: meanOf(tot), sd, alpha, sem: sd * Math.sqrt(1 - alpha), items, tot, idx, X };
  }
  const alphaWithout = (keyRev, kept, j) => { const kk = kept.slice(); kk[j] = false; return stats(keyRev, kk).alpha; };
  const itemCorr = (keyRev, a, b) => { const k = Array(J).fill(false); k[a] = k[b] = true; const s = score(keyRev, k); return corr(s.X[0], s.X[1]); };
  const sbPredict = (alpha, n) => (n * alpha) / (1 + (n - 1) * alpha);

  // ===================================================================
  // 2b. IRT in the browser: Marginal maximum likelihood (EM, 21 nodes)
  // ===================================================================
  const QN = 21, QX = [], QW = [];
  for (let q = 0; q < QN; q++) { const x = -4 + (8 * q) / (QN - 1); QX.push(x); QW.push(Math.exp(-x * x / 2)); }
  { const ws = QW.reduce((a, b) => a + b, 0); for (let q = 0; q < QN; q++) QW[q] /= ws; }
  const logis = (z) => 1 / (1 + Math.exp(-z));
  // Category probabilities for one item at theta. GRM: {a, b[4]}. GPCM/PCM: {a, d[4]}.
  function catProbs(model, p, t) {
    const out = new Array(K);
    if (model === 'grm') {
      let prev = 1;
      for (let k = 0; k < K - 1; k++) { const c = logis(p.a * (t - p.b[k])); out[k] = Math.max(prev - c, 1e-12); prev = c; }
      out[K - 1] = Math.max(prev, 1e-12);
    } else {
      let s = 0, m = 0; const z = [0];
      for (let k = 0; k < K - 1; k++) { s += p.a * (t - p.d[k]); z.push(s); if (s > m) m = s; }
      let tot = 0; for (let k = 0; k < K; k++) { out[k] = Math.exp(z[k] - m); tot += out[k]; }
      for (let k = 0; k < K; k++) out[k] = Math.max(out[k] / tot, 1e-12);
    }
    return out;
  }
  const expScore = (model, p, t) => catProbs(model, p, t).reduce((a, pk, k) => a + k * pk, 0);
  function itemInfo(model, p, t) {
    const h = 1e-4, p0 = catProbs(model, p, t), p1 = catProbs(model, p, t + h), p2 = catProbs(model, p, t - h);
    let s = 0; for (let k = 0; k < K; k++) { const d = (p1[k] - p2[k]) / (2 * h); s += (d * d) / p0[k]; }
    return s;
  }
  // parameters <-> unconstrained vector
  const toVec = (model, p) => (model === 'grm' ? [p.a, p.b[0], Math.log(p.b[1] - p.b[0]), Math.log(p.b[2] - p.b[1]), Math.log(p.b[3] - p.b[2])] : model === 'gpcm' ? [p.a, ...p.d] : [...p.d]);
  const fromVec = (model, v, aShared) => {
    if (model === 'grm') { const b = [v[1]]; for (let k = 2; k < 5; k++) b.push(b[k - 2] + Math.exp(v[k])); return { a: v[0], b }; }
    return model === 'gpcm' ? { a: v[0], d: v.slice(1) } : { a: aShared, d: v.slice() };
  };
  // Newton steps with numerical derivatives on f (to maximize)
  function newton(f, v0, steps) {
    let v = v0.slice(), fv = f(v); const n = v.length, h = 1e-3;
    for (let it = 0; it < steps; it++) {
      const g = [], H = [];
      for (let i = 0; i < n; i++) { const a = v.slice(), b = v.slice(); a[i] += h; b[i] -= h; g.push((f(a) - f(b)) / (2 * h)); }
      for (let i = 0; i < n; i++) { H.push([]); for (let j = 0; j < n; j++) {
        if (j < i) { H[i].push(H[j][i]); continue; }
        const pp = v.slice(), pm = v.slice(), mp = v.slice(), mm = v.slice();
        pp[i] += h; pp[j] += h; pm[i] += h; pm[j] -= h; mp[i] -= h; mp[j] += h; mm[i] -= h; mm[j] -= h;
        H[i].push((f(pp) - f(pm) - f(mp) + f(mm)) / (4 * h * h)); } }
      // solve (-H) s = g by Gaussian elimination; fall back to gradient if needed
      const A = H.map((r, i) => [...r.map((x) => -x), g[i]]);
      let ok = true;
      for (let c = 0; c < n && ok; c++) {
        let piv = c; for (let r = c + 1; r < n; r++) if (Math.abs(A[r][c]) > Math.abs(A[piv][c])) piv = r;
        if (Math.abs(A[piv][c]) < 1e-10) { ok = false; break; }
        [A[c], A[piv]] = [A[piv], A[c]];
        for (let r = 0; r < n; r++) if (r !== c) { const m = A[r][c] / A[c][c]; for (let k = c; k <= n; k++) A[r][k] -= m * A[c][k]; }
      }
      let s = ok ? A.map((r, i) => r[n] / r[i]) : g.map((x) => 0.1 * x);
      if (s.reduce((a, x, i) => a + x * g[i], 0) <= 0) s = g.map((x) => 0.1 * x);
      let step = 1, nv, fn;
      for (let t = 0; t < 12; t++) { nv = v.map((x, i) => x + step * s[i]); fn = f(nv); if (fn >= fv) break; step /= 2; }
      if (!(fn >= fv)) break;
      const gain = fn - fv; v = nv; fv = fn; if (gain < 1e-7) break;
    }
    return v;
  }
  // Responses keyed for scoring: 0..4, higher = more anxiety.
  const keyed = (keyRev, j, i) => (keyRev[j] ? 4 - R[i][j] : R[i][j]);
  // Fit 'grm', 'gpcm' or 'pcm' to the kept items.
  function fitIRT(model, keyRev, kept, maxIt = 150) {
    const idx = []; for (let j = 0; j < J; j++) if (kept[j]) idx.push(j);
    const n = idx.length, X = idx.map((j) => { const c = new Int8Array(N); for (let i = 0; i < N; i++) c[i] = keyed(keyRev, j, i); return c; });
    let aS = 1;
    const pars = X.map((c) => {
      const cnt = [0, 0, 0, 0, 0]; for (let i = 0; i < N; i++) cnt[c[i]]++;
      const b = []; let above = N;
      for (let k = 1; k < K; k++) { above -= cnt[k - 1]; const pr = Math.min(Math.max(above / N, 0.01), 0.99); b.push(-Math.log(pr / (1 - pr)) / 1.2); }
      for (let k = 1; k < 4; k++) if (b[k] <= b[k - 1] + 0.05) b[k] = b[k - 1] + 0.05;
      return model === 'grm' ? { a: 1.2, b } : { a: 1, d: b.slice() };
    });
    const logP = (jj) => QX.map((t) => catProbs(model, pars[jj], t).map(Math.log));
    let ll = -Infinity, it = 0;
    const post = new Float64Array(QN), lq = new Float64Array(QN);
    for (; it < maxIt; it++) {
      const LP = pars.map((_, jj) => logP(jj));
      const NQ = pars.map(() => Array.from({ length: QN }, () => new Float64Array(K)));
      let tot = 0;
      for (let i = 0; i < N; i++) {
        let mx = -Infinity;
        for (let q = 0; q < QN; q++) { let s = Math.log(QW[q]); for (let jj = 0; jj < n; jj++) s += LP[jj][q][X[jj][i]]; lq[q] = s; if (s > mx) mx = s; }
        let z = 0; for (let q = 0; q < QN; q++) { post[q] = Math.exp(lq[q] - mx); z += post[q]; }
        tot += mx + Math.log(z);
        for (let q = 0; q < QN; q++) { const w = post[q] / z; if (w < 1e-10) continue; for (let jj = 0; jj < n; jj++) NQ[jj][q][X[jj][i]] += w; }
      }
      const f = (jj, p) => { let s = 0; for (let q = 0; q < QN; q++) { const pr = catProbs(model, p, QX[q]); for (let k = 0; k < K; k++) if (NQ[jj][q][k] > 0) s += NQ[jj][q][k] * Math.log(pr[k]); } return s; };
      for (let jj = 0; jj < n; jj++) {
        const v = newton((v) => f(jj, fromVec(model, v, aS)), toVec(model, pars[jj]), 3);
        pars[jj] = fromVec(model, v, aS);
      }
      if (model === 'pcm') {
        const g = (a) => pars.reduce((s, p, jj) => s + f(jj, { a: a[0], d: p.d }), 0);
        aS = newton(g, [aS], 3)[0]; pars.forEach((p) => { p.a = aS; });
      }
      if (Math.abs(tot - ll) < 1e-3) { ll = tot; break; }
      ll = tot;
    }
    const npar = model === 'pcm' ? 4 * n + 1 : 5 * n;
    return { model, idx, pars, ll, npar, aic: -2 * ll + 2 * npar, bic: -2 * ll + npar * Math.log(N), it, X };
  }
  // EAP scores and posterior SDs
  function eap(fit) {
    const { model, pars, X } = fit, n = pars.length;
    const LP = pars.map((p) => QX.map((t) => catProbs(model, p, t).map(Math.log)));
    const th = new Float64Array(N), se = new Float64Array(N), lq = new Float64Array(QN);
    for (let i = 0; i < N; i++) {
      let mx = -Infinity; for (let q = 0; q < QN; q++) { let s = Math.log(QW[q]); for (let jj = 0; jj < n; jj++) s += LP[jj][q][X[jj][i]]; lq[q] = s; if (s > mx) mx = s; }
      let z = 0, m1 = 0, m2 = 0; for (let q = 0; q < QN; q++) { const w = Math.exp(lq[q] - mx); z += w; m1 += w * QX[q]; m2 += w * QX[q] * QX[q]; }
      th[i] = m1 / z; se[i] = Math.sqrt(Math.max(m2 / z - th[i] * th[i], 0));
    }
    return { th, se };
  }
  // Yen's Q3: Correlations of residuals after the model
  function q3(fit) {
    const { th } = eap(fit), { model, pars, X } = fit, n = pars.length;
    const res = pars.map((p, jj) => { const r = new Float64Array(N); for (let i = 0; i < N; i++) r[i] = X[jj][i] - expScore(model, p, th[i]); return r; });
    const out = []; for (let a = 0; a < n; a++) for (let b = a + 1; b < n; b++) out.push([fit.idx[a], fit.idx[b], corr(res[a], res[b])]);
    return out.sort((x, y) => y[2] - x[2]);
  }
  // Eigenvalues of the inter-item correlation matrix (Jacobi rotations)
  function eigen(keyRev, kept) {
    const { X } = score(keyRev, kept), n = X.length;
    const A = X.map((x) => X.map((y) => corr(x, y)));
    for (let sweep = 0; sweep < 60; sweep++) {
      let off = 0; for (let p = 0; p < n; p++) for (let q = p + 1; q < n; q++) off += A[p][q] ** 2;
      if (off < 1e-12) break;
      for (let p = 0; p < n; p++) for (let q = p + 1; q < n; q++) {
        if (Math.abs(A[p][q]) < 1e-14) continue;
        const th = (A[q][q] - A[p][p]) / (2 * A[p][q]), t = Math.sign(th || 1) / (Math.abs(th) + Math.sqrt(th * th + 1)), c = 1 / Math.sqrt(t * t + 1), s = t * c;
        for (let k = 0; k < n; k++) { const akp = A[k][p], akq = A[k][q]; A[k][p] = c * akp - s * akq; A[k][q] = s * akp + c * akq; }
        for (let k = 0; k < n; k++) { const apk = A[p][k], aqk = A[q][k]; A[p][k] = c * apk - s * aqk; A[q][k] = s * apk + c * aqk; }
      }
    }
    return A.map((r, i) => r[i]).sort((a, b) => b - a);
  }
  const testInfo = (fit, t) => fit.pars.reduce((s, p) => s + itemInfo(fit.model, p, t), 0);
  const tcc = (fit, t) => fit.pars.reduce((s, p) => s + expScore(fit.model, p, t), 0);
  const thetaAt = (fit, raw) => { let lo = -4, hi = 4; for (let k = 0; k < 50; k++) { const m = (lo + hi) / 2; if (tcc(fit, m) < raw) lo = m; else hi = m; } return (lo + hi) / 2; };

  if (NODE) { module.exports = { stats, alphaWithout, itemCorr, sbPredict, SENT_REVERSE, ITEMS, R, J, N, fitIRT, eap, q3, eigen, testInfo, tcc, thetaAt, catProbs, itemInfo }; return; }

  // ===================================================================
  // 3. People, places and saved progress
  // ===================================================================
  const IMG = (f) => '../assets/vq/' + f;
  const PEOPLE = {
    rahman: { name: 'Dr. Nadia Rahman', role: 'Lead psychometrician, your mentor', img: 'rahman.jpg' },
    harper: { name: 'Daniel Harper', role: 'School psychologist, Hillcrest Junior High', img: 'harper.jpg' },
    kowalski: { name: 'Diane Kowalski', role: 'Superintendent, Northbridge School Division', img: 'kowalski.jpg' },
  };
  const SCENES = {
    office: { img: 'scene-office.jpg', place: 'Prairie Centre for Educational Measurement' },
    boardroom: { img: 'scene-boardroom.jpg', place: 'Northbridge School Division, board office' },
    counselling: { img: 'scene-counselling.jpg', place: 'Hillcrest Junior High, counselling office' },
    lab: { img: 'scene-lab.jpg', place: 'Prairie Centre, analysis room' },
    library: { img: 'scene-library.jpg', place: 'Hillcrest Junior High, library study room' },
  };
  const INFERENCES = [
    { id: 'scoring', name: 'Scoring', claim: 'Responses are scored as intended' },
    { id: 'generalization', name: 'Generalization', claim: 'Scores hold across items, forms and occasions' },
    { id: 'extrapolation', name: 'Extrapolation', claim: 'Scores reflect anxiety outside the test' },
    { id: 'decision', name: 'Decision', claim: 'Referrals help the students who are flagged' },
  ];
  const CUT = 48; // the team's provisional referral cut on the 0-80 total

  const KEY = 'edpy507-validity-quest-v1';
  const blank = () => ({ name: '', levels: {}, choices: {}, cards: [], screen: { rev: SENT_REVERSE.slice(), kept: Array(J).fill(true) } });
  let S = blank();
  try { const s = JSON.parse(localStorage.getItem(KEY)); if (s && s.levels) S = Object.assign(blank(), s); } catch (e) { /* no storage */ }
  const save = () => { try { localStorage.setItem(KEY, JSON.stringify(S)); } catch (e) { /* no storage */ } };

  const esc = (t) => String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;');
  const you = () => (S.name ? esc(S.name) : 'there');
  const f2 = (x) => x.toFixed(2);
  const L = 'ABCDE';

  // ===================================================================
  // 4. Content: Levels 1 to 7. Levels 8 to 10 and the hearing come later.
  // ===================================================================
  const tf = (q, ans, why) => ({ q, opts: ['True', 'False'], ans: ans ? 0 : 1, why });
  const LEVELS = [
    {
      n: 1, title: 'The brief', lecture: 1, scene: 'boardroom',
      intro: [
        ['kowalski', 'Thank you for coming in. Our counsellors are seeing more anxious students than they can handle. I want a screener that finds anxious students in Grades 7 to 9 early, so we can help them before things get worse.'],
        ['rahman', 'We can build that, Superintendent. But before we write a single item, we need to agree on what the scores will mean and how they will be used. That is the first claim in any validity argument.'],
        ['rahman', () => `${you()}, this one is yours. Start with the basics, then help us write the claim.`],
      ],
      know: [
        { q: 'Screener items are answered Never (0), Rarely (1), Sometimes (2), Often (3) or Almost always (4). What level of measurement are the item responses?', opts: ['Nominal', 'Ordinal', 'Interval', 'Ratio'], ans: 1, why: 'The categories are ordered, but nothing tells us the step from Never to Rarely equals the step from Often to Almost always. Summed scores are usually treated as interval, which is an assumption we should state.' },
        { q: 'Which statement best describes a construct such as anxiety?', opts: ['A behaviour we can observe directly', 'An unobservable attribute we infer from observable responses', 'The total score on the screener', 'The format of the items'], ans: 1, why: 'Anxiety cannot be seen directly. We infer it from responses to items, which is why every score needs an argument for what it means.' },
        { q: 'Each student’s total will be compared with a fixed cut score to decide on a follow-up. This interpretation is:', opts: ['Norm-referenced', 'Criterion-referenced', 'Ipsative', 'Diagnostic'], ans: 1, why: 'The score is compared with a standard (the cut), not with other students. Where to put that cut is a standard-setting question for Level 10.' },
        { q: 'Which of these is a source of measurement error rather than part of the construct?', opts: ['How much a student actually worries', 'A student rushing because the bell is about to ring', 'The definition of anxiety the team agreed on', 'The number of items on the screener'], ans: 1, why: 'Rushing changes the observed score without changing the student’s anxiety. Classical test theory calls that error.' },
      ],
      analyze: [
        { type: 'classify', prompt: 'The pilot file will hold these variables. Choose the level of measurement for each one.', levels: ['Nominal', 'Ordinal', 'Interval', 'Ratio'],
          rows: [['Student ID number', 0], ['Answer to “I worry about tests” (Never to Almost always)', 1], ['School the student attends', 0], ['Classroom temperature in °C during the screener', 2], ['Time taken to finish the screener, in seconds', 3]],
          why: 'IDs and schools are labels (nominal). Rating categories are ordered (ordinal). Celsius has equal steps but no true zero (interval). Time has a true zero, so 60 seconds is twice 30 (ratio).' },
        { type: 'pick', prompt: 'Daniel Harper drafted some items. Which one is <strong>construct-irrelevant</strong> for an anxiety screener?', opts: ['I worry that something bad will happen.', 'I get stomach aches when I’m nervous.', 'I like my math class.', 'I avoid places with a lot of people.'], ans: 2,
          why: 'Liking math is about attitude toward a subject, not anxiety. An item like this adds construct-irrelevant variance. Keep an eye on it: It made it into the pilot.' },
      ],
      judge: [
        { who: 'rahman', prompt: 'Write the claim. Which statement should head our validity argument?', key: 'claim',
          choices: [
            { label: 'Scores show how much anxiety a student reports, and a high score prompts a follow-up conversation with a school psychologist.', pts: 2, react: ['rahman', 'Exactly. It names the interpretation (self-reported anxiety) and the use (a follow-up, not a label). Every level from now on tests this claim.'], why: 'A good claim states both what the scores mean and how they will be used. Kane calls this the interpretation and use argument.' },
            { label: 'The screener diagnoses anxiety disorders in Grades 7 to 9.', pts: 0, react: ['rahman', 'Careful. Diagnosis needs a clinician, an interview and more than 20 items. A screener only says who should be looked at more closely.'], why: 'Screening is not diagnosis. Claiming more than the evidence can support is the most common validity mistake.' },
            { label: 'Scores measure how anxious each student is.', pts: 1, react: ['rahman', 'Close, but it says nothing about how scores will be used, and they measure what students report, not anxiety itself.'], why: 'A claim needs a use as well as an interpretation, because validity is about both.' },
            { label: 'Scores rank schools by how anxious their students are.', pts: 0, react: ['kowalski', 'I’d love that chart. But it isn’t why we’re doing this.'], why: 'School rankings are a different use that needs its own evidence, and they could stigmatize schools. It is not the purpose agreed with the district.' },
          ] },
        { who: 'kowalski', prompt: 'Can we print each student’s score on their report card, so parents see it?', key: 'reportcard',
          choices: [
            { label: 'No. Results go to the school psychologist, who talks with the student and informs the parents.', pts: 2, react: ['kowalski', 'That makes sense. A number on a report card would look like a grade, or a diagnosis.'], why: 'The intended use is a follow-up conversation. A score on a report card invites uses nobody has evidence for, and harms students (the consequences of testing).' },
            { label: 'Yes. Families have a right to see results.', pts: 0, react: ['rahman', 'They do have a right to know, but a bare number on a report card is a different use, with consequences we haven’t studied.'], why: 'Transparency is good, but the way results are shared is part of the use, and it needs evidence too.' },
            { label: 'No one except the research team should see the scores.', pts: 1, react: ['rahman', 'That protects privacy, but then nobody can act on the scores, and the screener has no purpose.'], why: 'A use that never happens can’t help students. Scores should reach the people who make the follow-up.' },
          ] },
      ],
      transfer: [
        { q: 'A nursing college gives graduates a licensure exam. What is its intended use?', opts: ['To rank graduates for scholarships', 'To decide who can practise safely as a nurse', 'To diagnose gaps in the college’s teaching', 'To predict salary'], ans: 1, why: 'Licensure protects the public, so the claim is about minimum competence for safe practice. A different use would need different evidence.' },
        { q: 'A teacher gives a 10-item quiz to decide which students need fractions retaught tomorrow. Compared with the screener, the stakes are:', opts: ['Higher, so it needs more evidence', 'Lower: A wrong decision is easy to fix tomorrow', 'The same, because all tests need the same evidence', 'Impossible to judge'], ans: 1, why: 'The amount of validity evidence needed grows with the stakes of the decision. A quick reteaching decision is easy to reverse.' },
        { q: 'A company wants to use a personality inventory built for career counselling to choose whom to hire. What should you tell them?', opts: ['It is a valid test, so it can be used for anything', 'Validity belongs to interpretations and uses, so hiring needs its own evidence', 'Personality can’t be measured', 'Only the reliability matters for hiring'], ans: 1, why: 'Validity is not a property of a test. Evidence that supports counselling uses does not automatically support hiring decisions.' },
      ],
      cards: () => {
        const c = S.choices.claim;
        return [{ inf: 'claim', source: 'Interpretation and use', text: c === 0 ? 'A clear claim: Self-reported anxiety, used to prompt a follow-up' : 'The claim is overstated or unclear', strong: c === 0 }];
      },
    },
    {
      n: 2, title: 'Signal and noise', lecture: 2, scene: 'office',
      intro: [
        ['rahman', 'The pilot data are in: 1,200 students from 14 schools answered all 20 items. Higher totals mean more reported anxiety, from 0 to 80.'],
        ['rahman', 'Before we look at single items, let’s ask how consistent the totals are. The district will act on these numbers, so we need to know how much noise is in them.'],
      ],
      know: [
        { q: 'In classical test theory, X = T + E. The error E is assumed to be:', opts: ['Correlated with the true score', 'Random, with a mean of zero, and uncorrelated with the true score', 'Always positive', 'The same for every student'], ans: 1, why: 'Random error averages out over many testings and is unrelated to the true score. Those assumptions are what let us estimate reliability.' },
        { q: 'Reliability is the proportion of observed-score variance that is:', opts: ['Error variance', 'True-score variance', 'Item variance', 'Explained by the cut score'], ans: 1, why: 'Reliability = var(T) / var(X). A reliability of .85 means 85% of the differences between students’ scores reflect true differences.' },
        { q: 'Which change is most likely to raise coefficient alpha?', opts: ['Adding items like the existing ones', 'Adding items about a different topic', 'Giving the screener only to very anxious students', 'Removing the best items'], ans: 0, why: 'Alpha rises with more items that measure the same thing. A group with less spread (only very anxious students) lowers it.' },
        tf('The standard error of measurement (SEM) tells us roughly how far a student’s observed score may fall from their true score.', true, 'SEM = SD × √(1 − reliability). About 95% of observed scores fall within 1.96 SEM of the true score.'),
      ],
      analyze: [
        { type: 'numeric', key: 'sem', prompt: () => { const s = stats(S.screenL2.rev, S.screenL2.kept); return `With the scoring file the team sent, the 20-item total has SD = <strong>${f2(s.sd)}</strong> and alpha = <strong>${f2(s.alpha)}</strong>. Compute the SEM.`; },
          answer: () => { const s = stats(S.screenL2.rev, S.screenL2.kept); return s.sd * Math.sqrt(1 - s.alpha); }, tol: 0.08, hint: 'SEM = SD × √(1 − alpha). Take the square root first, then multiply.', why: (v) => `SEM = ${f2(v)} points on a 0 to 80 scale.` },
        { type: 'numeric', key: 'band', prompt: () => { const s = stats(S.screenL2.rev, S.screenL2.kept); return `Ava scored <strong>${CUT - 3}</strong>, three points below the provisional referral cut of ${CUT}. What is the <strong>upper end</strong> of her 95% band (score + 1.96 × SEM)? Use SEM = ${f2(s.sem)}.`; },
          answer: () => { const s = stats(S.screenL2.rev, S.screenL2.kept); return CUT - 3 + 1.96 * s.sem; }, tol: 0.15, hint: 'Multiply the SEM by 1.96, then add it to 45.', why: (v) => `The band runs up to ${v.toFixed(1)}, well past the cut of ${CUT}. Ava’s true score could easily be above the cut, so her result should not be read as a clear “no”.` },
        { type: 'numeric', key: 'sb', prompt: () => { const s = stats(S.screenL2.rev, S.screenL2.kept); return `The superintendent asks what a 10-item half would give. Use Spearman–Brown with alpha = ${f2(s.alpha)} and n = 0.5: alpha<sub>new</sub> = n × alpha / (1 + (n − 1) × alpha).`; },
          answer: () => sbPredict(stats(S.screenL2.rev, S.screenL2.kept).alpha, 0.5), tol: 0.012, hint: 'Top: 0.5 × alpha. Bottom: 1 + (0.5 − 1) × alpha, which is 1 − 0.5 × alpha.', why: (v) => `A 10-item form would have alpha of about ${f2(v)}, if its items are like the ones dropped.` },
      ],
      judge: [
        { who: 'kowalski', prompt: 'Teachers are complaining about lost class time. Can we cut the screener to 8 items?', key: 'length',
          choices: [
            { label: 'Keep all 20 items: It takes about 10 minutes, and referral decisions need precision near the cut.', pts: 2, set: 20, react: ['kowalski', 'Ten minutes, once a year. I can defend that to the teachers.'], why: 'Shorter tests have a larger SEM, so more students near the cut are misclassified. For decisions about individual students, precision matters.' },
            { label: 'Build a 12-item form with three items from each area, and check its reliability before using it.', pts: 2, set: 12, react: ['rahman', 'A reasonable compromise, as long as we report the new SEM and keep all four areas.'], why: 'A short form can work if it keeps the content balance and its reliability is checked on real data, not assumed.' },
            { label: 'Use any 8 items: Alpha will still be fine.', pts: 0, set: 8, react: ['rahman', 'Run Spearman–Brown first. And “any 8” could drop a whole area of the construct.'], why: 'Eight random items lower reliability noticeably and may leave out parts of the construct, which weakens both generalization and content evidence.' },
          ] },
        { who: 'harper', prompt: 'Alpha is above .80. Doesn’t that mean the screener is valid?', key: 'relval',
          choices: [
            { label: 'No. Reliability shows the scores are consistent. It doesn’t show they measure anxiety or that referrals help.', pts: 2, react: ['harper', 'Right: Consistent isn’t the same as correct. A scale could consistently measure the wrong thing.'], why: 'Reliability supports the generalization inference only. Validity needs evidence for every link in the argument.' },
            { label: 'Yes. Above .80 is the usual standard for validity.', pts: 0, react: ['rahman', '.80 is a common rule of thumb for reliability, not validity. They are different questions.'], why: 'High reliability is necessary for validity but never sufficient.' },
            { label: 'We can’t know anything until we have a cut score.', pts: 0, react: ['rahman', 'We can know quite a lot already. The cut matters for the decision link, not for this one.'], why: 'Evidence for each inference can be gathered separately. Reliability evidence doesn’t wait for the cut.' },
          ] },
      ],
      transfer: [
        { q: 'A mood questionnaire has alpha = .90, but its two-week test–retest correlation is only .55. The most likely reason:', opts: ['The items are badly written', 'Mood is a state that really changes over two weeks', 'Alpha was calculated wrong', 'The sample was too large'], ans: 1, why: 'Internal consistency and stability answer different questions. For a state like mood, a modest retest correlation is expected.' },
        { q: 'A speeded clerical test (most people don’t finish) reports alpha = .97. Why should you be cautious?', opts: ['Alpha is inflated when many items at the end are unanswered for everyone who runs out of time', 'Alpha can never exceed .95', 'Speeded tests always have low reliability', 'There is no reason for caution'], ans: 0, why: 'Unreached items make responses artificially consistent. Use split-half by time or test–retest for speeded tests.' },
        { q: 'Two school psychologists score the same 50 interview notes. Which reliability matters most?', opts: ['Coefficient alpha', 'Inter-rater agreement', 'Test–retest', 'Split-half'], ans: 1, why: 'When people score responses, the main source of error is the rater, so you check agreement between raters.' },
      ],
      cards: () => {
        const s = stats(S.screenL2.rev, S.screenL2.kept);
        return [{ inf: 'generalization', source: 'Internal structure', text: `Internal consistency: Alpha ${f2(s.alpha)}, SEM ${f2(s.sem)} on the 20-item pilot`, strong: s.alpha >= 0.8 && S.choices.length !== 8 },
          ...(S.choices.length === 8 ? [{ inf: 'decision', source: 'Consequences', text: 'An 8-item form was approved without checking its precision near the cut', strong: false }] : [])];
      },
    },
    {
      n: 3, title: 'Item clinic', lecture: 3, scene: 'counselling',
      intro: [
        ['harper', () => `Welcome to Hillcrest, ${you()}. I wrote most of these items with our counselling team, from what students tell us in this room.`],
        ['harper', 'Dr. Rahman says a few of them are misbehaving in the pilot data. I’d rather hear it from the numbers than from a parent. Let’s go through them together.'],
      ],
      know: [
        { q: 'A negative item-rest correlation most often means the item:', opts: ['Is very hard', 'Is keyed in the wrong direction, or measures something else', 'Has high reliability', 'Should be moved to the start of the test'], ans: 1, why: 'Students who report more anxiety on the rest of the scale score lower on this item, which points to a keying error or a different construct.' },
        { q: 'Q16, “I feel calm at school”, is positively worded. Before adding it to an anxiety total, we must:', opts: ['Drop it', 'Reverse-score it (4 − x)', 'Double its weight', 'Leave it as it is'], ans: 1, why: 'On a 0 to 4 scale, reverse-scoring is 4 − x, so “Almost always calm” counts as 0 anxiety points.' },
        tf('If “alpha if item deleted” is higher than the current alpha, removing that item would raise internal consistency.', true, 'Alpha if deleted shows what alpha would be without each item, one item at a time. It is one piece of evidence, not an order to drop the item.'),
        { q: 'Two items with almost the same wording correlate .83. What do they do to alpha?', opts: ['Lower it', 'Inflate it without adding new information', 'Nothing', 'Make it impossible to compute'], ans: 1, why: 'Near-duplicates make the scale look more consistent than it is, and they break local independence, which matters again for IRT in Level 4.' },
      ],
      analyze: [{ type: 'clinic' }],
      judge: [
        { who: 'harper', prompt: 'What should we do with Q14, “I like my math class”?', key: 'q14',
          choices: [
            { label: 'Drop it from scoring now, and write a new avoidance item for the next version.', pts: 2, drop: [13], react: ['harper', 'Fair. It slipped in from an old school-climate survey. I’ll write an avoidance item to replace it.'], why: 'An item with an item-rest r near zero adds noise and construct-irrelevant variance. Its area still has four items.' },
            { label: 'Keep it: It’s only one item.', pts: 0, react: ['rahman', 'One item of pure noise still lowers reliability and muddies what the total means.'], why: 'Construct-irrelevant items weaken the scoring and generalization links, however few they are.' },
            { label: 'Move it to the Calm and coping area and reverse-score it.', pts: 0, react: ['rahman', 'Liking math isn’t calmness either. Its correlation with everything else is near zero.'], why: 'Moving an off-construct item doesn’t make it measure the construct.' },
          ] },
        { who: 'rahman', prompt: 'Q2 (“I worry about tests”) and Q3 (“I worry about exams”) are near-duplicates. What do you recommend?', key: 'dup',
          choices: [
            { label: 'Keep Q2 and drop Q3, even though alpha goes down a little.', pts: 2, drop: [2], react: ['rahman', 'Good. Alpha dips because the duplicate was inflating it. The scale now counts test worry once, not twice.'], why: 'A small drop in alpha after removing a duplicate is a more honest estimate, not a loss. It also protects local independence for the IRT levels.' },
            { label: 'Keep both: They raise alpha.', pts: 0, react: ['rahman', 'They raise alpha by saying the same thing twice. Students who worry about tests get double credit for it.'], why: 'Redundant items inflate reliability, overweight one facet of the construct and violate local independence.' },
            { label: 'Merge them into one new item, “I worry about tests and exams”, for the next version.', pts: 1, react: ['harper', 'That works for next year. For this year’s scores we still have to decide which one to count.'], why: 'A merged item is a fine fix for the future, but it needs new data before it can be scored.' },
          ] },
        { who: 'harper', prompt: 'Q19, “I have someone I can talk to when I’m worried”, has the lowest item-rest r in Calm and coping. Should we drop it too?', key: 'q19',
          choices: [
            { label: 'Keep it. Its r is acceptable, and support is an important part of how students cope.', pts: 2, react: ['harper', 'I’m glad. Counsellors told us that one matters most.'], why: 'An item-rest r around .35 is acceptable. Dropping items only for small alpha gains can narrow the construct (content evidence).' },
            { label: 'Drop it: Alpha goes up.', pts: 1, drop: [18], react: ['rahman', 'Alpha barely moves, and we lose part of the construct. Not every gain is worth it.'], why: 'Statistics are one input. Content coverage and the purpose of the screener matter too.' },
          ] },
      ],
      transfer: [
        { q: 'On a classroom math test, an item has p = .95. Why does it add little to reliability?', opts: ['Almost everyone gets it right, so it has little variance to share with the total', 'Easy items are always invalid', 'It must be miskeyed', 'Its distractors are too hard'], ans: 0, why: 'An item that nearly everyone answers the same way can’t separate students, so it contributes little to reliability.' },
        { q: 'A depression inventory is given to a community sample, and most people answer Never to every item. What problem is this?', opts: ['A ceiling effect', 'A floor effect, so scores are imprecise at the low end', 'A miskey', 'Too many items'], ans: 1, why: 'With most answers at the bottom category, the scale can’t tell low scorers apart, and item statistics shrink.' },
        { q: 'In the French version of the screener, “I feel nervous” was translated as “Je me sens excité(e)” (“I feel excited”). What should you check first?', opts: ['Its item-rest r and its wording with bilingual reviewers', 'Nothing: Translations never matter', 'Its reliability in English', 'The cut score'], ans: 0, why: 'A translation that changes the meaning changes what students answer. Statistics flag it, and reviewers confirm it. Level 8 returns to this with DIF.' },
      ],
      cards: () => {
        const fixed = S.screen.rev[17];
        return [
          { inf: 'scoring', source: 'Internal structure', text: fixed ? 'Keying checked: Q18 is now reverse-scored' : 'Q18 is still scored in the wrong direction', strong: fixed },
          { inf: 'generalization', source: 'Internal structure', text: S.choices.dup === 0 ? 'Item analysis: The off-construct item and the duplicate are out' : 'Item analysis: Some weak or redundant items remain', strong: S.choices.dup === 0 && S.choices.q14 === 0 },
          { inf: 'extrapolation', source: 'Test content', text: S.choices.q19 === 0 ? 'Content kept: All four areas still covered' : 'Content narrowed for a small alpha gain', strong: S.choices.q19 === 0 },
        ];
      },
    },
    {
      n: 4, title: 'Choosing a model', lecture: 4, scene: 'lab',
      showMe: ['explore.qmd#grm', 'the graded response model figure'],
      needs: () => [['pcm'], ['gpcm'], ['grm']],
      intro: [
        ['rahman', 'Good news: The district liked the item clinic report. Now they want IRT scores, so a student’s result doesn’t depend on exactly which items they answered.'],
        ['rahman', () => `Before we pick a model, we check its assumptions: One main dimension and items that are locally independent. Then we let the data choose between models. I’ve set up the analysis room for you, ${you()}.`],
      ],
      know: [
        { q: 'Local independence means that, for students with the same θ:', opts: ['All items have the same difficulty', 'Answers to one item tell us nothing extra about answers to another', 'Every student answers every item', 'Items are presented in a random order'], ans: 1, why: 'Once θ is taken into account, item responses should be unrelated. Near-duplicate items break this, because they share something beyond θ.' },
        { q: 'Which IRT model is built for ordered rating categories such as Never to Almost always?', opts: ['The 3PL model', 'The graded response model', 'The Rasch model for right/wrong items', 'The nominal response model only'], ans: 1, why: 'The GRM models the chance of answering in category k or higher. The partial credit family (PCM, GPCM) is the other common choice for ordered categories.' },
        { q: 'When comparing models fitted to the same data, a lower BIC means:', opts: ['A worse fit', 'A better balance of fit and simplicity', 'More parameters', 'Higher reliability'], ans: 1, why: 'BIC adds a penalty for each parameter to −2 log-likelihood. The model with the lowest BIC fits well without needless parameters.' },
        tf('In the partial credit model, every item has the same slope (discrimination).', true, 'That is what makes it a Rasch-family model: The total score is all you need to estimate θ. The GPCM and GRM let slopes differ.'),
      ],
      analyze: [
        { type: 'pick', fig: () => screeFig(), prompt: 'Here are the eigenvalues of the inter-item correlations for the items you kept. What do they suggest?',
          opts: ['One strong dimension, with nothing else above 1', 'Two clear dimensions', 'Four dimensions, one per area', 'No common dimension at all'], ans: 0,
          why: () => { const e = eigen(S.screen.rev, S.screen.kept); return `The first eigenvalue is ${f2(e[0])} and the second is ${f2(e[1])}. One dimension dominates, so a unidimensional model is reasonable. The four areas are facets of one construct, not separate scales.`; } },
        { type: 'pick', fig: () => q3Fig(), prompt: 'After fitting the GRM, these are the largest residual correlations (Yen’s Q3) between item pairs. Is any pair locally dependent (Q3 above .20)?',
          opts: () => ['Yes: Q2 and Q3', 'Yes: Q13 and Q14', 'No pair is above .20'], ans: () => (S.screen.kept[2] ? 0 : 2),
          why: () => (S.screen.kept[2] ? 'Q2 and Q3 still share a lot after θ is removed, because you kept both near-duplicates in Level 3. The GRM treats them as two independent pieces of evidence, so it overstates precision for students who worry about tests.' : 'Every pair is below .20. Dropping the near-duplicate in Level 3 paid off: Without it, Q2 and Q3 would sit at about .62.') },
        { type: 'pick', fig: () => fitTable(), prompt: 'Three models fitted to the same responses. Which one does BIC prefer?',
          opts: ['Partial credit (PCM)', 'Generalized partial credit (GPCM)', 'Graded response (GRM)'], ans: 2,
          why: () => { const g = fitOf('grm'), p = fitOf('pcm'); return `The GRM has the lowest BIC, ${Math.round(p.bic - g.bic).toLocaleString()} points below the PCM. Its extra slope parameters are worth it: Items such as Q19 and Q10 discriminate far less than Q5 or Q1.`; } },
      ],
      judge: [
        { who: 'rahman', prompt: 'Which model should we use to score the screener?', key: 'model',
          choices: [
            { label: 'The GRM: It fits best, it suits ordered categories, and its slopes show which items do the most work.', pts: 2, react: ['rahman', 'Agreed. We’ll calibrate with the GRM and report how well it fits.'], why: 'The choice rests on fit evidence, the item format and the purpose. That is scoring evidence based on internal structure.' },
            { label: 'The PCM: The total score is sufficient, so scores are easy to explain.', pts: 1, react: ['rahman', 'A fair argument for simplicity, but the data say slopes really differ. We’d be forcing a weak item to count as much as a strong one.'], why: 'Rasch models have real advantages, but choosing one against clear fit evidence needs a stated reason, and it should be reported.' },
            { label: 'Whichever model gives the highest reliability.', pts: 0, react: ['rahman', 'Reliability doesn’t tell us whether a model describes the data. Fit does.'], why: 'Model choice is about fit, purpose and assumptions, not about getting the biggest coefficient.' },
          ] },
        { who: 'kowalski', prompt: 'My board won’t know what θ is. How do I explain the new scores?', key: 'explain',
          choices: [
            { label: 'Each student gets a score on one anxiety scale. Students who answer different items can still be compared, and we know how precise each score is.', pts: 2, react: ['kowalski', 'That I can say in a board meeting.'], why: 'A good plain-language summary names the benefit (comparability, precision for each student) without jargon.' },
            { label: 'IRT is the modern, scientific way to score tests.', pts: 0, react: ['rahman', 'That sounds impressive but says nothing they can check.'], why: 'Appeals to authority are not evidence. Stakeholders deserve a description of what the scores mean.' },
            { label: 'IRT scores are percentages of anxiety, from 0 to 100.', pts: 0, react: ['rahman', 'θ isn’t a percentage. Saying so would invite exactly the wrong reading.'], why: 'Misdescribing the scale leads to misinterpretation, which is a validity problem in its own right.' },
          ] },
      ],
      transfer: [
        { q: 'A reading test has 4 questions about the same passage. What assumption is most at risk?', opts: ['Unidimensionality', 'Local independence', 'Monotonicity', 'Normality of θ'], ans: 1, why: 'Items that share a passage form a testlet. Understanding the passage helps on all four, beyond overall reading ability.' },
        { q: 'A licensure exam uses right/wrong multiple-choice items, and weak candidates guess. Which model allows for guessing?', opts: ['Rasch', '2PL', '3PL', 'GRM'], ans: 2, why: 'The 3PL adds a lower asymptote (c), so even very low-θ candidates have some chance of a right answer.' },
        { q: 'A 2PL fits a 40-item quiz slightly better than the Rasch model, but the teacher wants students scored by number correct. What is a defensible choice?', opts: ['Use the Rasch model and report the small misfit', 'Always use the best-fitting model', 'Avoid IRT', 'Use the 3PL'], ans: 0, why: 'Simplicity and transparency can justify a slightly worse-fitting model, as long as the misfit is small and reported.' },
      ],
      cards: () => {
        const dep = S.screen.kept[2] && S.screen.kept[1];
        return [
          { inf: 'scoring', source: 'Internal structure', text: S.choices.model === 0 ? 'Scoring model: GRM, chosen by fit (lowest BIC)' : S.choices.model === 1 ? 'Scoring model: PCM, chosen for simplicity despite worse fit' : 'Scoring model chosen without fit evidence', strong: S.choices.model === 0 },
          { inf: 'generalization', source: 'Internal structure', text: dep ? 'Local dependence: Q2 and Q3 share variance beyond θ' : 'One dimension, and no locally dependent pairs', strong: !dep },
        ];
      },
    },
    {
      n: 5, title: 'Reading the curves', lecture: 5, scene: 'office',
      showMe: ['explore.qmd#grm', 'the graded response model figure'],
      needs: () => [['grm']],
      intro: [
        ['harper', 'Dr. Rahman sent me the item curves. Most look like the ones in your course notes, but one item looks crowded to me.'],
        ['rahman', 'Category curves show how students use the response scale. If a category is never the most likely answer, students may not see it as a separate step. Let’s look item by item.'],
      ],
      know: [
        { q: 'In the GRM, the threshold b<sub>k</sub> is the θ at which a student has a 50% chance of answering:', opts: ['Exactly category k', 'In category k or higher', 'Below category k', 'Any category'], ans: 1, why: 'The GRM models cumulative splits: P(X ≥ k). Category curves come from the differences between those cumulative curves.' },
        { q: 'An item has slope a = 2.0, another a = 0.8. Compared with the second, the first item’s category curves are:', opts: ['Flatter and more spread out', 'Steeper, so categories separate students more sharply', 'Shifted to the right', 'Identical'], ans: 1, why: 'A larger slope means responses change faster as θ rises, so the item tells students apart more sharply.' },
        tf('For a five-category GRM item, the four thresholds must be in increasing order.', true, 'The cumulative curves can’t cross, so b1 < b2 < b3 < b4. A category squeezed between two close thresholds is rarely chosen.'),
        { q: 'Evidence about how students understand and use a response scale belongs to which source in the <em>Standards</em>?', opts: ['Test content', 'Response processes', 'Relations to other variables', 'Consequences of testing'], ans: 1, why: 'Response-process evidence asks whether students engage with items the way we intend, including how they choose a category.' },
      ],
      analyze: [
        { type: 'pick', fig: () => curvesFig(), prompt: 'Open Q12, “I stay home to avoid things that scare me”. Which category is <strong>never the most likely answer</strong> at any θ?',
          opts: SCALE.slice(), ans: 3,
          why: () => { const p = parsOf(11); return `“Often” sits between b3 = ${f2(p.b[2])} and b4 = ${f2(p.b[3])}, which are almost the same. Students at any θ are more likely to pick a neighbour, so “Often” never peaks.`; } },
        { type: 'numeric', key: 'cum', prompt: () => { const p = parsOf(4); return `For Q5, “I can’t stop thinking about my worries”, the GRM gives a = <strong>${f2(p.a)}</strong> and b<sub>2</sub> = <strong>${f2(p.b[1])}</strong>. What is the chance that a student at θ = 1 answers <strong>Sometimes or higher</strong>? P = 1 / (1 + e<sup>−a(θ − b<sub>2</sub>)</sup>). Give a proportion, such as 0.42.`; },
          answer: () => { const p = parsOf(4); return 1 / (1 + Math.exp(-p.a * (1 - p.b[1]))); }, tol: 0.012, hint: 'Work out a × (1 − b2) first, then 1 / (1 + e to the minus that).', why: (v) => `P = ${f2(v)}. A student one SD above average usually reports at least “Sometimes” on this item.` },
        { type: 'pick', fig: () => countsFig(11), prompt: 'Only a few students chose “Often” for Q12. What is the most likely reason?',
          opts: ['Staying home is something that either happens a lot or not at all, so students can’t tell “Often” from “Almost always”', 'Q12 should be reverse-scored', 'The GRM was fitted incorrectly', 'The pilot had too many anxious students'], ans: 0,
          why: 'The data point to how students use the scale for this behaviour, not to a scoring error. Think-alouds in Level 7 can confirm it.' },
      ],
      judge: [
        { who: 'harper', prompt: 'What should we do about Q12’s response scale?', key: 'q12',
          choices: [
            { label: 'Collapse “Often” and “Almost always” for scoring this year, and try clearer anchors (for example “1–2 days a week”) in the next pilot.', pts: 2, react: ['harper', 'Good. Counting days is easier for students than “Often”.'], why: 'Collapsing fixes the scoring now. New anchors address the cause, and need response-process evidence before they’re used.' },
            { label: 'Keep it as it is: The GRM can still estimate it.', pts: 1, react: ['rahman', 'It can, but b3 and b4 are poorly separated and the scale still confuses students.'], why: 'A model can absorb a weak category, but the anchor problem remains, so the score means slightly different things for different students.' },
            { label: 'Drop Q12.', pts: 1, react: ['harper', 'It’s one of our best avoidance items otherwise. Seems a shame.'], why: 'Q12 discriminates well. Dropping it fixes the scale problem but loses content.' },
            { label: 'Reverse-score Q12.', pts: 0, react: ['rahman', 'Q12 is keyed correctly. Reversing it would break scoring.'], why: 'The problem is how students use the categories, not the direction of the item.' },
          ] },
        { who: 'kowalski', prompt: 'If one item has trouble, why not make every item Yes / Sometimes / No? Simpler for everyone.', key: 'scale',
          choices: [
            { label: 'No. The five categories work for the other items, and fewer categories would cost information.', pts: 2, react: ['kowalski', 'Fine. I just wanted to be sure we weren’t over-complicating it.'], why: 'Change the scale where the data show a problem. A blanket change throws away precision elsewhere.' },
            { label: 'Yes, simpler is always better for students.', pts: 0, react: ['rahman', 'Simpler helps when students struggle with the scale. Here, only one item does.'], why: 'Fewer categories lower information, especially near the cut.' },
          ] },
      ],
      transfer: [
        { q: 'On a 7-point satisfaction scale, categories 2 and 3 are almost never used. A common remedy is to:', opts: ['Collapse them with a neighbouring category and check fit again', 'Delete all respondents who used them', 'Switch to a right/wrong scale', 'Ignore it'], ans: 0, why: 'Collapsing sparse categories gives stable thresholds. Check the fit and the meaning of the new categories afterwards.' },
        { q: 'A clinician’s depression inventory has a category “Not applicable” at the end of the scale. In an ordered IRT model, what is the problem?', opts: ['None', 'It isn’t part of the ordered severity scale, so it should be treated as missing', 'It should be scored highest', 'It raises the slope'], ans: 1, why: 'Ordered models assume each category means more of the trait. “Not applicable” doesn’t, so treat it as missing.' },
        { q: 'For a 4-category essay rubric, PCM step parameters come out disordered (step 3 is easier than step 2). This suggests:', opts: ['Raters rarely give category 2, so the rubric levels may not work as intended', 'The essays were too long', 'The model is a GRM', 'The students guessed'], ans: 0, why: 'Disordered steps often mean a category is rarely the most likely. Review the rubric descriptors with raters.' },
      ],
      cards: () => [
        { inf: 'scoring', source: 'Response processes', text: S.choices.q12 === 0 ? 'Response scale: Q12’s crowded category collapsed, new anchors planned' : S.choices.q12 === 2 ? 'Response scale: Q12 dropped because of an unused category' : 'Q12’s “Often” category is rarely used and not addressed', strong: S.choices.q12 === 0 || S.choices.q12 === 2 },
      ],
    },
    {
      n: 6, title: 'Where the test is precise', lecture: 6, scene: 'lab',
      showMe: ['explore.qmd#build', 'the test-building figure'],
      needs: () => [['grm'], ['grm', FULLREV, ALL]],
      intro: [
        ['rahman', () => `In CTT we had one SEM for everybody. IRT lets us ask a sharper question: How precise is the screener for students at each level of anxiety? For referrals, the students who matter most are those near the cut.`],
        ['rahman', () => `On the IRT scale, the provisional cut of ${CUT} sits at about θ = ${cutTheta().toFixed(2)}. Let’s see how well we measure there.`],
      ],
      know: [
        { q: 'Test information at θ is:', opts: ['The number of items', 'The sum of the item information values at θ', 'The average item slope', 'The reliability'], ans: 1, why: 'Item information adds up, so you can see exactly how much each item contributes at each θ.' },
        { q: 'If test information at θ is 16, the standard error there is:', opts: ['16', '4', '0.25', '0.0625'], ans: 2, why: 'SE(θ) = 1 / √I(θ) = 1 / 4 = 0.25.' },
        { q: 'An item gives the most information:', opts: ['Near its thresholds, where students are split between categories', 'At very low θ', 'At very high θ', 'Equally everywhere'], ans: 0, why: 'Responses are least predictable, and therefore most informative, where students are split between neighbouring categories.' },
        tf('Unlike the CTT standard error of measurement, the IRT standard error can differ from one student to another.', true, 'IRT gives a conditional standard error. CTT gives one SEM for the whole group.'),
      ],
      analyze: [
        { type: 'numeric', key: 'se', fig: () => infoFig(), prompt: () => `At the cut (θ = ${cutTheta().toFixed(2)}), test information is <strong>${testInfo(fitOf('grm'), cutTheta()).toFixed(2)}</strong>. What is the standard error of θ there?`,
          answer: () => 1 / Math.sqrt(testInfo(fitOf('grm'), cutTheta())), tol: 0.006, hint: 'SE = 1 / √information.', why: (v) => `SE = ${v.toFixed(3)}. A 95% band around a student at the cut spans about ±${(1.96 * v).toFixed(2)} on the θ scale.` },
        { type: 'pick', fig: () => infoFig(), prompt: 'Where is the screener most precise?',
          opts: ['Below θ = −1', 'Between θ = −1 and 0', 'Between θ = 0 and 1', 'Above θ = 1'], ans: () => { const pk = peakTheta(); return pk < -1 ? 0 : pk < 0 ? 1 : pk < 1 ? 2 : 3; },
          why: () => `Information peaks at about θ = ${peakTheta().toFixed(1)}, close to the cut. The items’ thresholds cluster there, which is what a screener needs.` },
        { type: 'numeric', key: 'relcut', prompt: () => `With θ scaled to variance 1, a local reliability is 1 − SE². Use SE = ${(1 / Math.sqrt(testInfo(fitOf('grm'), cutTheta()))).toFixed(3)} at the cut.`,
          answer: () => 1 - 1 / testInfo(fitOf('grm'), cutTheta()), tol: 0.006, hint: 'Square the SE, then subtract it from 1.', why: (v) => `About ${f2(v)} near the cut. Precision drops at the extremes: At θ = 3, the SE is ${(1 / Math.sqrt(testInfo(fitOf('grm'), 3))).toFixed(2)}.` },
      ],
      judge: [
        { who: 'kowalski', prompt: 'The board approved four new items. Where should they add the most?', key: 'newitems',
          choices: [
            { label: 'Write items with thresholds near the cut, so decisions about students close to it get even more precise.', pts: 2, react: ['kowalski', 'So we spend the money where the decisions are. Good.'], why: 'Information should be highest where decisions are made. That strengthens both the generalization and decision links.' },
            { label: 'Spread them evenly across all anxiety levels.', pts: 1, react: ['rahman', 'Not wrong, but much of that information lands where no decisions are made.'], why: 'Even coverage helps general measurement, but a screener’s purpose is the referral decision.' },
            { label: 'Write very easy items, so calm students get exact scores too.', pts: 0, react: ['harper', 'We don’t act on scores at the calm end, though.'], why: 'Precision at low θ doesn’t help the referral decision, which is what the screener is for.' },
          ] },
        { who: 'harper', prompt: 'Students above θ = 2.5 are measured less precisely. Should that worry us?', key: 'extreme',
          choices: [
            { label: 'Not for referrals: They are far above the cut and will be referred either way. Their follow-up conversation will tell us more.', pts: 2, react: ['harper', 'True. Those students usually come to us anyway.'], why: 'Precision matters relative to the decision. Wide bands far from the cut rarely change a decision.' },
            { label: 'Yes. We should add severe items until everyone has the same precision.', pts: 1, react: ['rahman', 'That would lengthen the screener for little decision value.'], why: 'Equal precision everywhere is a goal for a general measure, not a screener with one cut.' },
            { label: 'Yes. Leave those students out of the results.', pts: 0, react: ['harper', 'They’re the students who most need us.'], why: 'Excluding students because they are hard to measure precisely would harm the very students the screener is for.' },
          ] },
      ],
      transfer: [
        { q: 'A scholarship exam selects the top 5% of applicants. Where should its items be most informative?', opts: ['At the average applicant', 'Near the θ of the top 5% cut', 'At the lowest θ', 'Evenly everywhere'], ans: 1, why: 'For a single high cut, put the information where the decision is made.' },
        { q: 'A depression inventory has a test information peak at θ = −1, but clinics use it to find severe cases (θ ≈ 2). What is the risk?', opts: ['Severe cases are measured imprecisely, so referral decisions are noisy', 'None', 'Reliability will be too high', 'The items are too hard'], ans: 0, why: 'A mismatch between where a test is precise and where decisions are made weakens the decision inference.' },
        { q: 'A classroom test reports one SEM of 3 points for all students. With IRT, a student with a very high score will usually have:', opts: ['The same SE as everyone', 'A larger SE, because few items are hard enough for them', 'A smaller SE', 'No SE'], ans: 1, why: 'At the extremes, fewer items are informative, so the conditional SE grows.' },
      ],
      cards: () => {
        const se = 1 / Math.sqrt(testInfo(fitOf('grm'), cutTheta()));
        return [
          { inf: 'generalization', source: 'Internal structure', text: `Precision at the cut: SE = ${se.toFixed(2)} (local reliability ${f2(1 - se * se)})`, strong: se < 0.32 },
          { inf: 'decision', source: 'Consequences', text: S.choices.newitems === 0 ? 'New items targeted at the referral cut' : 'New items not targeted where referral decisions are made', strong: S.choices.newitems === 0 },
        ];
      },
    },
    {
      n: 7, title: 'Back to the drawing board', lecture: 7, scene: 'library',
      showMe: null,
      intro: [
        ['harper', 'We ran think-aloud interviews in our library last week. Twelve students read each item out loud and said what they were thinking as they answered. With their parents’ consent, of course.'],
        ['harper', () => `Numbers tell us that an item misbehaves. Students tell us why. Let’s code what they said, ${you()}, and check the blueprint before I start rewriting.`],
      ],
      know: [
        { q: 'In a think-aloud interview, the student:', opts: ['Explains the right answer to the interviewer', 'Says aloud what they are thinking while answering each item', 'Takes the test twice', 'Rates the items for difficulty'], ans: 1, why: 'Think-alouds capture how students read, interpret and answer items, which is response-process evidence.' },
        { q: 'A test blueprint (table of specifications) mainly supports:', opts: ['Reliability', 'Content coverage of the construct', 'The cut score', 'Model fit'], ans: 1, why: 'The blueprint sets how many items each part of the construct gets, so the scores represent the whole construct.' },
        { q: 'Which is <strong>not</strong> a good item-writing practice for a rating-scale item?', opts: ['One idea per item', 'Words that Grade 7 students know', 'Double negatives, such as “I don’t feel unsafe”', 'A clear time frame'], ans: 2, why: 'Double negatives make students work out the meaning, which adds error and construct-irrelevant variance.' },
        tf('If an item has good statistics, it doesn’t need a think-aloud check.', false, 'Good statistics can hide a shared misreading. An item can correlate with the total for the wrong reason, as a think-aloud may show.'),
      ],
      analyze: [
        { type: 'classify', prompt: 'Code each think-aloud note. Did the student read the item as intended?', levels: ['As intended', 'Different meaning', 'Unclear word'],
          rows: [
            ['Q1 “I worry about things at school”: <span class=\"vq-quote\">“Like if my friends are mad at me, or the math test on Friday. So, Often.”</span>', 0],
            ['Q10 “I get headaches at school”: <span class=\"vq-quote\">“I get headaches when I forget my glasses or skip lunch. Often, I guess.”</span>', 1],
            ['Q17 “I can calm myself down when I’m upset”: <span class=\"vq-quote\">“Upset like angry? When my brother takes my stuff I just yell.”</span>', 1],
            ['Q8 “I feel shaky or tense”: <span class=\"vq-quote\">“What does tense mean? Like past tense in English?”</span>', 2],
            ['Q13 “I avoid places with a lot of people”: <span class=\"vq-quote\">“I don’t go to the mall because it’s loud and people push me. Sometimes.”</span>', 0],
            ['Q11 “I avoid speaking up in class”: <span class=\"vq-quote\">“At home we learn not to interrupt the teacher. I talk when she asks me. I’m not scared.”</span>', 1],
          ],
          why: 'Q10 picks up headaches from other causes, Q17 is read as anger and Q11 picks up a cultural norm rather than fear. Q8 has a word that some Grade 7 students don’t know. Q1 and Q13 work as intended.' },
        { type: 'numeric', key: 'blueprint', fig: () => blueprintFig(), prompt: 'The blueprint calls for <strong>5 items in each area</strong>. Counting the items still scored after your Level 3 decisions, how many new items are needed to bring every area back to 5?',
          answer: () => AREAS.reduce((s, _, a) => s + Math.max(0, 5 - areaCount(a)), 0), tol: 0.01, hint: 'For each area, take 5 minus the number of kept items, if that is positive. Then add them up.', why: (v) => `${v} new ${v === 1 ? 'item is' : 'items are'} needed. ${v ? 'Without them, the total gives some areas less weight than the blueprint intends.' : 'You kept every item, so no area is short, though the off-construct or duplicate items still count toward their area.'}` },
      ],
      judge: [
        { who: 'harper', prompt: 'Q10, “I get headaches at school”: How should we fix it?', key: 'q10',
          choices: [
            { label: 'Rewrite it as “I get headaches when I’m worried or nervous”, and check it with a new round of think-alouds.', pts: 2, react: ['harper', 'That keeps the body-signs idea and ties it to anxiety.'], why: 'The rewrite removes the construct-irrelevant causes. New wording needs new response-process evidence before it is scored.' },
            { label: 'Drop it.', pts: 1, react: ['rahman', 'That leaves Body signs one item short of the blueprint.'], why: 'Dropping fixes the misreading but weakens content coverage.' },
            { label: 'Keep it: Its item-rest r is acceptable.', pts: 0, react: ['harper', 'Acceptable, but now we know students are answering about lunch and glasses.'], why: 'An item can pass statistical checks and still measure the wrong thing for some students.' },
          ] },
        { who: 'harper', prompt: 'Q11, “I avoid speaking up in class”: Some students stay quiet because of family norms, not fear.', key: 'q11',
          choices: [
            { label: 'Rewrite it to name the fear: “I stay quiet in class because I’m afraid of saying something wrong.”', pts: 2, react: ['harper', 'Yes. Quiet for respect isn’t the same as quiet from fear.'], why: 'The item should target the anxiety, not a behaviour with several causes. This also matters for fairness across cultures, which Level 8 will test.' },
            { label: 'Keep it: Quiet students need support anyway.', pts: 0, react: ['rahman', 'Maybe, but the screener measures anxiety. A respectful student shouldn’t score as anxious.'], why: 'Construct-irrelevant variance tied to culture can bias scores for whole groups.' },
            { label: 'Drop it and say nothing.', pts: 1, react: ['harper', 'We’d lose our only item about classroom avoidance.'], why: 'Dropping avoids the bias but narrows the content.' },
          ] },
        { who: 'rahman', prompt: 'When can the rewritten items count toward students’ scores?', key: 'newpilot',
          choices: [
            { label: 'After think-alouds with new students and a small field test show they work.', pts: 2, react: ['rahman', 'Right. New wording is a new item, and it needs its own evidence.'], why: 'Rewritten items are untested. Score them only after response-process and statistical evidence.' },
            { label: 'Right away: The wording is clearly better.', pts: 0, react: ['rahman', 'Clearer to us. We need to know it’s clearer to Grade 7 students.'], why: 'Adult judgement of wording is not response-process evidence.' },
          ] },
      ],
      transfer: [
        { q: 'A math word problem uses the word “quarterly”. In think-alouds, students who are new to English stop at that word. What does this threaten?', opts: ['Nothing', 'The item measures English vocabulary as well as math (construct-irrelevant variance)', 'Reliability only', 'The cut score'], ans: 1, why: 'If language knowledge affects the answer, scores mean different things for different students.' },
        { q: 'A university admissions test blueprint gives 40% to algebra, but the actual form has 60% algebra. What kind of evidence is weakened?', opts: ['Content', 'Response processes', 'Relations to other variables', 'Reliability'], ans: 0, why: 'The form no longer matches the planned content, so scores overweight algebra.' },
        { q: 'A clinic’s anxiety items were tested with adults only. Before using them with teenagers, the best first step is:', opts: ['Think-aloud interviews with teenagers', 'Increase the font size', 'Use the adult norms', 'Remove the reverse-keyed items'], ans: 0, why: 'A new population may read items differently. Think-alouds are the quickest way to find out.' },
      ],
      cards: () => [
        { inf: 'extrapolation', source: 'Response processes', text: S.choices.q10 === 0 && S.choices.q11 === 0 ? (S.choices.newpilot === 0 ? 'Think-alouds: Misread items rewritten, and retested before scoring' : 'Think-alouds: Misread items rewritten but scored before retesting') : 'Think-alouds found misreadings that were not fully fixed', strong: S.choices.q10 === 0 && S.choices.q11 === 0 && S.choices.newpilot === 0 },
        { inf: 'extrapolation', source: 'Test content', text: (() => { const need = AREAS.reduce((s, _, a) => s + Math.max(0, 5 - areaCount(a)), 0); return need ? `Blueprint: ${need} new ${need === 1 ? 'item' : 'items'} still needed to cover all four areas evenly` : 'Blueprint: All four areas have five items'; })(), strong: AREAS.every((_, a) => areaCount(a) >= 5) },
      ],
    },
  ];
  const LATER = [
    [8, 'Fair for everyone', 8], [9, 'Going adaptive', 9], [10, 'Drawing the line', 10], ['H', 'The hearing', 'All'],
  ];

  // ===================================================================
  // 4b. IRT results and figures for Levels 4 to 7
  // ===================================================================
  const fitCache = {};
  const ALL = Array(J).fill(true);
  const FULLREV = SENT_REVERSE.map((r, j) => r || j === 17);
  const fkey = (m, rev, kept) => m + rev.map(Number).join('') + kept.map(Number).join('');
  const fitOf = (m, rev = S.screen.rev, kept = S.screen.kept) => { const k = fkey(m, rev, kept); return fitCache[k] || (fitCache[k] = fitIRT(m, rev, kept)); };
  const hasFit = ([m, rev = S.screen.rev, kept = S.screen.kept]) => !!fitCache[fkey(m, rev, kept)];
  const parsOf = (j) => { const f = fitOf('grm'); return f.pars[f.idx.indexOf(j)]; };
  // the provisional raw cut, placed on the theta scale with the 20-item calibration
  const cutTheta = () => thetaAt(fitOf('grm', FULLREV, ALL), CUT);
  const peakTheta = () => { const f = fitOf('grm'); let best = -3, bi = 0; for (let t = -3; t <= 3.001; t += 0.05) { const i = testInfo(f, t); if (i > bi) { bi = i; best = t; } } return best; };
  const areaCount = (a) => ITEMS.filter((it, j) => it[1] === a && S.screen.kept[j]).length;

  const narrow = () => host && host.clientWidth < 520;
  const CAT_COL = ['#9bcfc1', '#5fae9d', '#2f8a7e', '#1f6470', '#173d5c'];
  const INK = '#1b2a3a', MUTED = '#5b6b7b', GRID = '#e6ebf0';
  // a small line chart: x from xlo to xhi, y from ylo to yhi
  function lineChart({ w = narrow() ? 380 : 560, h = 230, x: [x0, x1], y: [y0, y1], xt, yt, xlab, ylab, lines, vline, labels = [] }) {
    const L0 = 46, R0 = 14, T0 = 12, B0 = 38, pw = w - L0 - R0, ph = h - T0 - B0;
    const X = (v) => L0 + ((v - x0) / (x1 - x0)) * pw, Y = (v) => T0 + ph - ((v - y0) / (y1 - y0)) * ph;
    let s = `<svg class="vq-svg" viewBox="0 0 ${w} ${h}" role="img">`;
    yt.forEach((v) => { s += `<line x1="${L0}" x2="${w - R0}" y1="${Y(v)}" y2="${Y(v)}" stroke="${GRID}"/><text x="${L0 - 6}" y="${Y(v) + 4}" text-anchor="end" font-size="11" fill="${MUTED}">${v}</text>`; });
    xt.forEach((v) => { s += `<text x="${X(v)}" y="${h - B0 + 16}" text-anchor="middle" font-size="11" fill="${MUTED}">${v}</text>`; });
    s += `<text x="${L0 + pw / 2}" y="${h - 4}" text-anchor="middle" font-size="12" fill="${INK}">${xlab}</text><text x="12" y="${T0 + ph / 2}" text-anchor="middle" font-size="12" fill="${INK}" transform="rotate(-90 12 ${T0 + ph / 2})">${ylab}</text>`;
    if (vline) s += `<line x1="${X(vline.v)}" x2="${X(vline.v)}" y1="${T0}" y2="${T0 + ph}" stroke="#c0302b" stroke-dasharray="4 3" stroke-width="1.5"/><text x="${X(vline.v) + 5}" y="${T0 + 12}" font-size="11" fill="#c0302b">${vline.label}</text>`;
    lines.forEach((ln) => { s += `<polyline fill="none" stroke="${ln.color}" stroke-width="2" points="${ln.pts.map(([a, b]) => `${X(a).toFixed(1)},${Y(Math.min(Math.max(b, y0), y1)).toFixed(1)}`).join(' ')}"/>`; });
    labels.forEach((lb) => { s += `<text x="${X(lb.x)}" y="${Y(lb.y) - 6}" text-anchor="middle" font-size="11" font-weight="600" fill="${INK}">${lb.text}</text>`; });
    return s + '</svg>';
  }
  const grid = (lo, hi, step) => { const a = []; for (let t = lo; t <= hi + 1e-9; t += step) a.push(+t.toFixed(3)); return a; };

  function screeFig() {
    const e = eigen(S.screen.rev, S.screen.kept).slice(0, 8), w = narrow() ? 380 : 560, h = 200, L0 = 46, B0 = 34, T0 = 10, ph = h - B0 - T0, bw = (w - L0 - 20) / 8;
    const top = Math.ceil(e[0]), Y = (v) => T0 + ph - (v / top) * ph;
    let s = `<svg class="vq-svg" viewBox="0 0 ${w} ${h}" role="img" aria-label="Eigenvalues">`;
    for (let v = 0; v <= top; v += 2) s += `<line x1="${L0}" x2="${w - 14}" y1="${Y(v)}" y2="${Y(v)}" stroke="${GRID}"/><text x="${L0 - 6}" y="${Y(v) + 4}" text-anchor="end" font-size="11" fill="${MUTED}">${v}</text>`;
    e.forEach((v, i) => { const x = L0 + i * bw + 6; s += `<rect x="${x}" y="${Y(v)}" width="${bw - 12}" height="${Y(0) - Y(v)}" rx="3" fill="${i ? '#8cb8d8' : '#1c5cab'}"/><text x="${x + (bw - 12) / 2}" y="${Y(v) - 5}" text-anchor="middle" font-size="11" fill="${INK}">${f2(v)}</text><text x="${x + (bw - 12) / 2}" y="${h - B0 + 15}" text-anchor="middle" font-size="11" fill="${MUTED}">${i + 1}</text>`; });
    s += `<line x1="${L0}" x2="${w - 14}" y1="${Y(1)}" y2="${Y(1)}" stroke="#c0302b" stroke-dasharray="4 3"/><line x1="${w - 130}" x2="${w - 108}" y1="${T0 + 6}" y2="${T0 + 6}" stroke="#c0302b" stroke-dasharray="4 3"/><text x="${w - 104}" y="${T0 + 10}" font-size="11" fill="#c0302b">Eigenvalue = 1</text>`;
    s += `<text x="${L0 + (w - L0) / 2}" y="${h - 3}" text-anchor="middle" font-size="12" fill="${INK}">Component</text></svg>`;
    return `<div class="vq-fig">${s}</div>`;
  }
  function q3Fig() {
    const rows = q3(fitOf('grm')).slice(0, 5);
    return `<div class="vq-fig"><table class="vq-mini"><thead><tr><th>Item pair</th><th>Residual correlation (Q3)</th></tr></thead><tbody>${rows.map(([a, b, r]) => `<tr><td>Q${a + 1} and Q${b + 1}</td><td class="${r > 0.2 ? 'low' : ''}">${f2(r)}</td></tr>`).join('')}</tbody></table></div>`;
  }
  function fitTable() {
    const ms = [['pcm', 'Partial credit (PCM)'], ['gpcm', 'Generalized partial credit (GPCM)'], ['grm', 'Graded response (GRM)']].map(([m, name]) => ({ name, f: fitOf(m) }));
    const best = Math.min(...ms.map((x) => x.f.bic));
    return `<div class="vq-fig vq-table"><table class="vq-mini"><thead><tr><th>Model</th><th>Parameters</th><th>−2 log L</th><th>AIC</th><th>BIC</th></tr></thead><tbody>${ms.map(({ name, f }) => `<tr${f.bic === best ? ' class="best"' : ''}><td>${name}</td><td>${f.npar}</td><td>${Math.round(-2 * f.ll).toLocaleString()}</td><td>${Math.round(f.aic).toLocaleString()}</td><td>${Math.round(f.bic).toLocaleString()}</td></tr>`).join('')}</tbody></table></div>`;
  }
  function curvesFig() {
    const f = fitOf('grm'); if (local.citem == null || !f.idx.includes(local.citem)) local.citem = 11;
    const j = local.citem, p = parsOf(j), ts = grid(-3, 3, 0.05);
    const lines = SCALE.map((_, k) => ({ color: CAT_COL[k], pts: ts.map((t) => [t, catProbs('grm', p, t)[k]]) }));
    const labels = SCALE.map((name, k) => { let bt = -3, bp = -1; ts.forEach((t) => { const v = catProbs('grm', p, t)[k]; if (v > bp) { bp = v; bt = t; } }); return { x: Math.min(Math.max(bt, -2.5), narrow() ? 2.2 : 2.5), y: bp, text: name }; });
    const sel = `<label class="vq-sel">Item <select id="vq-citem">${f.idx.map((jj) => `<option value="${jj}"${jj === j ? ' selected' : ''}>Q${jj + 1} ${esc(ITEMS[jj][0])}</option>`).join('')}</select></label>`;
    return `<div class="vq-fig">${sel}${lineChart({ x: [-3, 3], y: [0, 1], xt: [-3, -2, -1, 0, 1, 2, 3], yt: [0, 0.25, 0.5, 0.75, 1], xlab: 'Anxiety (θ)', ylab: 'Probability', lines, labels })}<p class="vq-cap">GRM estimates for Q${j + 1}: a = ${f2(p.a)}, b = ${p.b.map(f2).join(', ')}</p></div>`;
  }
  function countsFig(j) {
    const c = [0, 0, 0, 0, 0]; for (let i = 0; i < N; i++) c[keyed(S.screen.rev, j, i)]++;
    const mx = Math.max(...c);
    return `<div class="vq-fig"><div class="vq-bars">${c.map((v, k) => `<div class="vq-bar"><span>${SCALE[k]}</span><i style="width:${(v / mx) * 100}%;background:${CAT_COL[k]}"></i><b>${v} (${Math.round((100 * v) / N)}%)</b></div>`).join('')}</div><p class="vq-cap">Q${j + 1} (“${esc(ITEMS[j][0].replace(/\.$/, ''))}”): Answers from 1,200 students.</p></div>`;
  }
  function infoFig() {
    const f = fitOf('grm'), ts = grid(-3, 3, 0.05), ct = cutTheta(), top = Math.ceil(Math.max(...ts.map((t) => testInfo(f, t))) / 5) * 5;
    const a = lineChart({ w: 360, h: 220, x: [-3, 3], y: [0, top], xt: [-3, -2, -1, 0, 1, 2, 3], yt: grid(0, top, 5), xlab: 'Anxiety (θ)', ylab: 'Information', lines: [{ color: '#1c5cab', pts: ts.map((t) => [t, testInfo(f, t)]) }], vline: { v: ct, label: 'Cut' } });
    const b = lineChart({ w: 360, h: 220, x: [-3, 3], y: [0, 0.8], xt: [-3, -2, -1, 0, 1, 2, 3], yt: [0, 0.2, 0.4, 0.6, 0.8], xlab: 'Anxiety (θ)', ylab: 'Standard error', lines: [{ color: '#1f6470', pts: ts.map((t) => [t, 1 / Math.sqrt(testInfo(f, t))]) }], vline: { v: ct, label: 'Cut' } });
    return `<div class="vq-fig vq-two"><div><p class="vq-cap">Test information</p>${a}</div><div><p class="vq-cap">Standard error of θ</p>${b}</div></div>`;
  }
  function blueprintFig() {
    return `<div class="vq-fig"><table class="vq-mini"><thead><tr><th>Area</th><th>Blueprint</th><th>Scored now</th></tr></thead><tbody>${AREAS.map((name, a) => { const n = areaCount(a); return `<tr><td>${name}</td><td>5</td><td class="${n < 5 ? 'low' : ''}">${n}</td></tr>`; }).join('')}</tbody></table></div>`;
  }

  // ===================================================================
  // 5. Rendering helpers
  // ===================================================================
  const face = (id, size = 56) => `<img class="vq-face" src="${IMG(PEOPLE[id].img)}" width="${size}" height="${size}" alt="${PEOPLE[id].name}">`;
  const say = (id, html) => `<div class="vq-say">${face(id)}<div class="vq-bubble"><div class="vq-name">${PEOPLE[id].name} <span>${PEOPLE[id].role}</span></div><p>${html}</p></div></div>`;
  const banner = (scene, kicker, title) => `<div class="vq-banner" style="background-image:url('${IMG(SCENES[scene].img)}')"><div class="vq-banner-in"><span>${kicker}</span><strong>${title}</strong><em>${SCENES[scene].place}</em></div></div>`;
  const LAYERS = ['know', 'analyze', 'judge', 'transfer'];
  const LAYER_NAMES = { know: 'Know', analyze: 'Analyze', judge: 'Judge', transfer: 'Transfer' };
  const lv = (n) => (S.levels[n] = S.levels[n] || { stage: 'intro', i: 0, know: [], analyze: [], judge: [], transfer: [], done: false });
  const unlocked = (n) => n === 1 || (S.levels[n - 1] && S.levels[n - 1].done);
  const levelScore = (n) => {
    const s = S.levels[n]; if (!s) return 0;
    const frac = (arr, max) => (max ? arr.reduce((a, b) => a + b, 0) / max : 0);
    const def = LEVELS[n - 1];
    return Math.round(2 * frac(s.know, def.know.length) + 3 * frac(s.analyze, analyzeMax(def)) + 3 * frac(s.judge, 2 * def.judge.length) + 2 * frac(s.transfer, def.transfer.length));
  };
  const analyzeMax = (def) => (def.analyze[0].type === 'clinic' ? 3 : def.analyze.length);
  const rank = () => { const d = LEVELS.filter((l) => S.levels[l.n] && S.levels[l.n].done).length; return d >= 9 ? 'Lead psychometrician' : d >= 6 ? 'Senior psychometrician' : d >= 3 ? 'Psychometrician' : 'Junior psychometrician'; };

  function argumentMap(compact) {
    const claimCard = S.cards.find((c) => c.inf === 'claim');
    const claim = S.choices.claim != null ? LEVELS[0].judge[0].choices[S.choices.claim].label : 'Not written yet. Level 1 sets the claim.';
    let h = `<div class="vq-map${compact ? ' compact' : ''}"><div class="vq-claim${claimCard && !claimCard.strong ? ' weak' : ''}"><span>Claim</span>${esc(claim)}</div><div class="vq-infs">`;
    INFERENCES.forEach((inf) => {
      const cs = S.cards.filter((c) => c.inf === inf.id);
      h += `<div class="vq-inf"><div class="vq-inf-h"><strong>${inf.name}</strong><span>${inf.claim}</span></div>`;
      h += cs.length ? cs.map((c) => `<div class="vq-card ${c.strong ? 'strong' : 'weak'}"><em>${c.strong ? 'Evidence' : 'Open rebuttal'} · ${c.source}</em>${esc(c.text)}</div>`).join('') : '<div class="vq-card empty">No evidence yet</div>';
      h += '</div>';
    });
    return h + '</div></div>';
  }

  // ===================================================================
  // 6. Screens
  // ===================================================================
  let view = { screen: 'home' };
  let local = {}; // per-screen scratch state (answers chosen, tries)

  function home() {
    let h = `<div class="vq-banner vq-hero" style="background-image:url('${IMG(SCENES.office.img)}')"><div class="vq-banner-in"><span>EDPY 507 · A game for the whole course</span><strong>Prove It</strong><em>Build the validity argument for a new school anxiety screener, one lecture at a time.</em></div></div>`;
    if (!S.started) {
      h += `<div class="vq-welcome">${say('rahman', 'Welcome to the Prairie Centre for Educational Measurement. Northbridge School Division has asked us to build a screener for anxiety and wellbeing in Grades 7 to 9. You’ll be on the project from the first meeting to the final review. Every decision you make goes into the validity argument, and the review panel will read it at the end.')}
        <label class="vq-namel">What should we call you? <input id="vq-name" maxlength="30" placeholder="Your first name"></label>
        <button class="btn btn-primary btn-lg" id="vq-begin">Start your first day</button>
        <p class="vq-small">Your progress is saved in this browser only. Nothing is sent anywhere, and nothing is graded.</p></div>`;
      host.innerHTML = h; return;
    }
    h += `<div class="vq-status"><span>${esc(S.name || 'You')} · <strong>${rank()}</strong></span><span>${LEVELS.filter((l) => S.levels[l.n] && S.levels[l.n].done).length} of 10 levels done</span></div>`;
    h += '<div class="vq-levels">';
    LEVELS.forEach((l) => {
      const s = S.levels[l.n], open = unlocked(l.n), done = s && s.done;
      h += `<button class="vq-lvl${done ? ' done' : ''}" data-level="${l.n}"${open ? '' : ' disabled'} style="background-image:url('${IMG(SCENES[l.scene].img)}')"><span class="vq-lvl-in"><span class="vq-lvl-n">Level ${l.n} · Lecture ${l.lecture}</span><strong>${l.title}</strong><span class="vq-lvl-s">${done ? '✓ Done · ' + levelScore(l.n) + ' / 10' : open ? (s && s.stage !== 'intro' ? 'Continue' : 'Start') : '🔒 Finish the level before'}</span></span></button>`;
    });
    LATER.forEach(([n, t, lec]) => { h += `<div class="vq-lvl later"><span class="vq-lvl-in"><span class="vq-lvl-n">${n === 'H' ? 'Final' : 'Level ' + n} · Lecture ${lec}</span><strong>${t}</strong><span class="vq-lvl-s">Coming later this term</span></span></div>`; });
    h += '</div>';
    h += `<div class="vq-sec">Your validity argument so far</div>${argumentMap(false)}
      <p class="vq-small">Green cards are evidence that supports a link. Amber cards are open rebuttals: Weak spots the review panel will ask about in the final hearing.</p>
      <div class="vq-foot"><button class="btn btn-sm btn-outline-secondary" id="vq-reset">${local.armed ? 'Click again to erase all progress' : 'Start over'}</button></div>`;
    host.innerHTML = h;
  }

  function levelHead(def, layer) {
    const s = lv(def.n);
    const order = ['intro', ...LAYERS], at = s.stage === 'summary' ? 99 : order.indexOf(s.stage);
    const steps = order.map((k, i) => `<span class="${i === at ? 'on' : i < at ? 'past' : ''}">${k === 'intro' ? 'Brief' : LAYER_NAMES[k]}</span>`).join('');
    return `<div class="vq-top"><button class="vq-back" id="vq-home">← All levels</button><div class="vq-steps">${steps}</div></div>` + banner(def.scene, `Level ${def.n} · Lecture ${def.lecture}${layer ? ' · ' + layer : ''}`, def.title);
  }

  function levelScreen(keepScroll) {
    const def = LEVELS[view.level - 1], s = lv(def.n);
    if (def.needs && !def.needs().every(hasFit)) {
      host.innerHTML = levelHead(def, '') + '<div class="vq-layer"><div class="vq-q vq-wait">Fitting the IRT models to 1,200 students. This takes a moment…</div></div>';
      setTimeout(() => { def.needs().forEach(([m, rev, kept]) => fitOf(m, rev, kept)); levelScreen(keepScroll); }, 30);
      return;
    }
    if (s.stage === 'intro') {
      host.innerHTML = levelHead(def, '') + def.intro.map(([who, t]) => say(who, typeof t === 'function' ? t() : t)).join('') + `<div class="vq-next"><button class="btn btn-primary" id="vq-go">Begin: Know</button></div>`;
    } else if (s.stage === 'know' || s.stage === 'transfer') quizScreen(def, s.stage);
    else if (s.stage === 'analyze') analyzeScreen(def);
    else if (s.stage === 'judge') judgeScreen(def);
    else if (s.stage === 'summary') summaryScreen(def);
    if (!keepScroll) host.scrollIntoView({ block: 'start' });
  }

  function quizScreen(def, layer) {
    const s = lv(def.n), qs = def[layer], i = s.i, q = qs[i];
    const intro = layer === 'know' ? 'Quick checks on the ideas behind this level. Pick an answer to see why.' : 'Same ideas, new settings. Can you use them away from the screener?';
    let h = levelHead(def, LAYER_NAMES[layer]) + `<div class="vq-layer"><div class="vq-layer-h"><strong>${LAYER_NAMES[layer]}</strong> · Question ${i + 1} of ${qs.length}<span>${intro}</span></div>
      <div class="vq-q">${q.q}</div><div class="vq-opts">`;
    q.opts.forEach((o, k) => {
      const cls = local.pick == null ? '' : k === q.ans ? ' right' : k === local.pick ? ' wrong' : ' dim';
      h += `<button class="vq-opt${cls}" data-opt="${k}"${local.pick != null ? ' disabled' : ''}><span>${q.opts.length > 2 ? L[k] : ''}</span>${o}</button>`;
    });
    h += '</div>';
    if (local.pick != null) h += `<div class="vq-why ${local.pick === q.ans ? 'ok' : 'no'}"><strong>${local.pick === q.ans ? 'Correct.' : 'Not quite.'}</strong> ${q.why}</div><div class="vq-next"><button class="btn btn-primary" id="vq-qnext">${i + 1 < qs.length ? 'Next question' : layer === 'know' ? 'On to Analyze' : 'Finish the level'}</button></div>`;
    else if (layer === 'transfer' && i === 0) h += '<div class="vq-next"><button class="btn btn-link btn-sm" id="vq-skip">Skip Transfer and finish the level</button></div>';
    host.innerHTML = h + '</div>';
  }

  function analyzeScreen(def) {
    const s = lv(def.n), task = def.analyze[s.i];
    if (task.type === 'clinic') return clinicScreen(def);
    const showMe = def.showMe ? ` <a href="${def.showMe[0]}" target="_blank" rel="noopener">Show me: Open ${def.showMe[1]}</a>` : '';
    let h = levelHead(def, 'Analyze') + `<div class="vq-layer"><div class="vq-layer-h"><strong>Analyze</strong> · Task ${s.i + 1} of ${def.analyze.length}<span>Work with the pilot data. You can try again if you’re off.${showMe}</span></div>`;
    const prompt = typeof task.prompt === 'function' ? task.prompt() : task.prompt;
    if (task.fig) h += task.fig();
    if (task.type === 'numeric') {
      const done = local.done;
      h += `<div class="vq-q">${prompt}</div><div class="vq-calc"><input id="vq-num" inputmode="decimal" size="8" ${done ? `value="${local.val}" disabled` : ''}> <button class="btn btn-outline-primary btn-sm" id="vq-check"${done ? ' disabled' : ''}>Check</button> <span class="vq-msg">${local.msg || ''}</span></div>`;
      if (done) h += `<div class="vq-why ok"><strong>${local.tries === 1 ? 'Right first time.' : 'Got it.'}</strong> ${task.why(task.answer())}</div>` + nextA(def);
    } else if (task.type === 'pick') {
      const opts = val(task.opts), ans = val(task.ans);
      h += `<div class="vq-q">${prompt}</div><div class="vq-opts">`;
      opts.forEach((o, k) => { const cls = local.pick == null ? '' : k === ans ? ' right' : k === local.pick ? ' wrong' : ' dim'; h += `<button class="vq-opt${cls}" data-apick="${k}"${local.pick != null ? ' disabled' : ''}><span>${L[k]}</span>${o}</button>`; });
      h += '</div>';
      if (local.pick != null) h += `<div class="vq-why ${local.pick === ans ? 'ok' : 'no'}"><strong>${local.pick === ans ? 'Correct.' : 'Not quite.'}</strong> ${val(task.why)}</div>` + nextA(def);
    } else if (task.type === 'classify') {
      local.sel = local.sel || {};
      h += `<div class="vq-q">${prompt}</div><div class="vq-classify">`;
      task.rows.forEach(([label, ans], r) => {
        const v = local.sel[r], checked = local.done;
        h += `<div class="vq-crow${checked ? (v === ans ? ' right' : ' wrong') : ''}"><span>${label}</span><select data-crow="${r}"${checked ? ' disabled' : ''}><option value="">Choose…</option>${task.levels.map((x, k) => `<option value="${k}"${v === k ? ' selected' : ''}>${x}</option>`).join('')}</select>${checked && v !== ans ? `<em>${task.levels[ans]}</em>` : ''}</div>`;
      });
      h += '</div>';
      if (!local.done) h += `<div class="vq-next"><button class="btn btn-primary" id="vq-classify">Check my answers</button></div>`;
      else h += `<div class="vq-why ${local.score === task.rows.length ? 'ok' : 'no'}"><strong>${local.score} of ${task.rows.length} right.</strong> ${val(task.why)}</div>` + nextA(def);
    }
    host.innerHTML = h + '</div>';
  }
  const fmtA = (v) => (Number.isInteger(v) ? String(v) : v.toFixed(2));
  const val = (x) => (typeof x === 'function' ? x() : x);
  const nextA = (def) => `<div class="vq-next"><button class="btn btn-primary" id="vq-anext">${lv(def.n).i + 1 < def.analyze.length ? 'Next task' : 'On to Judge'}</button></div>`;

  // Level 3's item clinic: three finds in a live item table.
  const CLINIC = [
    { ask: 'Find the item that is <strong>scored in the wrong direction</strong>. Click its row.', ans: 17, ok: 'Q18, “I feel relaxed at school”, is positively worded but wasn’t reversed in the scoring file. Its item-rest r is strongly negative. The fix has been applied: Watch alpha.', hint: 'Look for a negative item-rest r in the Calm and coping area.', fix: () => { S.screen.rev[17] = true; } },
    { ask: 'Find the item that <strong>doesn’t measure anxiety</strong> at all.', ans: 13, ok: 'Q14, “I like my math class”, correlates about zero with the rest of the scale. You’ll decide what to do with it in Judge.', hint: 'Look for an item-rest r near zero.' },
    { ask: 'One item is a <strong>near-duplicate</strong> of another: Its answers are almost a copy. Which one? (Hint: Open the pair table.)', ans: 2, alt: 1, ok: 'Q2 (“tests”) and Q3 (“exams”) correlate far more strongly than any other pair. Most students give the same answer to both.', hint: 'Check the strongest pairs table below the item table.' },
  ];
  function clinicScreen(def) {
    const s = lv(def.n), step = local.step || 0, t = CLINIC[Math.min(step, 2)];
    const st = stats(S.screen.rev, S.screen.kept);
    const rows = st.items.map((it) => ({ ...it, aid: alphaWithout(S.screen.rev, S.screen.kept, it.j) }));
    let h = levelHead(def, 'Analyze') + `<div class="vq-layer"><div class="vq-layer-h"><strong>Analyze</strong> · Item clinic, find ${Math.min(step + 1, 3)} of 3<span>The pilot data, scored with the file the team sent. Alpha now: <strong>${st.alpha.toFixed(3)}</strong></span></div>`;
    h += step < 3 ? `<div class="vq-q">${t.ask}</div>` : '<div class="vq-q">All three found. Here is the table after the keying fix.</div>';
    if (local.msg) h += `<div class="vq-why ${local.msgOk ? 'ok' : 'no'}">${local.msg}</div>`;
    h += '<div class="vq-table"><table><thead><tr><th>Item</th><th class="vq-area">Area</th><th>Mean</th><th>Item-rest r</th><th>Alpha if deleted</th></tr></thead><tbody>';
    rows.forEach((it) => {
      const found = (local.found || []).includes(it.j);
      h += `<tr class="vq-row${found ? ' found' : ''}" data-item="${it.j}" tabindex="0"><td><strong>Q${it.j + 1}</strong> ${esc(ITEMS[it.j][0])}${ITEMS[it.j][2] ? ' <span class="vq-tag">reverse</span>' : ''}</td><td class="vq-area">${AREAS[ITEMS[it.j][1]]}</td><td>${f2(it.mean)}</td><td class="${it.r < 0.2 ? 'low' : ''}">${f2(it.r)}</td><td class="${it.aid > st.alpha + 0.0005 ? 'up' : ''}">${it.aid.toFixed(3)}</td></tr>`;
    });
    h += '</tbody></table></div>';
    // strongest pairs
    const pairs = [];
    for (let a = 0; a < J; a++) for (let b = a + 1; b < J; b++) if (S.screen.kept[a] && S.screen.kept[b]) pairs.push([a, b, itemCorrCache(a, b)]);
    pairs.sort((x, y) => y[2] - x[2]);
    h += `<details class="vq-pairs"${step === 2 ? ' open' : ''}><summary>Strongest item pairs (inter-item correlations)</summary><table><tbody>${pairs.slice(0, 5).map(([a, b, r]) => `<tr><td>Q${a + 1} and Q${b + 1}</td><td>${f2(r)}</td></tr>`).join('')}</tbody></table></details>`;
    if (step >= 3) h += `<div class="vq-next"><button class="btn btn-primary" id="vq-clinicdone">On to Judge</button></div>`;
    host.innerHTML = h + '</div>';
  }
  const pairCache = {};
  const itemCorrCache = (a, b) => { const k = a + '-' + b + '-' + S.screen.rev.join(''); return pairCache[k] != null ? pairCache[k] : (pairCache[k] = itemCorr(S.screen.rev, a, b)); };

  function judgeScreen(def) {
    const s = lv(def.n), d = def.judge[s.i];
    let h = levelHead(def, 'Judge') + `<div class="vq-layer"><div class="vq-layer-h"><strong>Judge</strong> · Decision ${s.i + 1} of ${def.judge.length}<span>There is rarely one perfect answer. Choose what you can defend.</span></div>`;
    h += say(d.who, d.prompt) + '<div class="vq-choices">';
    d.choices.forEach((c, k) => { const cls = local.pick == null ? '' : k === local.pick ? ' chosen' : ' dim'; h += `<button class="vq-choice${cls}" data-judge="${k}"${local.pick != null ? ' disabled' : ''}>${esc(c.label)}</button>`; });
    h += '</div>';
    if (local.pick != null) {
      const c = d.choices[local.pick];
      h += say(c.react[0], c.react[1]) + `<div class="vq-why j${c.pts}"><strong>${['Weak call', 'Defensible', 'Strong call'][c.pts]}.</strong> ${c.why}</div><div class="vq-next"><button class="btn btn-primary" id="vq-jnext">${s.i + 1 < def.judge.length ? 'Next decision' : 'On to Transfer'}</button></div>`;
    }
    host.innerHTML = h + '</div>';
  }

  function summaryScreen(def) {
    const s = lv(def.n), sc = levelScore(def.n);
    const part = (k, max) => `${(s[k].reduce((a, b) => a + b, 0)).toFixed(k === 'analyze' ? 1 : 0).replace('.0', '')} / ${max}`;
    const next = LEVELS[def.n];
    let h = levelHead(def, 'Done') + `<div class="vq-layer"><div class="vq-score"><div><span>Level score</span><strong>${sc} / 10</strong></div><div><span>Know</span><strong>${part('know', def.know.length)}</strong></div><div><span>Analyze</span><strong>${part('analyze', analyzeMax(def))}</strong></div><div><span>Judge</span><strong>${part('judge', 2 * def.judge.length)}</strong></div><div><span>Transfer</span><strong>${s.transfer.length ? part('transfer', def.transfer.length) : 'Skipped'}</strong></div></div>`;
    h += say('rahman', sc >= 8 ? 'Excellent work. The panel will like what you added to the argument.' : sc >= 5 ? 'Solid work. Look at the amber cards: Those are the questions the panel will ask.' : 'A rough day, but that’s what pilots are for. Replay the level any time to strengthen the argument.');
    h += `<div class="vq-sec">The argument now</div>${argumentMap(true)}<div class="vq-next"><button class="btn btn-outline-secondary" id="vq-replay">Replay this level</button> ${next ? `<button class="btn btn-primary" data-level="${next.n}">Go to Level ${next.n}</button>` : '<button class="btn btn-primary" id="vq-home">Back to all levels</button>'}</div>`;
    host.innerHTML = h + '</div>';
  }

  // ===================================================================
  // 7. Progress and events
  // ===================================================================
  function finishLevel(def) {
    const s = lv(def.n);
    S.cards = S.cards.filter((c) => c.level !== def.n).concat(def.cards().map((c) => ({ ...c, level: def.n })));
    s.done = true; s.stage = 'summary'; s.i = 0; save();
  }
  function advance(def) {
    const s = lv(def.n);
    const order = ['intro', ...LAYERS];
    const nextStage = order[order.indexOf(s.stage) + 1];
    local = {};
    if (!nextStage) { finishLevel(def); } else { s.stage = nextStage; s.i = 0; save(); }
    levelScreen();
  }
  function startLevel(n) {
    const s = lv(n);
    view = { screen: 'level', level: n }; local = {};
    if (s.done && s.stage === 'summary') { /* show summary */ }
    if (n === 2 && !S.screenL2) { S.screenL2 = { rev: SENT_REVERSE.slice(), kept: Array(J).fill(true) }; }
    save(); levelScreen();
  }
  function replay(n) {
    const def = LEVELS[n - 1];
    S.levels[n] = { stage: 'intro', i: 0, know: [], analyze: [], judge: [], transfer: [], done: false };
    if (n === 3) S.screen = { rev: SENT_REVERSE.slice(), kept: Array(J).fill(true) };
    S.cards = S.cards.filter((c) => c.level !== n);
    def.judge.forEach((d) => { delete S.choices[d.key]; });
    // a replay also clears later levels that depend on this one
    for (let m = n + 1; m <= LEVELS.length; m++) { delete S.levels[m]; S.cards = S.cards.filter((c) => c.level !== m); }
    save(); startLevel(n);
  }

  host.addEventListener('click', (e) => {
    const b = e.target.closest('button, tr.vq-row');
    if (!b) return;
    if (b.id !== 'vq-reset') local.armed = false;
    if (b.id === 'vq-begin') { S.name = (host.querySelector('#vq-name').value || '').trim(); S.started = true; save(); startLevel(1); return; }
    if (b.id === 'vq-home') { view = { screen: 'home' }; local = {}; home(); host.scrollIntoView({ block: 'start' }); return; }
    if (b.id === 'vq-reset') { if (!local.armed) { local.armed = true; home(); return; } S = blank(); local = {}; save(); home(); return; }
    if (b.dataset.level) { startLevel(+b.dataset.level); return; }
    const def = view.level && LEVELS[view.level - 1];
    if (!def) return;
    const s = lv(def.n);
    if (b.id === 'vq-go') { advance(def); return; }
    if (b.id === 'vq-replay') { replay(def.n); return; }
    if (b.dataset.opt != null && local.pick == null) {
      local.pick = +b.dataset.opt; const q = def[s.stage][s.i];
      s[s.stage][s.i] = local.pick === q.ans ? 1 : 0; save(); levelScreen(); return;
    }
    if (b.id === 'vq-qnext') { local = {}; if (s.i + 1 < def[s.stage].length) { s.i++; save(); levelScreen(); } else advance(def); return; }
    if (b.id === 'vq-skip') { s.transfer = []; local = {}; finishLevel(def); levelScreen(); return; }
    // analyze
    const task = def.analyze[s.i];
    if (b.dataset.apick != null && local.pick == null) { local.pick = +b.dataset.apick; s.analyze[s.i] = local.pick === val(task.ans) ? 1 : 0; save(); levelScreen(); return; }
    if (b.id === 'vq-check') {
      const v = parseFloat(host.querySelector('#vq-num').value); local.tries = (local.tries || 0) + 1;
      if (!isNaN(v) && Math.abs(v - task.answer()) <= task.tol) { local.done = true; local.val = v; local.msg = '✓'; s.analyze[s.i] = local.tries === 1 ? 1 : 0.5; save(); }
      else local.msg = isNaN(v) ? 'Enter a number.' : local.tries >= 3 ? `The answer is ${fmtA(task.answer())}. ${task.hint}` : 'Not quite. ' + task.hint;
      if (!local.done && local.tries >= 3 && !isNaN(v)) { local.done = true; local.val = fmtA(task.answer()); s.analyze[s.i] = 0; save(); }
      levelScreen(); return;
    }
    if (b.id === 'vq-classify') {
      host.querySelectorAll('select[data-crow]').forEach((sel) => { local.sel[+sel.dataset.crow] = sel.value === '' ? null : +sel.value; });
      local.score = task.rows.filter(([, ans], r) => local.sel[r] === ans).length; local.done = true;
      s.analyze[s.i] = local.score / task.rows.length; save(); levelScreen(); return;
    }
    if (b.id === 'vq-anext') { local = {}; if (s.i + 1 < def.analyze.length) { s.i++; save(); levelScreen(); } else advance(def); return; }
    if (b.classList && b.classList.contains('vq-row') && def.analyze[0].type === 'clinic') {
      const step = local.step || 0; if (step >= 3) return;
      const t = CLINIC[step], j = +b.dataset.item;
      local.tries = (local.tries || 0) + 1;
      if (j === t.ans || j === t.alt) {
        s.analyze[step] = local.tries === 1 ? 1 : 0.5;
        if (t.fix) t.fix();
        local.found = (local.found || []).concat(j); local.step = step + 1; local.tries = 0; local.msg = '✓ ' + t.ok; local.msgOk = true; save();
      } else { local.msg = local.tries >= 2 ? 'Not that one. ' + t.hint : 'Not that one. Look again.'; local.msgOk = false; }
      levelScreen(); return;
    }
    if (b.id === 'vq-clinicdone') { advance(def); return; }
    // judge
    if (b.dataset.judge != null && local.pick == null) {
      const d = def.judge[s.i], c = d.choices[+b.dataset.judge];
      local.pick = +b.dataset.judge; s.judge[s.i] = c.pts; S.choices[d.key] = local.pick;
      if (c.set != null) S.choices[d.key === 'length' ? 'length' : d.key] = c.set;
      (c.drop || []).forEach((j) => { S.screen.kept[j] = false; });
      save(); levelScreen(); return;
    }
    if (b.id === 'vq-jnext') { local = {}; if (s.i + 1 < def.judge.length) { s.i++; save(); levelScreen(); } else advance(def); }
  });
  host.addEventListener('change', (e) => {
    if (e.target.id === 'vq-citem') { local.citem = +e.target.value; levelScreen(true); }
  });
  host.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && e.target.id === 'vq-num') host.querySelector('#vq-check').click();
    if ((e.key === 'Enter' || e.key === ' ') && e.target.classList && e.target.classList.contains('vq-row')) { e.preventDefault(); e.target.click(); }
  });

  home();
})();
