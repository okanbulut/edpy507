// EDPY 507 explorables: CTT (test length, score bands, discrimination, attenuation,
// cut scores) and IRT (item curves, PCM, GRM, test building, DIF, CAT).
// Plain SVG, no libraries. Each widget is built inside a <div data-explore="...">.
(function () {
  const NS = 'http://www.w3.org/2000/svg';
  const BLUE = '#1F6FB5', ORANGE = '#D9822B', GREY = '#8A96A8', GRID = '#E3EDF6', INK = '#1E2A3B';
  const el = (tag, attrs, parent) => { const e = document.createElementNS(NS, tag); for (const k in attrs) e.setAttribute(k, attrs[k]); if (parent) parent.appendChild(e); return e; };
  const fmt = (x, d = 2) => (Math.abs(x) < 0.5 * 10 ** -d ? 0 : Number(x)).toFixed(d);

  function chart(host, W, H, xr, yr, xlab, ylab, xt, yt) {
    const m = { l: 52, r: 16, t: 14, b: 42 };
    const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, class: 'ex-svg', role: 'img' }, host);
    const X = v => m.l + (v - xr[0]) / (xr[1] - xr[0]) * (W - m.l - m.r);
    const Y = v => H - m.b - (v - yr[0]) / (yr[1] - yr[0]) * (H - m.t - m.b);
    yt.forEach(v => { el('line', { x1: m.l, x2: W - m.r, y1: Y(v), y2: Y(v), stroke: GRID }, svg); const t = el('text', { x: m.l - 8, y: Y(v) + 4, 'text-anchor': 'end', class: 'ex-tick' }, svg); t.textContent = v; });
    xt.forEach(v => { const t = el('text', { x: X(v), y: H - m.b + 18, 'text-anchor': 'middle', class: 'ex-tick' }, svg); t.textContent = v; });
    el('line', { x1: m.l, x2: W - m.r, y1: H - m.b, y2: H - m.b, stroke: '#9AA8BA' }, svg);
    const xl = el('text', { x: (m.l + W - m.r) / 2, y: H - 6, 'text-anchor': 'middle', class: 'ex-axis' }, svg); xl.textContent = xlab;
    const yl = el('text', { x: 14, y: (m.t + H - m.b) / 2, 'text-anchor': 'middle', class: 'ex-axis', transform: `rotate(-90 14 ${(m.t + H - m.b) / 2})` }, svg); yl.textContent = ylab;
    return { svg, X, Y, m, W, H };
  }
  function slider(host, label, min, max, step, val, onInput, fmtv) {
    const w = document.createElement('label'); w.className = 'ex-slider';
    const s = document.createElement('span'); s.className = 'ex-lab';
    const v = document.createElement('b');
    const i = document.createElement('input'); Object.assign(i, { type: 'range', min, max, step, value: val });
    i.setAttribute('aria-label', label);
    const upd = () => { v.textContent = fmtv ? fmtv(+i.value) : i.value; onInput(+i.value); };
    i.addEventListener('input', upd);
    s.textContent = label + ' '; s.appendChild(v); w.appendChild(s); w.appendChild(i); host.appendChild(w);
    return { input: i, refresh: upd };
  }
  function path(c, f, x0, x1, n = 160) { let d = ''; for (let k = 0; k <= n; k++) { const x = x0 + (x1 - x0) * k / n; d += (k ? 'L' : 'M') + c.X(x).toFixed(1) + ' ' + c.Y(f(x)).toFixed(1); } return d; }
  function hover(c, host, xr, read) {
    const g = el('g', { class: 'ex-hover', style: 'display:none' }, c.svg);
    const vl = el('line', { y1: c.m.t, y2: c.H - c.m.b, stroke: '#9AA8BA', 'stroke-dasharray': '3 3' }, g);
    const tip = document.createElement('div'); tip.className = 'ex-tip'; host.style.position = 'relative'; host.appendChild(tip);
    const move = e => {
      const r = c.svg.getBoundingClientRect(); const px = (e.clientX - r.left) / r.width * c.W;
      const x = xr[0] + (px - c.m.l) / (c.W - c.m.l - c.m.r) * (xr[1] - xr[0]);
      if (x < xr[0] || x > xr[1]) { out(); return; }
      g.style.display = ''; vl.setAttribute('x1', c.X(x)); vl.setAttribute('x2', c.X(x));
      tip.innerHTML = read(x); tip.style.display = 'block';
      tip.style.left = Math.min(r.width - 170, Math.max(0, (e.clientX - r.left) + 12)) + 'px'; tip.style.top = (c.svg.getBoundingClientRect().top - host.getBoundingClientRect().top + 8) + 'px';
    };
    const out = () => { g.style.display = 'none'; tip.style.display = 'none'; };
    c.svg.addEventListener('pointermove', move); c.svg.addEventListener('pointerleave', out);
  }

  // ---- 1. Item characteristic curve and information -----------------------
  function icc(host) {
    const ctl = document.createElement('div'); ctl.className = 'ex-controls'; host.appendChild(ctl);
    const row = document.createElement('div'); row.className = 'ex-two'; host.appendChild(row);
    const h1 = document.createElement('div'), h2 = document.createElement('div'); row.append(h1, h2);
    const t1 = document.createElement('div'); t1.className = 'ex-ctitle'; t1.textContent = 'Item characteristic curve'; h1.appendChild(t1);
    const t2 = document.createElement('div'); t2.className = 'ex-ctitle'; t2.textContent = 'Item information'; h2.appendChild(t2);
    const xr = [-4, 4], xt = [-4, -2, 0, 2, 4];
    const c1 = chart(h1, 420, 280, xr, [0, 1], 'θ (trait level)', 'P(correct)', xt, [0, 0.25, 0.5, 0.75, 1]);
    const c2 = chart(h2, 420, 280, xr, [0, 2.4], 'θ (trait level)', 'Information', xt, [0, 0.6, 1.2, 1.8, 2.4]);
    const P = (t, a, b, c) => c + (1 - c) / (1 + Math.exp(-a * (t - b)));
    const I = (t, a, b, c) => { const p = P(t, a, b, c); return a * a * ((p - c) ** 2 / (1 - c) ** 2) * ((1 - p) / p); };
    const ref1 = el('path', { d: path(c1, t => P(t, 1, 0, 0), -4, 4), fill: 'none', stroke: GREY, 'stroke-width': 2, 'stroke-dasharray': '5 4' }, c1.svg);
    const ref2 = el('path', { d: path(c2, t => I(t, 1, 0, 0), -4, 4), fill: 'none', stroke: GREY, 'stroke-width': 2, 'stroke-dasharray': '5 4' }, c2.svg);
    const p1 = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c1.svg);
    const p2 = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c2.svg);
    const bdot = el('circle', { r: 5, fill: BLUE, stroke: '#fff', 'stroke-width': 2 }, c1.svg);
    const cline = el('line', { stroke: ORANGE, 'stroke-width': 1.5, 'stroke-dasharray': '2 3' }, c1.svg);
    const legend = document.createElement('div'); legend.className = 'ex-legend';
    legend.innerHTML = `<span><i style="background:${BLUE}"></i>Your item</span><span><i class="dash"></i>Reference item (a = 1, b = 0, c = 0)</span><span><i style="background:${ORANGE}"></i>Lower asymptote c</span>`;
    host.appendChild(legend);
    const out = document.createElement('p'); out.className = 'ex-readout'; host.appendChild(out);
    const s = { a: 1.2, b: 0.5, c: 0.15 };
    const draw = () => {
      const { a, b, c } = s;
      p1.setAttribute('d', path(c1, t => P(t, a, b, c), -4, 4));
      p2.setAttribute('d', path(c2, t => Math.min(2.4, I(t, a, b, c)), -4, 4));
      bdot.setAttribute('cx', c1.X(b)); bdot.setAttribute('cy', c1.Y(P(b, a, b, c)));
      cline.setAttribute('x1', c1.X(-4)); cline.setAttribute('x2', c1.X(4)); cline.setAttribute('y1', c1.Y(c)); cline.setAttribute('y2', c1.Y(c));
      let best = -4, bi = 0; for (let t = -4; t <= 4; t += 0.01) { const v = I(t, a, b, c); if (v > bi) { bi = v; best = t; } }
      out.innerHTML = `At θ = b = ${fmt(b, 1)}, the chance of a correct answer is <b>${fmt((1 + c) / 2)}</b>. ` +
        `The item measures best at θ = <b>${fmt(best, 1)}</b>, where its information is ${fmt(bi)} (standard error ${fmt(1 / Math.sqrt(bi))} if it were the only item). ` +
        (c > 0 ? 'With guessing, the peak moves slightly above b and gets lower.' : 'With no guessing, the peak sits exactly at b.');
    };
    slider(ctl, 'Discrimination a', 0.2, 3, 0.1, s.a, v => { s.a = v; draw(); }, v => fmt(v, 1)).refresh();
    slider(ctl, 'Difficulty b', -3, 3, 0.1, s.b, v => { s.b = v; draw(); }, v => fmt(v, 1)).refresh();
    slider(ctl, 'Lower asymptote c', 0, 0.4, 0.01, s.c, v => { s.c = v; draw(); }).refresh();
    hover(c1, h1, xr, x => `θ = ${fmt(x, 1)}<br>Your item: <b>${fmt(P(x, s.a, s.b, s.c))}</b><br>Reference: ${fmt(P(x, 1, 0, 0))}`);
    hover(c2, h2, xr, x => `θ = ${fmt(x, 1)}<br>Your item: <b>${fmt(I(x, s.a, s.b, s.c))}</b><br>Reference: ${fmt(I(x, 1, 0, 0))}`);
  }

  // ---- 2. Reliability, SEM and the score band -----------------------------
  function sem(host) {
    const ctl = document.createElement('div'); ctl.className = 'ex-controls'; host.appendChild(ctl);
    const W = 620, H = 170, lo = 0, hi = 100;
    const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, class: 'ex-svg', role: 'img' }, host);
    const X = v => 40 + (v - lo) / (hi - lo) * (W - 80);
    for (let v = 0; v <= 100; v += 10) { el('line', { x1: X(v), x2: X(v), y1: 112, y2: 118, stroke: '#9AA8BA' }, svg); const t = el('text', { x: X(v), y: 136, 'text-anchor': 'middle', class: 'ex-tick' }, svg); t.textContent = v; }
    el('line', { x1: X(0), x2: X(100), y1: 112, y2: 112, stroke: '#9AA8BA' }, svg);
    const ax = el('text', { x: W / 2, y: 162, 'text-anchor': 'middle', class: 'ex-axis' }, svg); ax.textContent = 'Test score (0 to 100)';
    const mk = (y, col, name) => {
      const band = el('rect', { y: y - 9, height: 18, rx: 4, fill: col, opacity: 0.22 }, svg);
      const dot = el('circle', { cy: y, r: 6, fill: col, stroke: '#fff', 'stroke-width': 2 }, svg);
      const lab = el('text', { y: y - 14, class: 'ex-lab-svg' }, svg);
      return { band, dot, lab, name };
    };
    const A = mk(40, BLUE, 'Ana'), B = mk(86, ORANGE, 'Ben');
    const out = document.createElement('p'); out.className = 'ex-readout'; host.appendChild(out);
    const s = { rel: 0.8, sd: 12, ana: 62, ben: 70 };
    const draw = () => {
      const S = s.sd * Math.sqrt(1 - s.rel), z = 1.96;
      [[A, s.ana], [B, s.ben]].forEach(([o, x]) => {
        const l = Math.max(0, x - z * S), u = Math.min(100, x + z * S);
        o.band.setAttribute('x', X(l)); o.band.setAttribute('width', X(u) - X(l));
        o.dot.setAttribute('cx', X(x)); o.lab.setAttribute('x', X(l));
        o.lab.textContent = `${o.name}: ${x} (95% band ${fmt(l, 1)} to ${fmt(u, 1)})`;
      });
      const overlap = Math.abs(s.ana - s.ben) < 2 * z * S;
      out.innerHTML = `SEM = SD × √(1 − reliability) = ${s.sd} × √${fmt(1 - s.rel)} = <b>${fmt(S)}</b> points. ` +
        (overlap ? `The two bands overlap, so this test <b>cannot clearly tell Ana and Ben apart</b>.` : `The bands don't overlap, so the difference between Ana and Ben is <b>larger than the measurement error</b>.`) +
        ` The bands stop overlapping once two scores are more than ${fmt(2 * z * S, 1)} points apart.`;
    };
    slider(ctl, 'Reliability', 0.5, 0.98, 0.01, s.rel, v => { s.rel = v; draw(); }).refresh();
    slider(ctl, 'Score SD', 4, 20, 1, s.sd, v => { s.sd = v; draw(); }).refresh();
    slider(ctl, "Ana's score", 0, 100, 1, s.ana, v => { s.ana = v; draw(); }).refresh();
    slider(ctl, "Ben's score", 0, 100, 1, s.ben, v => { s.ben = v; draw(); }).refresh();
  }

  // ---- 3. Cut score, pass rate and classification errors -------------------
  function cut(host) {
    const ctl = document.createElement('div'); ctl.className = 'ex-controls'; host.appendChild(ctl);
    const xr = [-3.5, 3.5];
    const c = chart(host, 580, 260, xr, [0, 0.45], 'Observed score (z units)', 'Density', [-3, -2, -1, 0, 1, 2, 3], [0, 0.1, 0.2, 0.3, 0.4]);
    const phi = x => Math.exp(-x * x / 2) / Math.sqrt(2 * Math.PI);
    const Phi = x => { const t = 1 / (1 + 0.2316419 * Math.abs(x)); const d = phi(x) * t * (0.319381530 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429)))); return x >= 0 ? 1 - d : d; };
    // bivariate normal P(X>a, Y>b) with correlation r (Drezner-Wesolowsky style numeric integration)
    const above = (a, b, r) => { let s = 0, n = 400; for (let k = 0; k < n; k++) { const x = a + (k + 0.5) * (8 / n); const w = phi(x) * (8 / n); s += w * (1 - Phi((b - r * x) / Math.sqrt(1 - r * r))); } return s; };
    const fail = el('path', { fill: ORANGE, opacity: 0.25 }, c.svg);
    const pass = el('path', { fill: BLUE, opacity: 0.25 }, c.svg);
    el('path', { d: path(c, phi, -3.5, 3.5), fill: 'none', stroke: INK, 'stroke-width': 2 }, c.svg);
    const cl = el('line', { y1: c.m.t, y2: c.H - c.m.b, stroke: INK, 'stroke-width': 2 }, c.svg);
    const ct = el('text', { y: c.m.t + 12, class: 'ex-lab-svg' }, c.svg);
    const pl = el('text', { y: 195, class: 'ex-lab-svg', fill: BLUE }, c.svg);
    const fl = el('text', { y: 195, class: 'ex-lab-svg', 'text-anchor': 'end' }, c.svg);
    const tbl = document.createElement('div'); tbl.className = 'ex-table'; host.appendChild(tbl);
    const out = document.createElement('p'); out.className = 'ex-readout'; host.appendChild(out);
    const s = { cut: 0.3, rel: 0.85 };
    const area = (x0, x1) => { let d = `M${c.X(x0)} ${c.Y(0)}`; for (let k = 0; k <= 80; k++) { const x = x0 + (x1 - x0) * k / 80; d += `L${c.X(x).toFixed(1)} ${c.Y(phi(x)).toFixed(1)}`; } return d + `L${c.X(x1)} ${c.Y(0)}Z`; };
    const draw = () => {
      const k = s.cut, r = Math.sqrt(s.rel);
      fail.setAttribute('d', area(-3.5, k)); pass.setAttribute('d', area(k, 3.5));
      cl.setAttribute('x1', c.X(k)); cl.setAttribute('x2', c.X(k)); ct.setAttribute('x', c.X(k) + 6); ct.textContent = `Cut = ${fmt(k)}`;
      const pr = 1 - Phi(k);
      pl.setAttribute('x', c.X(Math.min(3, k + 0.25))); pl.textContent = `Pass ${fmt(100 * pr, 0)}%`;
      fl.setAttribute('x', c.X(Math.max(-3, k - 0.25))); fl.textContent = `Fail ${fmt(100 * (1 - pr), 0)}%`;
      // true score T and observed X correlate sqrt(rel); both standardized
      const bothPass = above(k, k, r), truePass = 1 - Phi(k);
      const falsePass = pr - bothPass, falseFail = truePass - bothPass;
      const acc = 1 - falsePass - falseFail;
      tbl.innerHTML = `<table><thead><tr><th></th><th>Truly above the cut</th><th>Truly below the cut</th></tr></thead><tbody>
        <tr><th>Observed pass</th><td>${fmt(100 * bothPass, 1)}%</td><td class="bad">${fmt(100 * falsePass, 1)}% <small>false pass</small></td></tr>
        <tr><th>Observed fail</th><td class="bad">${fmt(100 * falseFail, 1)}% <small>false fail</small></td><td>${fmt(100 * (1 - pr - falseFail), 1)}%</td></tr></tbody></table>`;
      out.innerHTML = `With reliability ${fmt(s.rel)}, about <b>${fmt(100 * acc, 0)}%</b> of people are classified correctly. The errors pile up near the cut: Move the cut to where most people are (near 0) and watch them grow.`;
    };
    slider(ctl, 'Cut score', -2.5, 2.5, 0.05, s.cut, v => { s.cut = v; draw(); }).refresh();
    slider(ctl, 'Reliability', 0.5, 0.98, 0.01, s.rel, v => { s.rel = v; draw(); }).refresh();
    hover(c, host, xr, x => `Score ${fmt(x, 1)}<br>${fmt(100 * (1 - Phi(x)), 0)}% score higher`);
  }

  // ---- Shared bits for the newer explorables -----------------------------
  const CAT4 = [BLUE, ORANGE, '#2E9E8F', '#8E5BB5'];
  const div = (cls, parent, html) => { const e = document.createElement('div'); if (cls) e.className = cls; if (html !== undefined) e.innerHTML = html; if (parent) parent.appendChild(e); return e; };
  const button = (label, parent, on, cls = 'btn btn-sm btn-outline-primary') => { const b = document.createElement('button'); b.type = 'button'; b.className = cls; b.textContent = label; b.addEventListener('click', on); parent.appendChild(b); return b; };
  const legendRow = (parent, items) => div('ex-legend', parent, items.map(([col, lab, dash]) => `<span><i${dash ? ' class="dash"' : ''} style="${dash ? (col ? '--c:' + col : '') : 'background:' + col}"></i>${lab}</span>`).join(''));
  const rngOf = seed => { let s = seed >>> 0; const u = () => { s = (s + 0x6D2B79F5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; const n = () => Math.sqrt(-2 * Math.log(u() + 1e-12)) * Math.cos(2 * Math.PI * u()); return { u, n }; };
  const logit = x => 1 / (1 + Math.exp(-x));
  const twoPanel = host => { const row = div('ex-two', host); return [div('', row), div('', row)]; };
  const ctitle = (h, t) => div('ex-ctitle', h, t);
  const label = (c, x, y, text, col, anchor = 'start') => { const t = el('text', { x, y, class: 'ex-lab-svg', fill: col || INK, 'text-anchor': anchor }, c.svg); t.textContent = text; return t; };
  const corr = (x, y) => { const n = x.length; let mx = 0, my = 0; for (let i = 0; i < n; i++) { mx += x[i]; my += y[i]; } mx /= n; my /= n; let sxy = 0, sxx = 0, syy = 0; for (let i = 0; i < n; i++) { const a = x[i] - mx, b = y[i] - my; sxy += a * b; sxx += a * a; syy += b * b; } return sxx && syy ? sxy / Math.sqrt(sxx * syy) : 0; };

  // ---- Test length: Spearman-Brown -----------------------------------------
  function length(host) {
    const ctl = div('ex-controls', host);
    const c = chart(host, 580, 270, [0, 100], [0, 1], 'Number of items', 'Reliability', [0, 20, 40, 60, 80, 100], [0, 0.25, 0.5, 0.75, 1]);
    const tline = el('line', { stroke: ORANGE, 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }, c.svg);
    const tlab = el('text', { class: 'ex-lab-svg', fill: INK }, c.svg);
    const curve = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c.svg);
    const d0 = el('circle', { r: 6, fill: '#fff', stroke: BLUE, 'stroke-width': 2.5 }, c.svg);
    const d1 = el('circle', { r: 6, fill: BLUE, stroke: '#fff', 'stroke-width': 2 }, c.svg);
    legendRow(host, [[BLUE, 'Predicted reliability'], [ORANGE, 'Target', true]]);
    const out = div('ex-readout', host);
    const s = { k0: 10, r0: 0.7, k: 20, target: 0.9 };
    const sb = (r, f) => f * r / (1 + (f - 1) * r);
    const draw = () => {
      curve.setAttribute('d', path(c, k => sb(s.r0, k / s.k0), 1, 100));
      d0.setAttribute('cx', c.X(s.k0)); d0.setAttribute('cy', c.Y(s.r0));
      const r1 = sb(s.r0, s.k / s.k0); d1.setAttribute('cx', c.X(s.k)); d1.setAttribute('cy', c.Y(r1));
      tline.setAttribute('x1', c.X(0)); tline.setAttribute('x2', c.X(100)); tline.setAttribute('y1', c.Y(s.target)); tline.setAttribute('y2', c.Y(s.target));
      tlab.setAttribute('x', c.X(1)); tlab.setAttribute('y', c.Y(s.target) - 6); tlab.textContent = `Target ${fmt(s.target)}`;
      const need = Math.ceil(s.k0 * s.target * (1 - s.r0) / (s.r0 * (1 - s.target)));
      const sem0 = Math.sqrt(1 - s.r0), sem1 = Math.sqrt(1 - r1);
      out.innerHTML = `Going from ${s.k0} to <b>${s.k}</b> items changes reliability from ${fmt(s.r0)} to <b>${fmt(r1)}</b>, and the SEM from ${fmt(sem0)} to ${fmt(sem1)} SD units. ` +
        `To reach ${fmt(s.target)} you need about <b>${need}</b> items` + (need > 100 ? ' (off the chart)' : '') + `. Each added item buys less than the one before: The curve flattens.`;
    };
    slider(ctl, 'Items now', 2, 40, 1, s.k0, v => { s.k0 = v; draw(); }).refresh();
    slider(ctl, 'Reliability now', 0.3, 0.95, 0.01, s.r0, v => { s.r0 = v; draw(); }).refresh();
    slider(ctl, 'New number of items', 1, 100, 1, s.k, v => { s.k = v; draw(); }).refresh();
    slider(ctl, 'Target reliability', 0.6, 0.97, 0.01, s.target, v => { s.target = v; draw(); }).refresh();
    hover(c, host, [1, 100], k => `${Math.round(k)} items<br>Reliability <b>${fmt(sb(s.r0, Math.round(k) / s.k0))}</b>`);
  }

  // ---- Item discrimination: the item-rest scatter ---------------------------
  function discrim(host) {
    const ctl = div('ex-controls', host);
    const N = 300, K = 19, R = rngOf(31);
    const th = [], rest = [], u = [];
    for (let i = 0; i < N; i++) {
      const t = R.n(); th.push(t); let r = 0;
      for (let j = 0; j < K; j++) { const b = -1.8 + 3.6 * j / (K - 1); if (R.u() < logit(1.3 * (t - b))) r++; }
      rest.push(r); u.push(R.u());
    }
    const jit = th.map(() => (R.u() - 0.5) * 0.5), jy = th.map(() => (R.u() - 0.5) * 0.16);
    const c = chart(host, 580, 270, [-0.5, 19.5], [-0.15, 1.15], 'Rest score (the other 19 items)', 'Item score', [0, 5, 10, 15, 19], [0, 0.25, 0.5, 0.75, 1]);
    const dots = th.map(() => el('circle', { r: 2.6, opacity: 0.45 }, c.svg));
    const line = el('path', { fill: 'none', stroke: ORANGE, 'stroke-width': 2.5 }, c.svg);
    legendRow(host, [[BLUE, 'One person (right = 1, wrong = 0)'], [ORANGE, 'Proportion right at each rest score']]);
    const out = div('ex-readout', host);
    const s = { a: 1.2, b: 0 };
    const draw = () => {
      const x = th.map((t, i) => (u[i] < logit(s.a * (t - s.b)) ? 1 : 0));
      dots.forEach((d, i) => { d.setAttribute('cx', c.X(rest[i] + jit[i])); d.setAttribute('cy', c.Y(x[i] + jy[i])); d.setAttribute('fill', x[i] ? BLUE : GREY); });
      let dd = '', first = true;
      for (let r = 0; r <= K; r++) { const idx = rest.map((v, i) => v === r ? i : -1).filter(i => i >= 0); if (idx.length < 4) continue; const p = idx.reduce((a, i) => a + x[i], 0) / idx.length; dd += (first ? 'M' : 'L') + c.X(r) + ' ' + c.Y(p); first = false; }
      line.setAttribute('d', dd);
      const p = x.reduce((a, v) => a + v, 0) / N, rir = corr(x, rest);
      const verdict = rir < 0 ? 'The correlation is <b>negative</b>: People who do well on the rest of the test get this item wrong. Check the key: This is what a miskeyed item looks like.'
        : rir < 0.2 ? 'Below .20, the item <b>barely separates</b> strong and weak test takers. Rewrite it or drop it.'
        : rir < 0.3 ? 'Between .20 and .30: <b>Acceptable</b>, but worth a second look.' : 'Above .30: The item <b>separates people well</b>.';
      out.innerHTML = `Difficulty (proportion right) p = <b>${fmt(p)}</b>. Item-rest correlation = <b>${fmt(rir)}</b>. ${verdict}`;
    };
    slider(ctl, 'How well the item separates strong and weak test takers', -1.5, 2.5, 0.1, s.a, v => { s.a = v; draw(); }, v => (v < -0.05 ? 'Backwards (miskeyed)' : v < 0.05 ? 'Not at all' : v < 0.6 ? 'Weakly' : v < 1.6 ? 'Well' : 'Very sharply')).refresh();
    slider(ctl, 'How hard the item is', -2.5, 2.5, 0.1, s.b, v => { s.b = v; draw(); }, v => (v < -1.5 ? 'Very easy' : v < -0.5 ? 'Easy' : v <= 0.5 ? 'Medium' : v <= 1.5 ? 'Hard' : 'Very hard')).refresh();
  }

  // ---- Attenuation: unreliable scores hide a real relationship --------------
  function atten(host) {
    const ctl = div('ex-controls', host);
    const [h1, h2] = twoPanel(host); ctitle(h1, 'True scores'); ctitle(h2, 'Observed scores (with measurement error)');
    const R = rngOf(77), N = 250, z1 = [], z2 = [], e1 = [], e2 = [];
    for (let i = 0; i < N; i++) { z1.push(R.n()); z2.push(R.n()); e1.push(R.n()); e2.push(R.n()); }
    const lim = [-3.5, 3.5], tk = [-3, -1.5, 0, 1.5, 3];
    const c1 = chart(h1, 420, 300, lim, lim, 'Test X', 'Criterion Y', tk, tk), c2 = chart(h2, 420, 300, lim, lim, 'Test X', 'Criterion Y', tk, tk);
    const d1 = z1.map(() => el('circle', { r: 2.4, fill: BLUE, opacity: 0.5 }, c1.svg)), d2 = z1.map(() => el('circle', { r: 2.4, fill: ORANGE, opacity: 0.55 }, c2.svg));
    const out = div('ex-readout', host);
    const s = { rho: 0.6, rx: 0.7, ry: 0.6 };
    const draw = () => {
      const tx = [], ty = [], ox = [], oy = [];
      for (let i = 0; i < N; i++) {
        const a = z1[i], b = s.rho * z1[i] + Math.sqrt(1 - s.rho * s.rho) * z2[i];
        tx.push(a); ty.push(b);
        ox.push(Math.sqrt(s.rx) * a + Math.sqrt(1 - s.rx) * e1[i]); oy.push(Math.sqrt(s.ry) * b + Math.sqrt(1 - s.ry) * e2[i]);
      }
      d1.forEach((d, i) => { d.setAttribute('cx', c1.X(Math.max(-3.4, Math.min(3.4, tx[i])))); d.setAttribute('cy', c1.Y(Math.max(-3.4, Math.min(3.4, ty[i])))); });
      d2.forEach((d, i) => { d.setAttribute('cx', c2.X(Math.max(-3.4, Math.min(3.4, ox[i])))); d.setAttribute('cy', c2.Y(Math.max(-3.4, Math.min(3.4, oy[i])))); });
      const obs = s.rho * Math.sqrt(s.rx * s.ry);
      out.innerHTML = `True correlation ${fmt(s.rho)}. Expected observed correlation = ${fmt(s.rho)} × √(${fmt(s.rx)} × ${fmt(s.ry)}) = <b>${fmt(obs)}</b> (in this sample of ${N}: ${fmt(corr(ox, oy))}). ` +
        `Measurement error <b>hides ${fmt(100 * (1 - obs / s.rho), 0)}%</b> of the relationship. The correction for attenuation runs this backwards: ${fmt(obs)} / √(${fmt(s.rx)} × ${fmt(s.ry)}) = ${fmt(s.rho)}.`;
    };
    slider(ctl, 'True correlation', 0, 0.95, 0.01, s.rho, v => { s.rho = v; draw(); }).refresh();
    slider(ctl, 'Reliability of X', 0.3, 1, 0.01, s.rx, v => { s.rx = v; draw(); }).refresh();
    slider(ctl, 'Reliability of Y', 0.3, 1, 0.01, s.ry, v => { s.ry = v; draw(); }).refresh();
  }

  // ---- Partial credit model: adjacent categories ---------------------------
  function pcm(host) {
    const ctl = div('ex-controls', host);
    const xr = [-4, 4], xt = [-4, -2, 0, 2, 4];
    const c = chart(host, 620, 300, xr, [0, 1], 'θ (trait level)', 'Probability of the category', xt, [0, 0.25, 0.5, 0.75, 1]);
    const vls = [0, 1, 2].map(() => el('line', { stroke: '#9AA8BA', 'stroke-dasharray': '4 4' }, c.svg));
    const crs = [0, 1, 2].map(() => el('circle', { r: 5.5, fill: '#fff', stroke: INK, 'stroke-width': 2 }, c.svg));
    const dl = [0, 1, 2].map(() => el('text', { class: 'ex-lab-svg', 'text-anchor': 'middle' }, c.svg));
    const curves = CAT4.map(col => el('path', { fill: 'none', stroke: col, 'stroke-width': 2.5 }, c.svg));
    const cl = CAT4.map((col, k) => el('text', { class: 'ex-lab-svg', fill: col, 'text-anchor': 'middle' }, c.svg));
    legendRow(host, CAT4.map((col, k) => [col, `Score ${k}`]));
    const out = div('ex-readout', host);
    const s = { d: [-1.5, 0, 1.5] };
    const probs = t => { const num = [1]; let acc = 0; for (let k = 0; k < 3; k++) { acc += t - s.d[k]; num.push(Math.exp(acc)); } const z = num.reduce((a, b) => a + b, 0); return num.map(v => v / z); };
    const draw = () => {
      curves.forEach((p, k) => p.setAttribute('d', path(c, t => probs(t)[k], -4, 4)));
      CAT4.forEach((_, k) => { let best = -4, bv = -1; for (let t = -4; t <= 4; t += 0.02) { const v = probs(t)[k]; if (v > bv) { bv = v; best = t; } } cl[k].setAttribute('x', c.X(Math.max(-3.6, Math.min(3.6, best)))); cl[k].setAttribute('y', c.Y(bv) - 8); cl[k].textContent = k; });
      s.d.forEach((d, k) => {
        const y = probs(d)[k];
        vls[k].setAttribute('x1', c.X(d)); vls[k].setAttribute('x2', c.X(d)); vls[k].setAttribute('y1', c.Y(0)); vls[k].setAttribute('y2', c.Y(y));
        crs[k].setAttribute('cx', c.X(d)); crs[k].setAttribute('cy', c.Y(y));
        dl[k].setAttribute('x', c.X(d)); dl[k].setAttribute('y', c.Y(0) - 6); dl[k].textContent = `δ${k + 1}`;
      });
      const ordered = s.d[0] < s.d[1] && s.d[1] < s.d[2];
      out.innerHTML = `Each circle is where two <b>neighbouring</b> categories cross: Curve ${0} meets curve 1 at δ1 = ${fmt(s.d[0], 1)}, curve 1 meets curve 2 at δ2 = ${fmt(s.d[1], 1)}, and curve 2 meets curve 3 at δ3 = ${fmt(s.d[2], 1)}. ` +
        `At a step difficulty, a person is equally likely to be in either of the two categories it joins. ` +
        (ordered ? 'The steps are in order, so every category is the most likely one somewhere on the scale.'
          : '<b>The steps are out of order</b> (disordered thresholds): Look for a category that is never the most likely one. In practice that is a reason to merge it with a neighbour.');
    };
    s.d.forEach((v, k) => slider(ctl, `Step difficulty δ${k + 1} (score ${k} to ${k + 1})`, -3, 3, 0.1, v, x => { s.d[k] = x; draw(); }, x => fmt(x, 1)).refresh());
    hover(c, host, xr, t => { const p = probs(t); return `θ = ${fmt(t, 1)}<br>` + p.map((v, k) => `Score ${k}: <b>${fmt(v)}</b>`).join('<br>'); });
  }

  // ---- Graded response model: cumulative boundaries ------------------------
  function grm(host) {
    const ctl = div('ex-controls', host);
    const [h1, h2] = twoPanel(host);
    ctitle(h1, 'Step 1: Boundary curves, P(score k or higher)'); ctitle(h2, 'Step 2: Category curves, by subtraction');
    const xr = [-4, 4], xt = [-4, -2, 0, 2, 4], yt = [0, 0.25, 0.5, 0.75, 1];
    const c1 = chart(h1, 420, 300, xr, [0, 1], 'θ (trait level)', 'P(score k or higher)', xt, yt);
    const c2 = chart(h2, 420, 300, xr, [0, 1], 'θ (trait level)', 'P(score = k)', xt, yt);
    el('line', { x1: c1.X(-4), x2: c1.X(4), y1: c1.Y(0.5), y2: c1.Y(0.5), stroke: '#9AA8BA', 'stroke-dasharray': '3 4' }, c1.svg);
    const BC = [ORANGE, '#2E9E8F', '#8E5BB5'];
    const probe1 = el('line', { stroke: INK, 'stroke-width': 1.5 }, c1.svg), probe2 = el('line', { stroke: INK, 'stroke-width': 1.5 }, c2.svg);
    const bc = BC.map(col => el('path', { fill: 'none', stroke: col, 'stroke-width': 2.5 }, c1.svg));
    const bdots = BC.map(col => el('circle', { r: 5.5, fill: col, stroke: '#fff', 'stroke-width': 2 }, c1.svg));
    const blab = BC.map(col => el('text', { class: 'ex-lab-svg', fill: INK }, c1.svg));
    const cc = CAT4.map(col => el('path', { fill: 'none', stroke: col, 'stroke-width': 2.5 }, c2.svg));
    const clab = CAT4.map(col => el('text', { class: 'ex-lab-svg', fill: col, 'text-anchor': 'middle' }, c2.svg));
    legendRow(h1, BC.map((col, k) => [col, `${k + 2} or higher`]));
    legendRow(h2, CAT4.map((col, k) => [col, `Score ${k + 1}`]));
    const bar = div('grm-bar', host); const out = div('ex-readout', host);
    const s = { a: 1.5, b: [-1.5, 0, 1.2], t: 0.5 };
    const star = (t, k) => logit(s.a * (t - s.b[k]));               // P(X >= k+2)
    const cat = t => { const P = [1, star(t, 0), star(t, 1), star(t, 2), 0]; return [0, 1, 2, 3].map(k => P[k] - P[k + 1]); };
    const draw = () => {
      bc.forEach((p, k) => p.setAttribute('d', path(c1, t => star(t, k), -4, 4)));
      bdots.forEach((d, k) => { d.setAttribute('cx', c1.X(s.b[k])); d.setAttribute('cy', c1.Y(0.5)); });
      blab.forEach((l, k) => { l.setAttribute('x', c1.X(s.b[k]) + 7); l.setAttribute('y', c1.Y(0.5) + 16 + 13 * k); l.textContent = `b${k + 1} = ${fmt(s.b[k], 1)}`; });
      cc.forEach((p, k) => p.setAttribute('d', path(c2, t => cat(t)[k], -4, 4)));
      CAT4.forEach((_, k) => { let best = -4, bv = -1; for (let t = -4; t <= 4; t += 0.02) { const v = cat(t)[k]; if (v > bv) { bv = v; best = t; } } clab[k].setAttribute('x', c2.X(Math.max(-3.6, Math.min(3.6, best)))); clab[k].setAttribute('y', c2.Y(bv) - 8); clab[k].textContent = k + 1; });
      [[probe1, c1], [probe2, c2]].forEach(([l, c]) => { l.setAttribute('x1', c.X(s.t)); l.setAttribute('x2', c.X(s.t)); l.setAttribute('y1', c.Y(0)); l.setAttribute('y2', c.Y(1)); });
      const P = [1, star(s.t, 0), star(s.t, 1), star(s.t, 2), 0], q = cat(s.t);
      bar.innerHTML = `<div class="grm-title">At θ = ${fmt(s.t, 1)} (the black line), one person's chances add up to 1:</div><div class="grm-stack">` +
        q.map((v, k) => `<span style="flex:${Math.max(v, 0.0001)};background:${CAT4[k]}" title="Score ${k + 1}: ${fmt(v)}">${v > 0.07 ? (k + 1) : ''}</span>`).join('') + '</div>' +
        `<table class="grm-table"><tbody>` + q.map((v, k) => `<tr><td><i style="background:${CAT4[k]}"></i>P(score = ${k + 1})</td><td>= ${k === 0 ? '1' : `P(${k + 1} or higher)`} − ${k === 3 ? '0' : `P(${k + 2} or higher)`}</td><td>= ${fmt(P[k])} − ${fmt(P[k + 1])}</td><td><b>${fmt(v)}</b></td></tr>`).join('') + '</tbody></table>';
      out.innerHTML = `In the GRM, each threshold b<sub>k</sub> splits the scale in two: "this category or higher" against everything below. b1 = ${fmt(s.b[0], 1)} is where a person has a 50% chance of scoring <b>2 or higher</b> (instead of 1); b2 = ${fmt(s.b[1], 1)} is the 50% point for <b>3 or higher</b> (instead of 1 or 2), and b3 = ${fmt(s.b[2], 1)} for <b>4</b> (instead of 1 to 3). ` +
        `A threshold is <b>not</b> where two category curves cross, as it is in the partial credit model: The category curves come from subtracting neighbouring boundary curves.`;
    };
    slider(ctl, 'Discrimination a (all boundaries)', 0.4, 3, 0.1, s.a, v => { s.a = v; draw(); }, v => fmt(v, 1)).refresh();
    const bs = [];
    s.b.forEach((v, k) => bs.push(slider(ctl, `Threshold b${k + 1} (${k + 2} or higher)`, -3, 3, 0.1, v, x => {
      s.b[k] = x;
      // keep b1 < b2 < b3, as the model requires
      for (let j = k + 1; j < 3; j++) if (s.b[j] < s.b[j - 1] + 0.1) { s.b[j] = Math.min(3, s.b[j - 1] + 0.1); if (bs[j]) bs[j].input.value = s.b[j]; }
      for (let j = k - 1; j >= 0; j--) if (s.b[j] > s.b[j + 1] - 0.1) { s.b[j] = Math.max(-3, s.b[j + 1] - 0.1); if (bs[j]) bs[j].input.value = s.b[j]; }
      bs.forEach((b, j) => { if (b && j !== k) b.input.previousSibling.querySelector('b').textContent = fmt(s.b[j], 1); });
      draw();
    }, x => fmt(x, 1))));
    bs.forEach(b => b.refresh());
    slider(ctl, 'θ for the stacked bar', -3.5, 3.5, 0.1, s.t, v => { s.t = v; draw(); }, v => fmt(v, 1)).refresh();
    hover(c1, h1, xr, t => `θ = ${fmt(t, 1)}<br>` + [0, 1, 2].map(k => `${k + 2} or higher: <b>${fmt(star(t, k))}</b>`).join('<br>'));
    hover(c2, h2, xr, t => { const q = cat(t); return `θ = ${fmt(t, 1)}<br>` + q.map((v, k) => `Score ${k + 1}: <b>${fmt(v)}</b>`).join('<br>'); });
  }

  // ---- Building a test from an item bank -----------------------------------
  function build(host) {
    const bank = [[1.2, -2.2], [2.0, -1.6], [1.5, -1.1], [2.4, -0.7], [1.0, -0.3], [2.3, 0], [1.6, 0.3], [2.6, 0.8], [1.3, 1.2], [2.1, 1.6], [2.3, 2.1], [1.5, 2.6]]
      .map(([a, b], i) => ({ id: 'Q' + String(i + 1).padStart(2, '0'), a, b, on: [3, 5, 7].includes(i) }));
    const picks = div('build-picks', host);
    const [h1, h2] = twoPanel(host); ctitle(h1, 'Test information'); ctitle(h2, 'Standard error of θ');
    const xr = [-4, 4], xt = [-4, -2, 0, 2, 4];
    const c1 = chart(h1, 420, 280, xr, [0, 6], 'θ (trait level)', 'Information', xt, [0, 1.5, 3, 4.5, 6]);
    const c2 = chart(h2, 420, 280, xr, [0, 1.5], 'θ (trait level)', 'Standard error', xt, [0, 0.5, 1, 1.5]);
    const g = el('g', {}, c1.svg);
    const tif = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c1.svg);
    const sel = el('path', { fill: 'none', stroke: ORANGE, 'stroke-width': 2.5 }, c2.svg);
    el('line', { x1: c2.X(-4), x2: c2.X(4), y1: c2.Y(0.55), y2: c2.Y(0.55), stroke: '#9AA8BA', 'stroke-dasharray': '4 4' }, c2.svg);
    label(c2, c2.X(-3.9), c2.Y(0.55) + 15, 'SE 0.55 (reliability about .70)', '#5B6B7F');
    const out = div('ex-readout', host);
    const info = (t, it) => { const p = logit(it.a * (t - it.b)); return it.a * it.a * p * (1 - p); };
    const draw = () => {
      const on = bank.filter(x => x.on);
      const T = t => on.reduce((s, it) => s + info(t, it), 0);
      g.innerHTML = '';
      on.forEach(it => el('path', { d: path(c1, t => info(t, it), -4, 4), fill: 'none', stroke: GREY, 'stroke-width': 1.2, opacity: 0.7 }, g));
      tif.setAttribute('d', path(c1, t => Math.min(6, T(t)), -4, 4));
      sel.setAttribute('d', path(c2, t => Math.min(1.5, T(t) > 0 ? 1 / Math.sqrt(T(t)) : 9), -4, 4));
      let lo = null, hi = null; for (let t = -4; t <= 4.0001; t += 0.05) { if (T(t) > 0 && 1 / Math.sqrt(T(t)) <= 0.55) { if (lo === null) lo = t; hi = t; } }
      out.innerHTML = on.length ? `<b>${on.length}</b> items. SE at θ = −2, 0 and 2: ${[-2, 0, 2].map(t => T(t) ? fmt(1 / Math.sqrt(T(t))) : '–').join(', ')}. ` +
        (lo === null ? 'The test is not precise enough (SE ≤ 0.55) anywhere yet: Add items.' : `The test measures precisely (SE ≤ 0.55) from θ = <b>${fmt(lo, 1)}</b> to <b>${fmt(hi, 1)}</b>.`) +
        ' Items add information only near their own difficulty, and steep items (high a) add the most.' : 'Pick some items to build a test.';
    };
    bank.forEach(it => {
      const lab = document.createElement('label'); lab.className = 'build-item';
      const cb = document.createElement('input'); cb.type = 'checkbox'; cb.checked = it.on;
      cb.addEventListener('change', () => { it.on = cb.checked; draw(); });
      lab.append(cb, document.createTextNode(` ${it.id}`)); const sm = document.createElement('small'); sm.textContent = ` a ${fmt(it.a, 1)}, b ${fmt(it.b, 1)}`; lab.appendChild(sm);
      picks.appendChild(lab);
    });
    const tools = div('build-tools'); host.insertBefore(tools, picks.nextSibling);
    button('Easy items only', tools, () => { bank.forEach(it => it.on = it.b < 0); sync(); });
    button('Items near the middle', tools, () => { bank.forEach(it => it.on = Math.abs(it.b) <= 0.8); sync(); });
    button('Spread across the scale', tools, () => { bank.forEach((it, i) => it.on = i % 2 === 1); sync(); });
    button('All items', tools, () => { bank.forEach(it => it.on = true); sync(); });
    const sync = () => { picks.querySelectorAll('input').forEach((cb, i) => cb.checked = bank[i].on); draw(); };
    draw();
    hover(c1, h1, xr, t => `θ = ${fmt(t, 1)}<br>Information <b>${fmt(bank.filter(x => x.on).reduce((s, it) => s + info(t, it), 0))}</b>`);
  }

  // ---- DIF: two groups, one item -------------------------------------------
  function difx(host) {
    const ctl = div('ex-controls', host);
    const [h1, h2] = twoPanel(host); ctitle(h1, 'The item for two groups at the same θ'); ctitle(h2, 'Who takes the test');
    const xr = [-4, 4], xt = [-4, -2, 0, 2, 4];
    const c1 = chart(h1, 420, 280, xr, [0, 1], 'θ (trait level)', 'P(correct)', xt, [0, 0.25, 0.5, 0.75, 1]);
    const c2 = chart(h2, 420, 280, xr, [0, 0.45], 'θ (trait level)', 'Density', xt, [0, 0.1, 0.2, 0.3, 0.4]);
    const gap = el('path', { fill: ORANGE, opacity: 0.15 }, c1.svg);
    const pa = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c1.svg), pb = el('path', { fill: 'none', stroke: ORANGE, 'stroke-width': 2.5, 'stroke-dasharray': '7 4' }, c1.svg);
    const da = el('path', { fill: BLUE, opacity: 0.2, stroke: BLUE, 'stroke-width': 2 }, c2.svg), db = el('path', { fill: ORANGE, opacity: 0.2, stroke: ORANGE, 'stroke-width': 2 }, c2.svg);
    legendRow(host, [[BLUE, 'Group A (reference)'], [ORANGE, 'Group B (focal)', true]]);
    const out = div('ex-readout', host);
    const s = { db: 0, ar: 1, mu: -0.5 };
    const PA = t => logit(1.3 * t), PB = t => logit(1.3 * s.ar * (t - s.db));
    const phi = (x, m) => Math.exp(-(x - m) * (x - m) / 2) / Math.sqrt(2 * Math.PI);
    const draw = () => {
      pa.setAttribute('d', path(c1, PA, -4, 4)); pb.setAttribute('d', path(c1, PB, -4, 4));
      let d = 'M' + c1.X(-4) + ' ' + c1.Y(PA(-4)); for (let k = 0; k <= 120; k++) { const t = -4 + 8 * k / 120; d += 'L' + c1.X(t) + ' ' + c1.Y(PA(t)); }
      for (let k = 120; k >= 0; k--) { const t = -4 + 8 * k / 120; d += 'L' + c1.X(t) + ' ' + c1.Y(PB(t)); } gap.setAttribute('d', d + 'Z');
      const dens = m => { let d = `M${c2.X(-4)} ${c2.Y(0)}`; for (let k = 0; k <= 120; k++) { const t = -4 + 8 * k / 120; d += `L${c2.X(t)} ${c2.Y(phi(t, m))}`; } return d + `L${c2.X(4)} ${c2.Y(0)}Z`; };
      da.setAttribute('d', dens(0)); db.setAttribute('d', dens(s.mu));
      let area = 0, ea = 0, eb = 0; for (let t = -4; t <= 4; t += 0.01) { area += Math.abs(PA(t) - PB(t)) * 0.01; ea += PA(t) * phi(t, 0) * 0.01; eb += PB(t) * phi(t, s.mu) * 0.01; }
      const kind = Math.abs(s.ar - 1) > 0.05 ? (Math.abs(s.db) > 0.05 ? 'both uniform and non-uniform' : 'non-uniform') : (Math.abs(s.db) > 0.05 ? 'uniform' : 'no');
      out.innerHTML = `Raw proportion correct: Group A <b>${fmt(ea)}</b>, group B <b>${fmt(eb)}</b> (a gap of ${fmt(ea - eb)}). ` +
        `Matched on θ, the area between the curves is <b>${fmt(area)}</b>: This item shows <b>${kind} DIF</b>. ` +
        (kind === 'no' && Math.abs(s.mu) > 0.05 ? 'The raw gap here is all <b>impact</b>: The groups differ on the trait, and the item treats equal people equally.' :
          kind === 'non-uniform' ? 'The curves cross: The item favours one group at low θ and the other at high θ.' :
          kind === 'uniform' ? 'Group B needs a higher θ for the same chance at every level.' : '');
    };
    slider(ctl, 'Extra difficulty for group B (uniform DIF)', -1.2, 1.2, 0.05, s.db, v => { s.db = v; draw(); }).refresh();
    slider(ctl, 'Discrimination ratio B / A (non-uniform DIF)', 0.4, 2, 0.05, s.ar, v => { s.ar = v; draw(); }).refresh();
    slider(ctl, 'Group B mean minus group A mean (impact)', -1.5, 1.5, 0.05, s.mu, v => { s.mu = v; draw(); }).refresh();
    hover(c1, h1, xr, t => `θ = ${fmt(t, 1)}<br>Group A: <b>${fmt(PA(t))}</b><br>Group B: <b>${fmt(PB(t))}</b>`);
  }

  // ---- CAT, one item at a time ----------------------------------------------
  function cat(host) {
    const R0 = rngOf(2027), bank = [];
    for (let i = 0; i < 40; i++) bank.push({ id: 'C' + String(i + 1).padStart(2, '0'), a: 0.8 + 1.4 * R0.u(), b: -2.6 + 5.2 * (i + 0.5) / 40 + 0.3 * R0.n() });
    const ctl = div('ex-controls', host);
    const btns = div('build-tools', host);
    const c = chart(host, 620, 290, [0, 20], [-3.5, 3.5], 'Items given so far', 'θ estimate (with 95% band)', [0, 5, 10, 15, 20], [-3, -2, -1, 0, 1, 2, 3]);
    const band = el('path', { fill: BLUE, opacity: 0.15 }, c.svg);
    const tl = el('line', { stroke: ORANGE, 'stroke-width': 2, 'stroke-dasharray': '6 4' }, c.svg);
    const tlab = el('text', { class: 'ex-lab-svg', fill: INK }, c.svg);
    const est = el('path', { fill: 'none', stroke: BLUE, 'stroke-width': 2.5 }, c.svg);
    const g = el('g', {}, c.svg);
    legendRow(host, [[BLUE, 'Estimate after each item (filled = right, open = wrong)'], [ORANGE, 'True θ', true]]);
    const log = div('ex-table', host); const out = div('ex-readout', host);
    const s = { truth: 0.8, se: 0.35, max: 20, seed: 1 };
    let st;
    const grid = []; for (let t = -4; t <= 4.0001; t += 0.05) grid.push(t);
    const eap = resp => {
      let w = grid.map(t => Math.exp(-t * t / 2));
      resp.forEach(r => { w = w.map((v, i) => { const p = logit(r.it.a * (grid[i] - r.it.b)); return v * (r.x ? p : 1 - p); }); });
      const z = w.reduce((a, b) => a + b, 0), m = w.reduce((a, v, i) => a + v * grid[i], 0) / z;
      const sd = Math.sqrt(w.reduce((a, v, i) => a + v * (grid[i] - m) ** 2, 0) / z); return { m, sd };
    };
    const reset = () => { st = { resp: [], path: [{ ...eap([]) }], R: rngOf(1000 + s.seed), done: false }; draw(); };
    const step = () => {
      if (st.done) return;
      const now = st.path[st.path.length - 1].m, used = new Set(st.resp.map(r => r.it.id));
      let best = null, bi = -1; bank.forEach(it => { if (used.has(it.id)) return; const p = logit(it.a * (now - it.b)), I = it.a * it.a * p * (1 - p); if (I > bi) { bi = I; best = it; } });
      const x = st.R.u() < logit(best.a * (s.truth - best.b)) ? 1 : 0;
      st.resp.push({ it: best, x, at: now }); st.path.push(eap(st.resp));
      const last = st.path[st.path.length - 1];
      if (last.sd <= s.se || st.resp.length >= s.max) st.done = true;
      draw();
    };
    const draw = () => {
      tl.setAttribute('x1', c.X(0)); tl.setAttribute('x2', c.X(20)); tl.setAttribute('y1', c.Y(s.truth)); tl.setAttribute('y2', c.Y(s.truth));
      tlab.setAttribute('x', c.X(20) - 4); tlab.setAttribute('y', c.Y(s.truth) - 6); tlab.setAttribute('text-anchor', 'end'); tlab.textContent = `True θ = ${fmt(s.truth, 1)}`;
      const P = st.path; let d = '', up = '', dn = '';
      P.forEach((p, k) => { d += (k ? 'L' : 'M') + c.X(k) + ' ' + c.Y(p.m); up += (k ? 'L' : 'M') + c.X(k) + ' ' + c.Y(Math.min(3.5, p.m + 1.96 * p.sd)); });
      for (let k = P.length - 1; k >= 0; k--) dn += 'L' + c.X(k) + ' ' + c.Y(Math.max(-3.5, P[k].m - 1.96 * P[k].sd));
      est.setAttribute('d', d); band.setAttribute('d', up + dn + 'Z');
      g.innerHTML = ''; st.resp.forEach((r, k) => el('circle', { cx: c.X(k + 1), cy: c.Y(P[k + 1].m), r: 5, fill: r.x ? BLUE : '#fff', stroke: BLUE, 'stroke-width': 2 }, g));
      const last = P[P.length - 1];
      log.innerHTML = st.resp.length ? `<table><thead><tr><th>#</th><th>Item</th><th>Difficulty b</th><th>θ estimate before</th><th>Answer</th><th>New estimate (SE)</th></tr></thead><tbody>` +
        st.resp.slice(-6).map((r, j) => { const k = st.resp.length - Math.min(6, st.resp.length) + j; return `<tr><td>${k + 1}</td><td>${r.it.id}</td><td>${fmt(r.it.b)}</td><td>${fmt(r.at)}</td><td>${r.x ? 'Right' : 'Wrong'}</td><td>${fmt(P[k + 1].m)} (${fmt(P[k + 1].sd)})</td></tr>`; }).join('') + '</tbody></table>' : '';
      out.innerHTML = !st.resp.length ? 'Press <b>Next item</b>. The test starts at θ = 0 and picks the item with the most information there.' :
        `After <b>${st.resp.length}</b> items the estimate is <b>${fmt(last.m)}</b> with SE ${fmt(last.sd)}. ` +
        (st.done ? (last.sd <= s.se ? `The test <b>stopped</b> because the SE reached ${fmt(s.se)}.` : `The test <b>stopped</b> at the item limit of ${s.max}.`) + ` A fixed test would need many more items for the same precision far from the middle.`
          : 'Each next item is the one with the most information at the current estimate: After a right answer the test gets harder, after a wrong one easier.');
    };
    slider(ctl, 'True θ of the test taker', -2.5, 2.5, 0.1, s.truth, v => { s.truth = v; reset(); }, v => fmt(v, 1));
    slider(ctl, 'Stop when SE is at most', 0.2, 0.6, 0.01, s.se, v => { s.se = v; reset(); });
    slider(ctl, 'Most items', 5, 20, 1, s.max, v => { s.max = v; reset(); });
    ctl.querySelectorAll('input').forEach(i => i.dispatchEvent(new Event('input')));
    button('Next item', btns, step, 'btn btn-sm btn-primary');
    button('Run to the end', btns, () => { let n = 0; while (!st.done && n++ < 40) step(); });
    button('Start again', btns, reset);
    button('New test taker (same θ)', btns, () => { s.seed++; reset(); });
    reset();
  }

  const W = { icc, sem, cut, length, discrim, atten, pcm, grm, build, dif: difx, cat };
  document.querySelectorAll('[data-explore]').forEach(h => { const f = W[h.dataset.explore]; if (f) f(h); });
})();
