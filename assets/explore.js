// EDPY 507 explorables: Item curves, reliability and score bands, cut scores.
// Plain SVG, no libraries. Each widget is built inside a <div data-explore="...">.
(function () {
  const NS = 'http://www.w3.org/2000/svg';
  const BLUE = '#1F6FB5', ORANGE = '#D9822B', GREY = '#8A96A8', GRID = '#E3EDF6', INK = '#1E2A3B';
  const el = (tag, attrs, parent) => { const e = document.createElementNS(NS, tag); for (const k in attrs) e.setAttribute(k, attrs[k]); if (parent) parent.appendChild(e); return e; };
  const fmt = (x, d = 2) => Number(x).toFixed(d);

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

  const W = { icc, sem, cut };
  document.querySelectorAll('[data-explore]').forEach(h => { const f = W[h.dataset.explore]; if (f) f(h); });
})();
