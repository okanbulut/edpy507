// EDPY 507 response simulator for the class project.
// Students set the conditions; the simulator adds realistic imperfections that
// they find first and read about afterwards. Plain JavaScript, no libraries.
(function () {
  'use strict';
  const host = document.getElementById('simulator');
  if (!host) return;

  // ---- Random numbers (seeded, so a group can share a seed and get the same file)
  function rng(seed) {
    let s = (seed >>> 0) || 1;
    const u = () => { s = (s + 0x6D2B79F5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
    let spare = null;
    const n = () => { if (spare !== null) { const v = spare; spare = null; return v; } let a, b, r; do { a = 2 * u() - 1; b = 2 * u() - 1; r = a * a + b * b; } while (r === 0 || r >= 1); const f = Math.sqrt(-2 * Math.log(r) / r); spare = b * f; return a * f; };
    const int = (lo, hi) => lo + Math.floor(u() * (hi - lo + 1));
    const pick = arr => arr[Math.floor(u() * arr.length)];
    const shuffle = arr => { const a = arr.slice(); for (let i = a.length - 1; i > 0; i--) { const j = Math.floor(u() * (i + 1)); [a[i], a[j]] = [a[j], a[i]]; } return a; };
    return { u, n, int, pick, shuffle };
  }
  const logistic = x => 1 / (1 + Math.exp(-x));

  // ---- Settings
  const DIFF = [['Very easy', -2], ['Easy', -1], ['Medium', 0], ['Hard', 1], ['Very hard', 2]];
  const DISC = [['Low', 0.6], ['Medium', 1.2], ['High', 1.9]];
  const MESS = {
    clean:     { label: 'Clean', jitterB: 0, jitterA: 0, skip: 0, hardSkip: 0, stop: 0, careless: 0, straight: 0, flaws: 0, code9: 0 },
    realistic: { label: 'Realistic', jitterB: 0.25, jitterA: 0.15, skip: 0.015, hardSkip: 0.03, stop: 0.05, careless: 0.03, straight: 0.02, flaws: 1, code9: 0 },
    messy:     { label: 'Messy', jitterB: 0.4, jitterA: 0.25, skip: 0.03, hardSkip: 0.08, stop: 0.12, careless: 0.07, straight: 0.05, flaws: 2, code9: 0.5 }
  };
  const state = {
    J: 8, type: 'binary', K: 5, model: '2pl', N: 300, groups: false, gap: -0.3, mess: 'realistic', seed: 507, prefix: 'item',
    items: []
  };
  function defaultItem(j) { return { name: '', diff: [2, 1, 2, 3, 2, 1, 3, 2][j % 8], disc: 1, rev: false, dif: false }; }
  function syncItems() { while (state.items.length < state.J) state.items.push(defaultItem(state.items.length)); state.items.length = state.J; }
  function itemName(j) { const n = (state.items[j].name || '').trim().replace(/[^A-Za-z0-9_.]/g, '_'); return n || state.prefix + String(j + 1).padStart(2, '0'); }

  // ---- The simulation
  function simulate() {
    const R = rng(state.seed), M = MESS[state.mess], J = state.J, N = state.N, K = state.type === 'rating' ? state.K : 2;
    const story = [];
    // Item parameters: What the group asked for, then nudged, because real items never behave exactly as planned
    const items = state.items.map((it, j) => {
      const bSet = DIFF[it.diff][1];
      const aSet = (state.model === 'rasch') ? 1 : DISC[it.disc][1];
      const b = bSet + M.jitterB * R.n();
      const a = (state.model === 'rasch') ? 1 : aSet * Math.exp(M.jitterA * R.n());
      const c = (state.type === 'binary' && state.model === '3pl') ? 0.2 : 0;
      return { name: itemName(j), bSet, aSet, a, b, c, rev: state.type === 'rating' && it.rev, dif: state.groups && it.dif, flaw: '' };
    });
    // Hidden item flaws
    const kinds = state.type === 'binary' ? ['miskey', 'second', 'pair'] : ['confusing', 'second', 'pair'];
    const pool = R.shuffle(kinds).slice(0, Math.min(M.flaws, J >= 4 ? 2 : 1));
    const free = R.shuffle([...Array(J).keys()]);
    let pairWith = -1;
    pool.forEach(kind => {
      if (kind === 'pair') {
        const j = free.find(x => x + 1 < J && !items[x].flaw && !items[x + 1].flaw);
        if (j === undefined) return;
        items[j].flaw = items[j + 1].flaw = 'pair'; pairWith = j;
        story.push(`<b>${items[j].name}</b> and <b>${items[j + 1].name}</b> depend on each other: People who get one right (or rate it high) tend to do the same on the other, beyond their trait level. This is the kind of pair a Q3 check finds.`);
      } else {
        const j = free.find(x => !items[x].flaw);
        if (j === undefined) return;
        items[j].flaw = kind;
        if (kind === 'miskey') story.push(`<b>${items[j].name}</b> was scored with the wrong answer key. Most people who knew the answer were marked wrong, so its item-rest correlation is negative.`);
        if (kind === 'second') story.push(`<b>${items[j].name}</b> mostly measures something else (think of an item that needs a lot of reading). It barely relates to the trait, so its discrimination is low.`);
        if (kind === 'confusing') story.push(`<b>${items[j].name}</b> has confusing wording, such as a double negative. About 40% of the people read it the opposite way, which weakens its correlation with the other items.`);
      }
    });

    // People
    const rows = [], persons = [];
    const thr = []; for (let k = 1; k < K; k++) thr.push((k - K / 2) * (K > 2 ? 2.6 / (K - 1) : 0));
    let nCare = 0, nStraight = 0, nStop = 0, nSkip = 0, n9 = 0, cells = 0;
    for (let i = 0; i < N; i++) {
      const g = state.groups ? (i % 2 === 0 ? 'A' : 'B') : '';
      const theta = R.n() + (g === 'B' ? state.gap : 0);
      const other = R.n(), nuis = R.n(), readsOpposite = R.u() < 0.4;
      let type = 'typical';
      const r = R.u();
      if (r < M.careless) type = 'careless';
      else if (state.type === 'rating' && r < M.careless + M.straight) type = 'straight';
      const stopAt = (R.u() < M.stop) ? Math.max(1, J - R.int(1, Math.max(1, Math.round(J * 0.35)))) : J;
      if (stopAt < J) nStop++;
      if (type === 'careless') nCare++;
      if (type === 'straight') nStraight++;
      const straightVal = R.int(Math.ceil(K / 2), K);
      const row = [];
      for (let j = 0; j < J; j++) {
        const it = items[j];
        let x;
        if (type === 'careless') x = state.type === 'binary' ? (R.u() < 0.35 ? 1 : 0) : R.int(1, K);
        else if (type === 'straight') x = straightVal;
        else {
          let eta = it.a * (theta - it.b - (it.dif && g === 'B' ? 0.6 : 0));
          if (it.flaw === 'second') eta = 0.2 * it.a * (theta - it.b) + 1.3 * other;
          if (it.flaw === 'pair') eta += 2 * nuis;
          if (state.type === 'binary') {
            const p = it.c + (1 - it.c) * logistic(eta);
            x = R.u() < p ? 1 : 0;
            if (it.flaw === 'miskey') x = x === 1 ? (R.u() < 0.15 ? 1 : 0) : (R.u() < 0.45 ? 1 : 0);
          } else {
            // Graded response model: Count the thresholds the person passes
            const u0 = R.u();
            x = 1;
            for (let k = 0; k < K - 1; k++) if (u0 < logistic(eta - it.a * thr[k])) x = k + 2;
            if (it.flaw === 'confusing' && readsOpposite) x = K + 1 - x;
            if (it.rev) x = K + 1 - x;
          }
        }
        // Missing answers
        let miss = j >= stopAt;
        if (!miss && R.u() < M.skip + M.hardSkip * logistic(2 * (it.b - theta) - 2)) { miss = true; nSkip++; }
        cells++;
        row.push(miss ? null : x);
      }
      rows.push({ id: 'P' + String(i + 1).padStart(4, '0'), g, row });
      persons.push({ id: rows[i].id, group: g, theta, type, stopped_after: stopAt < J ? stopAt : '' });
    }
    const missing9 = M.code9 > 0;
    const nMiss = rows.reduce((s, r) => s + r.row.filter(v => v === null).length, 0);
    if (missing9) story.push(`Some missing answers were typed as <b>9</b> instead of being left blank, as happens with data entry by hand. Tell <code>launch_ctt()</code> that 9 means missing, or recode it first.`);
    if (nStop) story.push(`<b>${nStop}</b> people stopped before the end of the test, so their last items are missing (not reached).`);
    if (nSkip) story.push(`<b>${nSkip}</b> single answers were skipped${M.hardSkip ? ', more often on items that were hard for the person' : ''}.`);
    if (nCare) story.push(`<b>${nCare}</b> people answered carelessly, at random. Their total scores say little about the trait.`);
    if (nStraight) story.push(`<b>${nStraight}</b> people gave the same rating to every item (straight-lining). Watch for this when items are reverse-keyed.`);
    if (state.mess !== 'clean') story.push(`Each item's difficulty${state.model === 'rasch' ? '' : ' and discrimination'} came out a bit different from what you set, as they do with real items. The item file shows the true values.`);
    if (items.some(it => it.rev)) story.push(`Reverse-keyed items (${items.filter(it => it.rev).map(it => it.name).join(', ')}) are stored as answered. Reverse them before you add up scores.`);
    if (items.some(it => it.dif)) story.push(`Items with DIF (${items.filter(it => it.dif).map(it => it.name).join(', ')}) are harder for group B than for group A at the same trait level.`);
    if (state.groups) story.push(`Group B's average trait level differs from group A's by ${state.gap.toFixed(1)} SD. That is impact, not DIF.`);
    if (!story.length) story.push('Nothing went wrong: These are clean data that follow the model exactly. Real data never look like this.');
    return { items, rows, persons, story, K, missing9, nMiss, cells };
  }

  // ---- CSV helpers
  function csv(rows) { return rows.map(r => r.map(v => { const s = String(v); return /[",\n]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s; }).join(',')).join('\n') + '\n'; }
  function responsesCsv(res) {
    const R2 = rng(state.seed + 99);
    const head = ['id'].concat(state.groups ? ['group'] : [], res.items.map(it => it.name));
    const out = [head];
    res.rows.forEach(r => out.push([r.id].concat(state.groups ? [r.g] : [], r.row.map(v => v === null ? (res.missing9 && R2.u() < MESS[state.mess].code9 ? 9 : 'NA') : v))));
    return csv(out);
  }
  function itemsCsv(res) {
    const head = ['item', 'difficulty_set', 'difficulty_true', 'discrimination_set', 'discrimination_true', 'guessing', 'reverse_keyed', 'dif_against_B', 'hidden_problem'];
    const lab = { miskey: 'wrong answer key', second: 'measures something else', pair: 'depends on a neighbour', confusing: 'confusing wording', '': '' };
    return csv([head].concat(res.items.map(it => [it.name, it.bSet, it.b.toFixed(2), it.aSet, it.a.toFixed(2), it.c, it.rev ? 'yes' : 'no', it.dif ? 'yes' : 'no', lab[it.flaw]])));
  }
  function personsCsv(res) {
    return csv([['id', 'group', 'true_trait', 'response_style', 'stopped_after_item']].concat(res.persons.map(p => [p.id, p.group, p.theta.toFixed(2), p.type, p.stopped_after])));
  }
  function download(name, text) {
    const a = document.createElement('a');
    a.href = URL.createObjectURL(new Blob([text], { type: 'text/csv' }));
    a.download = name; document.body.appendChild(a); a.click();
    setTimeout(() => { URL.revokeObjectURL(a.href); a.remove(); }, 500);
  }

  // ---- The form
  const h = (tag, cls, html) => { const e = document.createElement(tag); if (cls) e.className = cls; if (html !== undefined) e.innerHTML = html; return e; };
  function field(label, input, help) { const w = h('label', 'sim-field'); w.appendChild(h('span', 'sim-lab', label)); w.appendChild(input); if (help) w.appendChild(h('small', '', help)); return w; }
  function select(opts, val, on) { const s = h('select'); opts.forEach(([v, t]) => { const o = h('option', '', t); o.value = v; if (String(v) === String(val)) o.selected = true; s.appendChild(o); }); s.addEventListener('change', () => on(s.value)); return s; }
  function number(val, min, max, step, on) { const i = h('input'); Object.assign(i, { type: 'number', value: val, min, max, step }); i.addEventListener('change', () => { let v = +i.value; if (!isFinite(v)) v = val; v = Math.min(max, Math.max(min, v)); i.value = v; on(v); }); return i; }

  const form = h('div', 'sim-form'); host.appendChild(form);
  const tableBox = h('div', 'sim-items'); host.appendChild(tableBox);
  const actions = h('div', 'sim-actions'); host.appendChild(actions);
  const result = h('div', 'sim-result'); host.appendChild(result);

  function drawForm() {
    form.innerHTML = '';
    const s1 = h('fieldset', 'sim-set'); s1.appendChild(h('legend', '', '1. Your test'));
    s1.appendChild(field('Number of items', number(state.J, 3, 40, 1, v => { state.J = v; syncItems(); drawTable(); })));
    s1.appendChild(field('Item type', select([['binary', 'Right/wrong (scored 0/1)'], ['rating', 'Rating scale']], state.type, v => { state.type = v; if (v === 'rating' && state.model === '3pl') state.model = '2pl'; drawForm(); drawTable(); })));
    if (state.type === 'rating') s1.appendChild(field('Rating categories', select([[4, '4 (1 to 4)'], [5, '5 (1 to 5)'], [7, '7 (1 to 7)']], state.K, v => { state.K = +v; })));
    const models = state.type === 'binary'
      ? [['rasch', 'Rasch'], ['2pl', '2PL'], ['3pl', '3PL (guessing .20)']]
      : [['rasch', 'Graded, equal discrimination'], ['2pl', 'Graded response']];
    s1.appendChild(field('Model behind the data', select(models, state.model, v => { state.model = v; drawForm(); drawTable(); }), state.model === 'rasch' ? 'All items discriminate equally.' : 'Set each item\'s discrimination below.'));
    form.appendChild(s1);

    const s2 = h('fieldset', 'sim-set'); s2.appendChild(h('legend', '', '2. Test takers'));
    s2.appendChild(field('Number of people', number(state.N, 20, 5000, 10, v => { state.N = v; }), 'Trait levels are drawn from a normal distribution, mean 0 and SD 1.'));
    const gbox = h('input'); gbox.type = 'checkbox'; gbox.checked = state.groups;
    gbox.addEventListener('change', () => { state.groups = gbox.checked; drawForm(); drawTable(); });
    const gl = h('label', 'sim-check'); gl.append(gbox, document.createTextNode(' Two groups (A and B, equal sizes)')); s2.appendChild(gl);
    if (state.groups) s2.appendChild(field('Group B mean minus group A mean (SD units)', number(state.gap, -1.5, 1.5, 0.1, v => { state.gap = v; }), 'A real difference in the trait (impact). Tick DIF in the item table to make an item unfair.'));
    form.appendChild(s2);

    const s3 = h('fieldset', 'sim-set'); s3.appendChild(h('legend', '', '3. How real should it be?'));
    s3.appendChild(field('Data quality', select([['clean', 'Clean: Follows the model exactly'], ['realistic', 'Realistic: A few problems, as in most real data'], ['messy', 'Messy: More problems, as in a rushed pilot']], state.mess, v => { state.mess = v; })));
    const seedIn = number(state.seed, 1, 999999, 1, v => { state.seed = v; });
    const f = field('Seed', seedIn, 'The same seed and settings give the same file. Share it with your group.');
    const nb = h('button', 'btn btn-sm btn-outline-secondary sim-seed', 'New seed'); nb.type = 'button';
    nb.addEventListener('click', () => { state.seed = 1 + Math.floor(Math.random() * 999998); seedIn.value = state.seed; });
    f.appendChild(nb); s3.appendChild(f);
    form.appendChild(s3);
  }

  function drawTable() {
    tableBox.innerHTML = '';
    tableBox.appendChild(h('div', 'sim-legend', '4. Your items'));
    const tb = h('div', 'sim-scroll'); const t = h('table', 'table table-sm sim-table');
    const head = ['Item', 'Name (optional)', 'Difficulty'];
    if (state.model !== 'rasch') head.push('Discrimination');
    if (state.type === 'rating') head.push('Reverse-keyed');
    if (state.groups) head.push('DIF (harder for B)');
    t.appendChild(h('thead', '', '<tr>' + head.map(x => `<th scope="col">${x}</th>`).join('') + '</tr>'));
    const body = h('tbody');
    state.items.forEach((it, j) => {
      const tr = h('tr');
      tr.appendChild(h('th', '', String(j + 1))).setAttribute('scope', 'row');
      const nm = h('input'); nm.type = 'text'; nm.placeholder = state.prefix + String(j + 1).padStart(2, '0'); nm.value = it.name; nm.setAttribute('aria-label', `Name of item ${j + 1}`);
      nm.addEventListener('change', () => { it.name = nm.value; });
      const c1 = h('td'); c1.appendChild(nm); tr.appendChild(c1);
      const c2 = h('td'); const ds = select(DIFF.map((d, k) => [k, d[0]]), it.diff, v => { it.diff = +v; }); ds.setAttribute('aria-label', `Difficulty of item ${j + 1}`); c2.appendChild(ds); tr.appendChild(c2);
      if (state.model !== 'rasch') { const c3 = h('td'); const s = select(DISC.map((d, k) => [k, d[0]]), it.disc, v => { it.disc = +v; }); s.setAttribute('aria-label', `Discrimination of item ${j + 1}`); c3.appendChild(s); tr.appendChild(c3); }
      [['rating', 'rev', 'Reverse-keyed'], ['groups', 'dif', 'DIF']].forEach(([cond, key, lab]) => {
        if (cond === 'rating' ? state.type !== 'rating' : !state.groups) return;
        const c = h('td'); const cb = h('input'); cb.type = 'checkbox'; cb.checked = it[key]; cb.setAttribute('aria-label', `${lab}: item ${j + 1}`);
        cb.addEventListener('change', () => { it[key] = cb.checked; }); c.appendChild(cb); tr.appendChild(c);
      });
      body.appendChild(tr);
    });
    t.appendChild(body); tb.appendChild(t); tableBox.appendChild(tb);
    tableBox.appendChild(h('small', 'sim-note', state.type === 'rating' ? 'For rating items, difficulty means how hard it is to agree: A "hard" item gets low ratings from most people.' : 'Difficulty is where on the trait scale people have a 50% chance of getting the item right.'));
  }

  const go = h('button', 'btn btn-primary', 'Simulate responses'); go.type = 'button'; actions.appendChild(go);
  go.addEventListener('click', () => {
    const res = simulate();
    result.innerHTML = '';
    const pct = (100 * res.nMiss / res.cells).toFixed(1);
    result.appendChild(h('p', 'sim-summary', `<b>${state.N}</b> people answered <b>${state.J}</b> items. <b>${pct}%</b> of the answers are missing. Settings: ${MESS[state.mess].label} data, seed ${state.seed}.`));
    // Preview of the first rows
    const prev = h('div', 'sim-scroll');
    const cols = ['id'].concat(state.groups ? ['group'] : [], res.items.map(it => it.name));
    const lines = responsesCsv(res).trim().split('\n').slice(1, 7).map(l => l.split(','));
    prev.innerHTML = '<table class="table table-sm sim-preview"><caption>First six rows</caption><thead><tr>' + cols.map(c => `<th scope="col">${c}</th>`).join('') + '</tr></thead><tbody>' +
      lines.map(l => '<tr>' + l.map(v => `<td>${v}</td>`).join('') + '</tr>').join('') + '</tbody></table>';
    result.appendChild(prev);
    const dl = h('button', 'btn btn-success', 'Download responses.csv'); dl.type = 'button';
    dl.addEventListener('click', () => download(`responses-seed${state.seed}.csv`, responsesCsv(res)));
    result.appendChild(dl);
    // What happened, hidden until the group has looked
    const det = h('details', 'sim-reveal');
    det.appendChild(h('summary', '', 'What went wrong in these data? (Analyse the file first, then open this.)'));
    det.appendChild(h('ul', '', res.story.map(s => `<li>${s}</li>`).join('')));
    const b2 = h('button', 'btn btn-sm btn-outline-secondary', 'Download the true item values'); b2.type = 'button';
    b2.addEventListener('click', () => download(`items-truth-seed${state.seed}.csv`, itemsCsv(res)));
    const b3 = h('button', 'btn btn-sm btn-outline-secondary', 'Download the true trait levels'); b3.type = 'button';
    b3.addEventListener('click', () => download(`people-truth-seed${state.seed}.csv`, personsCsv(res)));
    const bw = h('div', 'sim-truth'); bw.append(b2, b3); det.appendChild(bw);
    result.appendChild(det);
  });

  syncItems(); drawForm(); drawTable();
  // For checks outside the page
  window.edpySimulate = { state, simulate, responsesCsv, itemsCsv, personsCsv };
})();
