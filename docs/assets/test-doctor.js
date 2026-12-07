// The Test Doctor: A story game about classical test theory.
// Plain JS, no libraries. The 600 candidates and their answers are simulated
// in the browser from a fixed seed, so every player sees the same exam. All
// statistics (p, item-rest r, alpha, SEM, pass rate) are computed live.
(() => {
  const host = document.getElementById('test-doctor');
  const NODE = typeof module !== 'undefined';
  if (!host && !NODE) return;

  // ---------- simulated exam ----------
  let seed = 507;
  const rnd = () => { seed |= 0; seed = (seed + 0x6D2B79F5) | 0; let t = Math.imul(seed ^ (seed >>> 15), 1 | seed); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  const norm = () => Math.sqrt(-2 * Math.log(1 - rnd())) * Math.cos(2 * Math.PI * rnd());

  const N = 600, J = 30, LET = 'ABCD';
  const DOMAINS = ['Fractions and ratios', 'Number operations', 'Estimation and problem solving'];
  const dom = (j) => Math.floor(j / 10);
  const MIN_PER_DOMAIN = 8;
  const CUT_SHARE = 0.5; // flagged for support = below 50% of the items kept

  // Option utilities: u = slope * theta + intercept (a nominal response model).
  // Each item: key (the option the team keyed, not always the right one) and
  // u, the [slope, intercept] of each option. Scoring keys are bit masks, so an
  // item can accept more than one option.
  const ITEMS = [];
  const WEAK = { 3: 1, 8: 1, 14: 1, 21: 1, 27: 1 }; // Q4, Q9, Q15, Q22, Q28
  for (let j = 0; j < J; j++) {
    const right = Math.floor(rnd() * 4);
    const a = WEAK[j] ? 0.2 + 0.1 * rnd() : 0.6 + 0.6 * rnd();
    const d = 1.3 + 1.4 * rnd();
    const u = [0, 1, 2, 3].map((k) => (k === right ? [a, d] : [-a / 3 - 0.2 * rnd(), -0.4 + 0.8 * rnd()]));
    ITEMS.push({ key: right, right, u });
  }
  // Q7: 3/4 of 24. The right answer is C (18), but the key says A (a miskey).
  ITEMS[6] = { key: 0, right: 2, u: [[-0.9, -1.6], [-0.5, -0.4], [1.5, 1.9], [-0.6, -0.8]] };
  // Q12: 7 x 8. Almost everyone gets it.
  ITEMS[11] = { key: 0, right: 0, u: [[0.4, 4.6], [-0.2, -0.3], [-0.2, -0.4], [-0.2, -0.2]] };
  // Q19: "Best estimate" of 49 x 21. Keyed A (1,000), but strong students
  // work out the exact answer (B, 1,029).
  ITEMS[18] = { key: 0, right: 0, u: [[-0.1, 1.2], [1.4, 0.4], [-1.0, -1.0], [-1.0, -0.8]] };
  // Q24: Rounding 4.67. Option B (467) is a distractor nobody picks.
  ITEMS[23] = { key: 0, right: 0, u: [[1.3, 1.9], [-0.2, -5.5], [-0.6, -0.4], [-0.6, -0.5]] };

  const theta = [], R = [];
  for (let i = 0; i < N; i++) {
    const t = norm(); theta.push(t);
    const row = new Int8Array(J);
    for (let j = 0; j < J; j++) {
      const e = ITEMS[j].u.map(([s, c]) => Math.exp(s * t + c));
      const tot = e[0] + e[1] + e[2] + e[3];
      let r = rnd() * tot, k = 0;
      while (k < 3 && r > e[k]) { r -= e[k]; k++; }
      row[j] = k;
    }
    R.push(row);
  }

  // ---------- statistics ----------
  function stats(key, kept) {
    const idx = []; for (let j = 0; j < J; j++) if (kept[j]) idx.push(j);
    const k = idx.length;
    const tot = new Float64Array(N);
    const X = idx.map((j) => { const col = new Int8Array(N); for (let i = 0; i < N; i++) { col[i] = (key[j] >> R[i][j]) & 1; tot[i] += col[i]; } return col; });
    const mean = tot.reduce((s, x) => s + x, 0) / N;
    const varX = tot.reduce((s, x) => s + (x - mean) ** 2, 0) / (N - 1);
    let sumv = 0;
    const items = idx.map((j, q) => {
      const col = X[q];
      const p = col.reduce((s, x) => s + x, 0) / N;
      sumv += p * (1 - p) * N / (N - 1);
      // item-rest correlation
      let mr = 0; for (let i = 0; i < N; i++) mr += tot[i] - col[i]; mr /= N;
      let sxy = 0, sxx = 0, syy = 0;
      for (let i = 0; i < N; i++) { const dx = col[i] - p, dy = tot[i] - col[i] - mr; sxy += dx * dy; sxx += dx * dx; syy += dy * dy; }
      return { j, p, r: sxx && syy ? sxy / Math.sqrt(sxx * syy) : 0 };
    });
    const alpha = k > 1 ? (k / (k - 1)) * (1 - sumv / varX) : 0;
    const sd = Math.sqrt(varX);
    const cut = Math.ceil(CUT_SHARE * k);
    const flag = tot.reduce((s, x) => s + (x < cut ? 1 : 0), 0) / N;
    return { k, mean, sd, alpha, sem: sd * Math.sqrt(1 - alpha), cut, flag, items, tot, idx };
  }
  const alphaIfDeleted = (key, kept, j) => { const kk = kept.slice(); kk[j] = false; return stats(key, kk).alpha; };

  // Option proportions in the low, middle and high thirds of total score.
  function distractors(key, kept, j) {
    const st = stats(key, kept);
    const order = Array.from({ length: N }, (_, i) => i).sort((x, y) => st.tot[x] - st.tot[y]);
    const g = [order.slice(0, N / 3), order.slice(N / 3, 2 * N / 3), order.slice(2 * N / 3)];
    return g.map((ids) => [0, 1, 2, 3].map((k) => ids.filter((i) => R[i][j] === k).length / ids.length));
  }

  const startKey = () => ITEMS.map((it) => 1 << it.key);
  if (NODE) { module.exports = { stats, distractors, alphaIfDeleted, ITEMS, J, N, startKey }; return; }
  // ---------- characters ----------
  const PEOPLE = {
    okafor: { name: 'Dr. Amara Okafor', role: 'Director of Student Services, your supervisor', skin: '#7A4A2E', hair: '#1C1410', style: 'curly', shirt: '#1D6B60', bg: '#DDF2EE', glasses: true },
    jordan: { name: 'Jordan Lee', role: 'School psychologist who wrote the screener', skin: '#E2B98F', hair: '#1E1B1A', style: 'short', shirt: '#D9822B', bg: '#FDEBD9' },
    fehr: { name: 'Robert Fehr', role: 'Assistant superintendent', skin: '#F1CDB0', hair: '#B9B4AE', style: 'side', shirt: '#14284B', bg: '#E3EDF6', tie: true },
    martinez: { name: 'Sofia Martínez', role: 'Parent of Mateo, Grade 7', skin: '#C68E62', hair: '#3A2418', style: 'long', shirt: '#B23A48', bg: '#FBE4E2' },
  };
  function avatar(id, size) {
    const c = PEOPLE[id];
    let back = '', front = '';
    if (c.style === 'long') back = `<path d="M20 36 Q18 14 40 13 Q62 14 60 36 L62 60 L18 60 Z" fill="${c.hair}"/>`;
    if (c.style === 'curly') front = [[27, 22], [33, 16], [40, 14], [47, 16], [53, 22], [24, 30], [56, 30]].map(([x, y]) => `<circle cx="${x}" cy="${y}" r="7" fill="${c.hair}"/>`).join('');
    if (c.style === 'short') front = `<path d="M23 33 Q22 15 40 15 Q58 15 57 33 Q52 22 40 22 Q28 22 23 33 Z" fill="${c.hair}"/>`;
    if (c.style === 'side') front = `<path d="M23 31 Q24 17 40 17 Q56 17 57 31 Q50 23 36 24 Q28 25 23 31 Z" fill="${c.hair}"/>`;
    if (c.style === 'long') front = `<path d="M23 32 Q24 16 40 16 Q56 16 57 32 Q46 20 30 26 Z" fill="${c.hair}"/>`;
    const glasses = c.glasses ? '<g fill="none" stroke="#14284B" stroke-width="1.6"><circle cx="34" cy="35" r="4.6"/><circle cx="46" cy="35" r="4.6"/><path d="M38.6 35h2.8"/></g>' : '';
    const tie = c.tie ? '<path d="M40 60 l-3 4 3 14 3 -14z" fill="#C0302B"/>' : '';
    return `<svg class="td-av" width="${size}" height="${size}" viewBox="0 0 80 80" role="img" aria-label="${c.name}">
      <circle cx="40" cy="40" r="40" fill="${c.bg}"/>
      <clipPath id="clip-${id}-${size}"><circle cx="40" cy="40" r="40"/></clipPath>
      <g clip-path="url(#clip-${id}-${size})">${back}
        <path d="M12 82 Q14 60 40 59 Q66 60 68 82 Z" fill="${c.shirt}"/>${tie}
        <rect x="35" y="47" width="10" height="13" rx="4" fill="${c.skin}"/>
        <ellipse cx="40" cy="35" rx="16" ry="18" fill="${c.skin}"/>
        ${front}
        <circle cx="34" cy="35" r="1.8" fill="#1E1B1A"/><circle cx="46" cy="35" r="1.8" fill="#1E1B1A"/>
        <path d="M34.5 43 Q40 47 45.5 43" fill="none" stroke="#5A2E22" stroke-width="1.8" stroke-linecap="round"/>${glasses}
      </g></svg>`;
  }
  const say = (id, html) => `<div class="td-say"><div class="td-who">${avatar(id, 64)}</div><div class="td-bubble"><div class="td-name">${PEOPLE[id].name} <span>${PEOPLE[id].role}</span></div>${html}</div></div>`;

  // ---------- the item cards ----------
  const STEMS = {
    6: { stem: 'What is 3/4 of 24?', opts: ['16', '21', '18', '32'] },
    11: { stem: 'What is 7 × 8?', opts: ['56', '54', '48', '64'] },
    18: { stem: 'Which is the best estimate of 49 × 21?', opts: ['1,000', '1,029', '800', '1,200'] },
    23: { stem: 'Round 4.67 to the nearest whole number.', opts: ['5', '467', '4', '4.7'] },
  };

  // ---------- game state ----------
  let G;
  const fresh = () => ({ step: 0, name: '', key: startKey(), kept: Array(J).fill(true), log: [], prev: null, answered: false, drops: [], semOK: false, sbOK: false });
  const cur = () => stats(G.key, G.kept);
  const f2 = (x) => x.toFixed(2), pct = (x) => Math.round(100 * x) + '%';
  const esc = (t) => String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;');
  const you = () => (G.name ? esc(G.name) : 'Doctor');
  const domCount = (kept) => [0, 1, 2].map((d) => kept.filter((k, j) => k && dom(j) === d).length);

  function dashboard() {
    const s = cur(), p = G.prev;
    const delta = (now, was, digits, good) => {
      if (!p) return '';
      const d = now - was;
      if (Math.abs(d) < Math.pow(10, -digits) / 2) return '';
      const cls = good === 0 ? 'td-neutral' : (d > 0) === (good > 0) ? 'td-up' : 'td-down';
      return `<span class="td-delta ${cls}">${d > 0 ? '+' : '−'}${Math.abs(d).toFixed(digits)}</span>`;
    };
    const tile = (label, val, d, tip) => `<div class="td-stat" title="${tip}"><span class="td-sl">${label}</span><span class="td-sv">${val}</span>${d}</div>`;
    return `<div class="td-dash" aria-label="Screener statistics">
      ${tile('Alpha', f2(s.alpha), delta(s.alpha, p && p.alpha, 2, 1), 'Cronbach’s alpha (KR-20 for right/wrong items)')}
      ${tile('SEM', f2(s.sem), delta(s.sem, p && p.sem, 2, -1), 'Standard error of measurement = SD × √(1 − alpha)')}
      ${tile('Mean', f2(s.mean) + ' / ' + s.k, delta(s.mean, p && p.mean, 2, 0), 'Mean total score')}
      ${tile('SD', f2(s.sd), delta(s.sd, p && p.sd, 2, 0), 'Standard deviation of total scores')}
      ${tile('Flagged', pct(s.flag), p ? delta(100 * s.flag, 100 * p.flag, 0, 0).replace(/(\d)</, '$1 pts<') : '', 'Students below the cut (' + s.cut + ' of ' + s.k + '), referred for a math support review')}
      ${tile('Items', s.k, delta(s.k, p && p.k, 0, 0), 'Items still scored')}
    </div>`;
  }

  function itemCard(j, showStats = true) {
    const ev = G.answered && G.snap ? G.snap : G, s = stats(ev.key, ev.kept), it = s.items.find((x) => x.j === j), d = distractors(ev.key, ev.kept, j);
    const st = STEMS[j];
    let rows = '';
    st.opts.forEach((o, k) => {
      const keyed = (ev.key[j] >> k) & 1;
      rows += `<tr${keyed ? ' class="td-keyed"' : ''}><th scope="row">${'ABCD'[k]}. ${esc(o)}${keyed ? ' <span class="td-keytag">key</span>' : ''}</th>` +
        d.map((g) => `<td><span class="td-bar"><i style="width:${Math.round(g[k] * 100)}%"></i></span>${Math.round(g[k] * 100)}%</td>`).join('') + '</tr>';
    });
    return `<div class="td-item">
      <div class="td-item-h"><strong>Q${j + 1}</strong> · ${DOMAINS[dom(j)]}${showStats && it ? ` <span class="td-pill">p = ${f2(it.p)}</span> <span class="td-pill">r = ${f2(it.r)}</span>` : ''}</div>
      <div class="td-stem">${esc(st.stem)}</div>
      <div class="td-table"><table><caption>Who chose each option in the low, middle and high scoring thirds (200 students each)</caption>
        <thead><tr><th scope="col">Option</th><th scope="col">Low</th><th scope="col">Middle</th><th scope="col">High</th></tr></thead>
        <tbody>${rows}</tbody></table></div></div>`;
  }

  // ---------- the cases ----------
  // Each choice: label, apply(), points (2 = best, 1 = defensible, 0 = poor), who reacts and what they say.
  const CASES = [
    {
      title: 'The impossible item', who: 'okafor',
      intro: () => `<p>Good morning, ${you()}. Welcome to Northgate. Last month all 600 Grade 7 students took Jordan’s new <strong>30-item math screener</strong>. Students who score below half are referred to our team for a math support review, so these scores matter to families.</p><p>Teachers say Q7 is “impossible”. Only a handful of students got it right. Can you take a look?</p>`,
      evidence: () => itemCard(6),
      ask: 'What should we do with Q7?',
      choices: [
        { label: 'Change the key to C (18)', points: 2, apply: () => { G.key[6] = 1 << 2; }, react: ['jordan', 'Oh no, a typo in the answer key. 3/4 of 24 is 18, of course. Thank you!'], why: 'A miskey shows up as a very low p with a negative item-rest correlation, and the high scorers pile onto one “wrong” option. Re-scoring with the right key turns Q7 into one of the better items, and alpha goes up.' },
        { label: 'Drop Q7 from the scoring', points: 1, apply: () => { G.kept[6] = false; }, react: ['okafor', 'That removes the damage, but we threw away a good item. The top scorers were all choosing C. What does that tell you?'], why: 'Dropping fixes the negative effect, but the item itself was fine. Only the key was wrong. Re-keying to C keeps a useful item.' },
        { label: 'Keep it: Hard items are useful', points: 0, apply: () => {}, react: ['okafor', 'Hard items are useful when strong students get them right. Here the strongest students “fail” Q7. Look at the High column again.'], why: 'p = .06 with a negative r is not a hard item, it is a broken one. 95% of the high scorers chose C, which means C is almost certainly the right answer.' },
      ],
    },
    {
      title: 'The giveaway', who: 'jordan',
      intro: () => `<p>Before you ask: Yes, I know Q12 is easy. Almost everyone gets 7 × 8 right. I put it first on purpose. Some of these kids have real math anxiety, and an easy first question helps them settle in.</p>`,
      evidence: () => itemCard(11),
      ask: 'What do you recommend for Q12?',
      choices: [
        { label: 'Keep it on the paper as an unscored warm-up', points: 2, apply: () => { G.kept[11] = false; }, react: ['jordan', 'I like that. The kids still get their confidence boost, and the score only counts items that tell us something.'], why: 'An item that 98% of students answer correctly has almost no variance, so it can barely discriminate (r ≈ .04). It adds almost nothing to reliability either way. Jordan’s reason for it is psychological, not psychometric, and both needs are met by keeping it unscored.' },
        { label: 'Keep it as a scored item', points: 1, apply: () => {}, react: ['okafor', 'Fine. It doesn’t hurt much, but it doesn’t help us find students who need support either.'], why: 'Keeping it is harmless: An item with almost no variance barely changes alpha or the scores. It just adds a free point for nearly everyone.' },
        { label: 'Remove it from the test', points: 1, apply: () => { G.kept[11] = false; }, react: ['jordan', 'The numbers say it’s fine to cut, I guess. But I worry about the anxious kids starting cold.'], why: 'Statistically this is fine. But the warm-up had a real purpose, and keeping it unscored would have met both goals.' },
      ],
    },
    {
      title: 'Two right answers', who: 'jordan',
      intro: () => `<p>Something odd is going on with Q19. It’s the only item where our <em>best</em> students do worse than our weakest ones. I wanted them to estimate (50 × 20 = 1,000). Was the item too hard?</p>`,
      evidence: () => itemCard(18),
      ask: 'What should we do with Q19?',
      choices: [
        { label: 'Accept both A and B for this year, and reword the item', points: 2, apply: () => { G.key[18] = 1 | 2; }, react: ['jordan', 'Of course: 49 × 21 really is 1,029. The strong students worked it out exactly. Next year I’ll write “Without calculating, which is closest to…”'], why: 'A negative r means the item ranks students in the wrong order. The distractor table shows why: Most high scorers chose B, the exact product. Both answers can be defended, so crediting both is fair to students who already took the test, and rewording fixes it for the future.' },
        { label: 'Drop Q19 from the scoring', points: 2, apply: () => { G.kept[18] = false; }, react: ['okafor', 'A safe call. Nobody is penalized for an ambiguous item. Let’s ask Jordan to rewrite it for next year.'], why: 'Dropping an ambiguous item is a standard and defensible fix. Crediting both A and B would also have kept some of its information.' },
        { label: 'Change the key to B', points: 1, apply: () => { G.key[18] = 1 << 1; }, react: ['jordan', 'But now the students who did exactly what I asked, estimate, are marked wrong.'], why: 'B is a defensible answer, but so is A. Crediting only B penalizes students who followed the instruction to estimate.' },
        { label: 'Keep it: It separates careful students', points: 0, apply: () => {}, react: ['okafor', 'It separates them backwards. A negative r means strong students lose points on this item.'], why: 'An item with a negative item-rest correlation lowers reliability and makes the total score less valid. It should never be left as it is.' },
      ],
    },
    {
      title: 'The distractor nobody picks', who: 'jordan',
      intro: () => `<p>Q24 looks healthy to me, but Dr. Okafor said I should show you the options. Is there anything I should change for next year?</p>`,
      evidence: () => itemCard(23),
      ask: 'What do you recommend for Q24?',
      choices: [
        { label: 'Replace option B (467) with a plausible error, such as 4.6', points: 2, apply: () => {}, react: ['jordan', 'Right, no Grade 7 student thinks 4.67 rounds to 467. With 4.6 (dropping the last digit), all three distractors will be doing some work.'], why: 'Option B was chosen by 0% of students, so Q24 is really a three-option item: A student who guesses has a 1 in 3 chance, not 1 in 4. The item still discriminates well (r ≈ .54), so keep it and fix the distractor. This year’s statistics do not change, because the data are already in.' },
        { label: 'Drop Q24 from the scoring', points: 0, apply: () => { G.kept[23] = false; }, react: ['okafor', 'We just lost one of our best items. Look at r again before cutting.'], why: 'Q24 is one of the strongest items on the test. A non-functioning distractor is a reason to revise the item, not to drop it.' },
        { label: 'Leave it as it is', points: 1, apply: () => {}, react: ['jordan', 'OK. It works fine already, I suppose.'], why: 'The item works, so leaving it is not wrong. But a distractor nobody picks makes guessing easier, and a better distractor is a cheap fix for next year.' },
      ],
    },
    {
      title: 'Alpha if deleted', who: 'okafor', custom: 'drop',
      intro: () => `<p>Here is the full item list. Some items are weak, and you may drop <strong>up to three</strong> more to raise reliability. But the test blueprint says each of the three content areas must keep at least <strong>${MIN_PER_DOMAIN} scored items</strong>, so the screener still covers the curriculum.</p>`,
    },
    {
      title: 'The appeal', who: 'martinez', custom: 'appeal',
      intro: () => `<p>My son Mateo was flagged for a math support review. He scored one point below the cut. He had a fever that week, and his teacher says he’s doing fine in class. Does one point really decide this?</p>`,
    },
    {
      title: 'A shorter test', who: 'fehr', custom: 'sb',
      intro: () => `<p>Good work so far. Now, teachers say the screener takes too long. I’d like a <strong>20-item</strong> version for next year. You psychometrics people always say shorter tests are less reliable. How much less, exactly?</p>`,
    },
  ];

  // ---------- screens ----------
  function intro() {
    host.innerHTML = `<div class="td-cover">
      <div class="td-kicker">Northgate School District · Student Services</div>
      <div class="td-title">The Test Doctor</div>
      <p class="td-lede">You have just joined the student services team as its psychometrics consultant. The team’s new Grade 7 math screener has problems, and families are asking questions. Seven cases are waiting on your desk. Each decision changes the screener’s statistics, live.</p>
      <div class="td-cast">${Object.keys(PEOPLE).map((id) => `<div class="td-castm">${avatar(id, 72)}<strong>${PEOPLE[id].name}</strong><span>${PEOPLE[id].role}</span></div>`).join('')}</div>
      <label class="td-namel">Your name (optional) <input id="td-name" maxlength="30" placeholder="Doctor"></label>
      <button class="btn btn-primary btn-lg" id="td-start">Open the first case</button>
      <p class="td-small">The school district, the people and the students are made up. The 600 students’ answers are simulated, and every statistic is computed from them as you play.</p></div>`;
  }

  function caseScreen() {
    const c = CASES[G.step];
    let h = `<div class="td-case-h"><span>Case ${G.step + 1} of ${CASES.length}</span><strong>${c.title}</strong></div>` + dashboard();
    h += say(c.who, c.intro());
    if (c.custom === 'drop') h += dropScreen();
    else if (c.custom === 'appeal') h += appealScreen();
    else if (c.custom === 'sb') h += sbScreen();
    else {
      h += `<div class="td-evidence"><div class="td-sec">The evidence</div>${c.evidence()}</div>`;
      h += choiceBlock(c.ask, c.choices);
    }
    host.innerHTML = h;
  }

  function choiceBlock(ask, choices) {
    const done = G.answered;
    let h = `<div class="td-choices"><div class="td-sec">${ask}</div>`;
    choices.forEach((ch, i) => {
      const cls = done ? (i === done.i ? ' chosen' : ' faded') : '';
      h += `<button class="td-choice${cls}" data-choice="${i}"${done ? ' disabled' : ''}>${esc(ch.label)}</button>`;
    });
    h += '</div>';
    if (done) {
      const ch = choices[done.i];
      h += say(ch.react[0], `<p>${ch.react[1]}</p>`) + `<div class="td-why td-why-${ch.points}"><strong>${['Not this time', 'Defensible', 'Strong call'][ch.points]}.</strong> ${ch.why}</div>` + nextBtn();
    }
    return h;
  }
  const nextBtn = () => `<div class="td-next"><button class="btn btn-primary" id="td-next">${G.step === CASES.length - 1 ? 'See the board’s verdict' : 'Next case'}</button></div>`;

  function choose(i) {
    const c = CASES[G.step], ch = c.choices[i];
    G.prev = cur(); G.snap = { key: G.key.slice(), kept: G.kept.slice() }; ch.apply();
    G.answered = { i };
    G.log.push({ title: c.title, choice: ch.label, points: ch.points, why: ch.why });
    caseScreen();
  }

  // Case 5: Drop up to three items.
  function dropScreen() {
    const base = cur(), keptNow = G.kept.slice();
    G.drops.forEach((j) => { keptNow[j] = false; });
    const prev = stats(G.key, keptNow), counts = domCount(keptNow);
    const rows = base.items.map((it) => ({ ...it, aid: alphaIfDeleted(G.key, G.kept, it.j) })).sort((a, b) => a.r - b.r);
    let t = '';
    rows.forEach((it) => {
      const on = G.drops.includes(it.j), d = dom(it.j);
      const blocked = !on && (G.drops.length >= 3 || counts[d] <= MIN_PER_DOMAIN);
      t += `<tr class="${on ? 'td-dropped' : ''}"><td><label><input type="checkbox" data-drop="${it.j}"${on ? ' checked' : ''}${blocked || G.answered ? ' disabled' : ''}> Q${it.j + 1}</label></td><td>${DOMAINS[d]}</td><td>${f2(it.p)}</td><td class="${it.r < 0.2 ? 'td-low' : ''}">${f2(it.r)}</td><td class="${it.aid > base.alpha + 0.0005 ? 'td-better' : ''}">${it.aid.toFixed(3)}</td></tr>`;
    });
    let h = `<div class="td-evidence"><div class="td-sec">Every scored item, weakest first</div>
      <div class="td-counts">${DOMAINS.map((n, d) => `<span class="${counts[d] <= MIN_PER_DOMAIN ? 'td-min' : ''}">${n}: ${counts[d]} items${counts[d] <= MIN_PER_DOMAIN ? ' (at the minimum)' : ''}</span>`).join('')}</div>
      <div class="td-preview">Alpha now <strong>${base.alpha.toFixed(3)}</strong> → with your drops <strong>${prev.alpha.toFixed(3)}</strong> · SEM ${f2(prev.sem)} · ${G.drops.length} of 3 dropped</div>
      <div class="td-table td-scroll"><table><thead><tr><th scope="col">Drop?</th><th scope="col">Content area</th><th scope="col">p</th><th scope="col">Item-rest r</th><th scope="col">Alpha if deleted</th></tr></thead><tbody>${t}</tbody></table></div>
      <p class="td-small">Alpha if deleted is the alpha of the test without that item, one item at a time. Green means dropping the item alone would raise alpha.</p></div>`;
    if (!G.answered) h += `<div class="td-next"><button class="btn btn-primary" id="td-dropgo">${G.drops.length ? 'Drop ' + G.drops.length + ' item' + (G.drops.length > 1 ? 's' : '') : 'Keep every item'}</button></div>`;
    else h += say(G.answered.react[0], `<p>${G.answered.react[1]}</p>`) + `<div class="td-why td-why-${G.answered.points}"><strong>${['Not this time', 'Defensible', 'Strong call'][G.answered.points]}.</strong> ${G.answered.why}</div>` + nextBtn();
    return h;
  }
  function dropGo() {
    const before = cur();
    G.prev = before;
    const helpful = G.drops.filter((j) => alphaIfDeleted(G.key, G.kept, j) > before.alpha + 0.0005);
    G.drops.forEach((j) => { G.kept[j] = false; });
    const after = cur();
    let points, react, why;
    if (!G.drops.length) { points = 1; react = ['okafor', 'Keeping everything is defensible: Each item covers some of the curriculum. But a few of them are adding noise.']; why = 'Items with item-rest r below about .20 add little but noise. Dropping one or two raises alpha a little, as long as the blueprint is still covered.'; }
    else if (helpful.length === G.drops.length && after.alpha > before.alpha) { points = 2; react = ['okafor', `Good choices. Alpha went from ${before.alpha.toFixed(3)} to ${after.alpha.toFixed(3)}, and every content area is still covered.`]; why = 'You dropped only items whose removal raises alpha (low item-rest r), and you stayed within the blueprint. Notice how small the gain is: A few weak items in a 30-item test do little harm. Content coverage limits what you can drop, and that matters as much as alpha.'; }
    else if (after.alpha > before.alpha) { points = 1; react = ['okafor', 'Alpha went up overall, but one of your drops was a working item. Check the alpha-if-deleted column.']; why = 'Some of the items you dropped were pulling their weight. Alpha if deleted tells you, one item at a time, which drops actually help.'; }
    else { points = 0; react = ['okafor', `Alpha went <em>down</em>, from ${before.alpha.toFixed(3)} to ${after.alpha.toFixed(3)}. We lost good items.`]; why = 'Dropping items with a healthy item-rest r lowers reliability, because the test gets shorter without getting more consistent.'; }
    G.answered = { react, why, points };
    G.log.push({ title: CASES[4].title, choice: G.drops.length ? 'Dropped ' + G.drops.map((j) => 'Q' + (j + 1)).join(', ') : 'Kept every item', points, why });
    caseScreen();
  }

  // Case 6: The appeal. Students compute the SEM and read a band.
  function appealScreen() {
    const s = cur(), x = s.cut - 1;
    let h = `<div class="td-evidence"><div class="td-sec">Mateo’s file</div>
      <p>Mateo’s score: <strong>${x} out of ${s.k}</strong>. The cut is ${s.cut}, so he was flagged. On the current screener, the SD of total scores is <strong>${f2(s.sd)}</strong> and alpha is <strong>${f2(s.alpha)}</strong>.</p>
      <div class="td-calc"><label>First, compute the standard error of measurement: SEM = SD × √(1 − alpha) = <input id="td-sem" inputmode="decimal" size="6" ${G.semOK ? `value="${f2(s.sem)}" disabled` : ''}></label> <button class="btn btn-sm btn-outline-primary" id="td-semgo"${G.semOK ? ' disabled' : ''}>Check</button> <span id="td-semmsg" class="td-msg">${G.semOK ? '✓ Right.' : ''}</span></div>`;
    if (G.semOK) h += band(x, s);
    h += '</div>';
    if (G.semOK) h += choiceBlock('What do you tell Ms. Martínez?', APPEAL);
    return h;
  }
  function band(x, s) {
    const lo = x - 1.96 * s.sem, hi = x + 1.96 * s.sem, W = 560, Hh = 96, L = 24, Rr = 24;
    const min = Math.max(0, Math.floor(lo) - 2), max = Math.min(s.k, Math.ceil(hi) + 2);
    const px = (v) => L + (v - min) / (max - min) * (W - L - Rr);
    let ticks = '';
    for (let v = min; v <= max; v++) ticks += `<line x1="${px(v)}" x2="${px(v)}" y1="60" y2="65" stroke="#5B6B7F"/><text x="${px(v)}" y="79" text-anchor="middle" class="td-tick">${v}</text>`;
    return `<svg viewBox="0 0 ${W} ${Hh}" class="td-band" role="img" aria-label="Mateo's score of ${x} with a 95 percent band from ${lo.toFixed(1)} to ${hi.toFixed(1)}; the cut of ${s.cut} is inside the band">
      <line x1="${L}" x2="${W - Rr}" y1="60" y2="60" stroke="#5B6B7F"/>${ticks}
      <rect x="${px(lo)}" y="40" width="${px(hi) - px(lo)}" height="14" rx="7" fill="#86b6ef" opacity=".55"/>
      <circle cx="${px(x)}" cy="47" r="6" fill="#1c5cab" stroke="#fff" stroke-width="2"/>
      <line x1="${px(s.cut - 0.5)}" x2="${px(s.cut - 0.5)}" y1="18" y2="62" stroke="#c0302b" stroke-width="2" stroke-dasharray="4 3"/>
      <text x="${px(s.cut - 0.5) + 6}" y="26" class="td-axis" fill="#c0302b">Cut (${s.cut})</text>
      <text x="${px(x) + 4}" y="31" text-anchor="end" class="td-axis">Mateo</text></svg>
      <p class="td-small">The dot is Mateo’s observed score. The band is his score ± 1.96 SEM, from ${lo.toFixed(1)} to ${hi.toFixed(1)}: The range where his true score plausibly lies.</p>`;
  }
  const APPEAL = [
    { label: 'The band includes the cut, so gather more evidence before deciding', points: 2, apply: () => {}, react: ['martinez', 'Thank you. So the score is a starting point, not a verdict. I’m glad his teacher’s view will count.'], why: 'A one-point gap is well inside the SEM. Mateo’s true score could easily be on either side of the cut. Good practice is to treat scores near the cut as uncertain and combine them with other evidence: Classroom work, a teacher report, or a parallel form on another day.' },
    { label: 'Uphold the flag: His score is below the cut', points: 0, apply: () => {}, react: ['martinez', 'So a fever and one point decide my son’s placement?'], why: 'An observed score is a true score plus error. With this SEM, a one-point difference tells us almost nothing about which side of the cut Mateo’s true score is on.' },
    { label: 'Remove the flag: He was sick', points: 0, apply: () => {}, react: ['okafor', 'We can’t override scores on a parent’s word alone. What if he really does need support?'], why: 'The score is uncertain in both directions. Removing the flag is as unsupported as keeping it. The fix is more evidence, not a different single decision.' },
    { label: 'Retest him with the same form next week', points: 1, apply: () => {}, react: ['okafor', 'A second score helps, but he has seen these exact items now.'], why: 'A retest adds information, but with the same form, practice and memory effects inflate the second score. A parallel form or other evidence is better.' },
  ];

  // Case 7: Spearman-Brown.
  function sbScreen() {
    const s = cur(), n = 20 / s.k, pred = (n * s.alpha) / (1 + (n - 1) * s.alpha);
    let h = `<div class="td-evidence"><div class="td-sec">Predict, then check</div>
      <p>The screener now has <strong>${s.k} scored items</strong> and alpha = <strong>${s.alpha.toFixed(3)}</strong>. A 20-item form is <em>n</em> = 20 / ${s.k} = ${n.toFixed(3)} times as long.</p>
      <div class="td-calc"><label>Spearman–Brown: alpha<sub>new</sub> = <em>n</em> × alpha / (1 + (<em>n</em> − 1) × alpha) = <input id="td-sb" inputmode="decimal" size="6" ${G.sbOK ? `value="${pred.toFixed(3)}" disabled` : ''}></label> <button class="btn btn-sm btn-outline-primary" id="td-sbgo"${G.sbOK ? ' disabled' : ''}>Check</button> <span id="td-sbmsg" class="td-msg">${G.sbOK ? '✓ Right.' : ''}</span></div>`;
    if (G.sbOK) {
      const r = shortForms(s);
      h += `<div class="td-sbres">
        <div><span>Spearman–Brown prediction</span><strong>${pred.toFixed(3)}</strong></div>
        <div><span>Average of 200 random 20-item forms</span><strong>${r.random.toFixed(3)}</strong></div>
        <div><span>The 20 items with the highest item-rest r</span><strong>${r.best.toFixed(3)}</strong></div></div>
        <p class="td-small">Spearman–Brown assumes the items you remove are like the ones you keep. Random forms match the prediction closely. Choosing the strongest items does better than predicted, but those items were chosen on this same sample, so some of that gain will shrink with next year’s students. With 20 items, the SEM in raw-score points also changes, and more students will land near the cut.</p>`;
    }
    h += '</div>';
    if (G.sbOK) h += choiceBlock('What do you recommend to Mr. Fehr?', SB);
    return h;
  }
  function shortForms(s) {
    let sum = 0, cnt = 0, save = seed;
    seed = 2027;
    for (let t = 0; t < 200; t++) {
      const pick = s.idx.slice(), kk = Array(J).fill(false);
      for (let i = pick.length - 1; i > 0; i--) { const r = Math.floor(rnd() * (i + 1)); [pick[i], pick[r]] = [pick[r], pick[i]]; }
      pick.length = 20;
      pick.forEach((j) => { kk[j] = true; });
      sum += stats(G.key, kk).alpha; cnt++;
    }
    seed = save;
    const top = s.items.slice().sort((a, b) => b.r - a.r).slice(0, 20), kb = Array(J).fill(false);
    top.forEach((it) => { kb[it.j] = true; });
    return { random: sum / cnt, best: stats(G.key, kb).alpha };
  }
  const SB = [
    { label: 'Build the 20-item form from strong items, keep the blueprint, and check it on new students', points: 2, apply: () => {}, react: ['fehr', 'Shorter, and you’ll tell me how well it works next fall. That I can sell to the teachers.'], why: 'A well-built short form loses less reliability than Spearman–Brown predicts for random items. But the gain must be confirmed on a new sample, and every content area still needs items.' },
    { label: 'Keep all items: The screener drives referrals, so precision matters most', points: 2, apply: () => {}, react: ['fehr', 'Fair enough. I’ll tell the teachers the extra ten minutes buys us fewer wrong referrals.'], why: 'For decisions about individual students, many programs aim for reliability around .90. Keeping the full form is a defensible trade of time for precision.' },
    { label: 'Use any 20 items: Reliability barely changes', points: 0, apply: () => {}, react: ['okafor', 'Barely? Look at the prediction again, and think about the students near the cut.'], why: 'Reliability drops when a test gets shorter, and for screening, even a few hundredths matter for students near the cut. Which items you keep also matters, for reliability and for content coverage.' },
  ];

  // ---------- ending ----------
  function verdict() {
    const s = cur(), s0 = stats(startKey(), Array(J).fill(true));
    const pts = G.log.reduce((a, l) => a + l.points, 0), max = CASES.length * 2;
    const rank = pts >= max - 1 ? ['Test Doctor', '🩺'] : pts >= max - 4 ? ['Senior consultant', '📊'] : pts >= max - 7 ? ['Associate consultant', '📋'] : ['Intern, with potential', '📎'];
    const line = pts >= max - 1 ? `Outstanding work, ${you()}. The screener is fairer and more precise, and families get honest answers. The board wants you back next year.` : pts >= max - 4 ? `Strong work, ${you()}. A couple of calls were debatable, but the screener is in much better shape.` : `Thank you, ${you()}. Some of these calls would worry the board. Read the feedback below and try the cases again.`;
    let rows = '';
    G.log.forEach((l, i) => { rows += `<tr><td>${i + 1}. ${l.title}</td><td>${esc(l.choice)}</td><td class="td-pts td-why-${l.points}">${['✗', '◐', '✓'][l.points]} ${l.points}/2</td></tr>`; });
    host.innerHTML = `<div class="td-case-h"><span>The board’s verdict</span><strong>${rank[1]} ${rank[0]}</strong></div>
      ${say('okafor', `<p>${line}</p>`)}
      <div class="td-compare"><div><span>Alpha</span><strong>${f2(s0.alpha)} → ${f2(s.alpha)}</strong></div><div><span>SEM</span><strong>${f2(s0.sem)} → ${f2(s.sem)}</strong></div><div><span>Students flagged</span><strong>${pct(s0.flag)} → ${pct(s.flag)}</strong></div><div><span>Scored items</span><strong>${s0.k} → ${s.k}</strong></div><div><span>Your score</span><strong>${pts} / ${max}</strong></div></div>
      <div class="td-table"><table class="td-log"><thead><tr><th scope="col">Case</th><th scope="col">Your call</th><th scope="col">Points</th></tr></thead><tbody>${rows}</tbody></table></div>
      <details class="td-review"><summary>Why each call scored as it did</summary><ol>${G.log.map((l) => `<li><strong>${l.title}:</strong> ${l.why}</li>`).join('')}</ol></details>
      <div class="td-next"><button class="btn btn-primary" id="td-again">Play again</button></div>`;
    host.scrollIntoView({ block: 'start' });
  }

  // ---------- events ----------
  function render() { if (G.step < 0) intro(); else if (G.step >= CASES.length) verdict(); else caseScreen(); }
  host.addEventListener('click', (e) => {
    const b = e.target.closest('button');
    if (!b) return;
    if (b.id === 'td-start') { const v = (host.querySelector('#td-name') || {}).value || ''; G.name = v.trim(); G.step = 0; render(); host.scrollIntoView({ block: 'start' }); }
    else if (b.dataset.choice != null) { const c = CASES[G.step]; const list = c.custom === 'appeal' ? APPEAL : c.custom === 'sb' ? SB : c.choices; if (c.custom) { G.prev = cur(); const ch = list[+b.dataset.choice]; G.answered = { i: +b.dataset.choice }; G.log.push({ title: c.title, choice: ch.label, points: ch.points, why: ch.why }); render(); } else choose(+b.dataset.choice); }
    else if (b.id === 'td-next') { G.step++; G.answered = false; G.prev = null; render(); host.scrollIntoView({ block: 'start' }); }
    else if (b.id === 'td-dropgo') dropGo();
    else if (b.id === 'td-semgo') {
      const v = parseFloat(host.querySelector('#td-sem').value), s = cur();
      if (Math.abs(v - s.sem) <= 0.06) { G.semOK = true; render(); }
      else host.querySelector('#td-semmsg').textContent = isNaN(v) ? 'Enter a number.' : 'Not quite. Take the square root of (1 − alpha) first, then multiply by the SD.';
    } else if (b.id === 'td-sbgo') {
      const s = cur(), n = 20 / s.k, pred = (n * s.alpha) / (1 + (n - 1) * s.alpha), v = parseFloat(host.querySelector('#td-sb').value);
      if (Math.abs(v - pred) <= 0.006) { G.sbOK = true; render(); }
      else host.querySelector('#td-sbmsg').textContent = isNaN(v) ? 'Enter a number.' : 'Not quite. Compute n × alpha on top and 1 + (n − 1) × alpha below, then divide.';
    } else if (b.id === 'td-again') { G = fresh(); G.step = -1; render(); host.scrollIntoView({ block: 'start' }); }
  });
  host.addEventListener('change', (e) => {
    const j = e.target.dataset && e.target.dataset.drop;
    if (j == null) return;
    const jj = +j;
    G.drops = e.target.checked ? G.drops.concat(jj) : G.drops.filter((x) => x !== jj);
    render();
  });
  host.addEventListener('keydown', (e) => {
    if (e.key !== 'Enter') return;
    if (e.target.id === 'td-sem') host.querySelector('#td-semgo').click();
    if (e.target.id === 'td-sb') host.querySelector('#td-sbgo').click();
  });

  G = fresh(); G.step = -1; render();
})();
