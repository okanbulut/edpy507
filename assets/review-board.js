// IRT Review Board: A points-board quiz game the instructor runs in class.
// Plain JS, no libraries. The board remembers which questions were played
// (in this browser only), so a reload in the middle of a game is safe.
(() => {
  const host = document.getElementById('review-board');
  if (!host) return;

  const CATS = ['Category 1', 'Category 2', 'Category 3', 'Category 4'];
  const POINTS = [100, 200, 400, 600, 800];
  const KEY = 'edpy507-review-board-v1';
  const TF = ['True', 'False'];

  // A small ICC (logistic, a = 1, b = 0) for one question.
  const iccSvg = (() => {
    const W = 420, H = 260, L = 52, R = 14, T = 14, B = 46;
    const x = (t) => L + (t + 6) / 12 * (W - L - R);
    const y = (p) => T + (1 - p) * (H - T - B);
    let d = '';
    for (let t = -6; t <= 6.001; t += 0.1) d += (d ? 'L' : 'M') + x(t).toFixed(1) + ',' + y(1 / (1 + Math.exp(-t))).toFixed(1);
    let ax = '';
    [-6, -4, -2, 0, 2, 4, 6].forEach((t) => { ax += `<line x1="${x(t)}" x2="${x(t)}" y1="${y(0)}" y2="${y(0) + 5}" stroke="#5B6B7F"/><text x="${x(t)}" y="${y(0) + 19}" text-anchor="middle" class="rb-tick">${t < 0 ? '−' + (-t) : t}</text>`; });
    [0, 0.5, 1].forEach((p) => { ax += `<line x1="${L}" x2="${W - R}" y1="${y(p)}" y2="${y(p)}" stroke="#E3EDF6"/><text x="${L - 8}" y="${y(p) + 4}" text-anchor="end" class="rb-tick">${p.toFixed(1)}</text>`; });
    return `<svg viewBox="0 0 ${W} ${H}" class="rb-icc" role="img" aria-label="An S-shaped item characteristic curve that rises from 0 at theta = −6 to 1 at theta = 6, crossing 0.5 at theta = 0, with a lower asymptote at 0">
      ${ax}<line x1="${L}" x2="${W - R}" y1="${y(0)}" y2="${y(0)}" stroke="#5B6B7F"/><line x1="${L}" x2="${L}" y1="${y(0)}" y2="${y(1)}" stroke="#5B6B7F"/>
      <path d="${d}" fill="none" stroke="#1F6FB5" stroke-width="2.5"/>
      <text x="${(L + W - R) / 2}" y="${H - 6}" text-anchor="middle" class="rb-axis">Latent trait (θ)</text>
      <text transform="translate(14 ${(T + H - B) / 2}) rotate(-90)" text-anchor="middle" class="rb-axis">Probability of success</text></svg>`;
  })();

  // Questions by [category][row]. ans is the index of the right option.
  const Q = [
    [
      { q: 'The “a” parameter in IRT represents the discriminatory power of an item.', opts: TF, ans: 0,
        why: 'The a parameter is the slope of the ICC and shows how well an item discriminates. The steeper the slope (the higher a), the higher the discrimination.' },
      { q: 'We apply the natural logarithm to obtain log-odds because it places the odds on a continuous, symmetrical scale.', opts: TF, ans: 0,
        why: 'Odds (the probability of a correct answer divided by the probability of an incorrect one) have a skewed distribution, which makes calculations difficult. Taking the natural logarithm gives the log-odds (logit), which is symmetrical and centred on zero.' },
      { q: 'Which of the following IRT models is the most restrictive in terms of model assumptions?', opts: ['1PL model', '2PL model', '3PL model', 'Rasch model'], ans: 3,
        why: 'The Rasch model assumes no guessing (c = 0) and the same discrimination for every item, fixed at 1. It does not even estimate a or c, so it is the most restrictive model. (Please don’t say this to Rasch followers…)' },
      { q: 'Which of the following IRT models does NOT include item discrimination parameters?', opts: ['Rasch and 1PL models', '1PL and 2PL models', '2PL and 3PL models', 'None of the above'], ans: 3,
        why: 'All IRT models involve discrimination. In the Rasch model a = 1, in the 1PL model a single a is estimated for all items, and in the 2PL and 3PL models each item has its own a.' },
      { q: 'If the difficulty parameter of an item from the 3PL model is b = 0.5, item information is at its maximum at:', opts: ['θ = −0.5', 'θ = 0', 'θ = 0.5', 'Cannot be determined without further information'], ans: 3,
        why: 'With guessing, the information peak of a 3PL item sits a little above b, and where exactly depends on a and c too. We would need all three parameters (difficulty, discrimination and guessing) to answer.' },
    ],
    [
      { q: 'In IRT, examinees’ latent trait levels are expected to change depending on which items we use on the test.', opts: TF, ans: 1,
        why: 'Remember the parameter invariance assumption: Latent trait levels are invariant over different samples of items from the population of items that measure the same trait.' },
      { q: 'According to IRT, the item characteristic curve (ICC) should be a monotonically decreasing, S-shaped curve.', opts: TF, ans: 1,
        why: 'An ICC is a monotonically increasing, S-shaped curve. As the latent trait increases, the probability of success should also increase.' },
      { q: 'Which IRT assumption requires that there be no relationship between an examinee’s responses to different items, after taking their latent trait level into account?', opts: ['Unidimensionality', 'The nature of the ICC', 'Local independence', 'Parameter invariance'], ans: 2,
        why: 'Under local independence, the latent trait alone explains how an examinee answers the items, so the items cannot be connected to each other. A typical violation is a reading passage followed by several related questions.' },
      { q: 'Based on the shape of the item characteristic curve below, which model(s) could possibly be used?', img: iccSvg, opts: ['Only the Rasch model', 'Rasch or 1PL models', '1PL, 2PL, or 3PL models', 'Rasch, 1PL, 2PL, or 3PL models'], ans: 3,
        why: 'Any of the models could produce this ICC. There is no guessing in the curve, but a 3PL item can simply have c = 0.' },
      { q: 'If the conditional standard error of measurement (cSEM) is 0.667 for an examinee with θ = 0, how much test information is there for this examinee?', opts: ['0', '0.333', '0.667', '1.50', '2.25'], ans: 4,
        why: 'SE(θ) = 1 / √I(θ). So 0.667 = 1 / √I(θ), which gives √I(θ) = 1 / 0.667 = 1.5 and I(θ) = 1.5² = 2.25.' },
    ],
    [
      { q: 'In IRT, the difficulty parameter and the latent trait are on the same logit scale.', opts: TF, ans: 0,
        why: 'Item difficulty (item location) and the latent trait are placed on the same logit scale, which typically runs from about −5 to 5.' },
      { q: 'IRT can be used to obtain latent trait estimates that are comparable across multiple time points or occasions.', opts: TF, ans: 0,
        why: 'Because of parameter invariance for latent traits, we should get roughly the same latent trait level on each occasion, regardless of which items we use.' },
      { q: 'When item parameters from a test appear to depend on examinees’ demographic background, we can conclude that the assumption of __________ is violated.', opts: ['unidimensionality', 'item parameter invariance', 'person parameter invariance', 'non-speeded test administration'], ans: 1,
        why: 'IRT assumes that item parameters do not differ across subgroups of the population (for example, by gender or ethnic group). If they do, item parameter invariance is violated.' },
      { q: 'Low test information at a particular latent trait level would NOT be related to …', opts: ['a lack of high-quality items targeting that θ.', 'an inadequate number of items on the test.', 'items with high guessing parameters.', 'using the 3PL model rather than the 1PL or 2PL model.'], ans: 3,
        why: 'Choosing the 3PL model over the 1PL or 2PL model is not what makes information low. It may even help, because it takes guessing into account.' },
      { q: 'If the 95% confidence interval for a latent trait is θ = −1.5 to θ = 1.5, what is the conditional standard error of measurement for θ? (Hint: The 95% CI is θ ± 1.96 × cSEM.)', opts: ['0', '0.675', '0.765', '1.5'], ans: 2,
        why: 'θ is the middle of the interval: (1.5 + (−1.5)) / 2 = 0. Then 1.5 = 0 + 1.96 × cSEM, so cSEM = 1.5 / 1.96 = 0.765.' },
    ],
    [
      { q: 'The unit of analysis in IRT is the entire test.', opts: TF, ans: 1,
        why: 'The unit of analysis in IRT is the item, not the entire test. Classical test theory (CTT) uses the entire test as the unit of analysis.' },
      { q: 'Violating the unidimensionality assumption in IRT would consistently yield higher (over-estimated) latent trait estimates.', opts: TF, ans: 1,
        why: 'Violating unidimensionality does bias the latent trait estimates, but we cannot say whether the bias is positive or negative. We might over- or under-estimate the trait.' },
      { q: 'Which IRT model(s) assume that all items have the same discrimination and guessing parameters?', opts: ['Only the 2PL model', '1PL and 2PL models', 'Rasch and 1PL models', 'Rasch, 1PL, and 2PL models'], ans: 2,
        why: 'Both models fix discrimination to be equal across items (the 1PL estimates one common a, the Rasch model sets a = 1) and treat guessing as zero (c = 0).' },
      { q: '…………… can be used to determine the extent to which two test forms are parallel in IRT.', opts: ['The test characteristic curve', 'The item characteristic curve', 'The test information function', 'The item information function'], ans: 2,
        why: 'The test information function (TIF) shows whether two forms cover a similar range of latent trait levels with similar precision (information).' },
      { q: 'If two examinees have the same latent trait (θ), which of the following models would ensure that they obtain the same raw score?', opts: ['Rasch model', 'Rasch and 1PL models', 'Rasch, 1PL, and 2PL models', 'None of the above'], ans: 1,
        why: 'In the Rasch and 1PL models every item has the same discrimination and there is no guessing, so each raw score corresponds to one θ, even though an IRT model is used to estimate it.' },
    ],
  ];

  // ---------- state ----------
  const blank = () => ({ played: {}, teams: 0, scores: [] });
  let S = blank();
  try { const s = JSON.parse(localStorage.getItem(KEY)); if (s && s.played) S = Object.assign(blank(), s); } catch (e) { /* no storage */ }
  const save = () => { try { localStorage.setItem(KEY, JSON.stringify(S)); } catch (e) { /* no storage */ } };
  const id = (c, r) => c + '-' + r;
  const esc = (t) => String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;');
  const L = 'ABCDE';
  let view = null; // { c, r, shown }
  let armed = false; // "New game" asks for a second click

  const teamName = (i) => 'Group ' + (i + 1);
  const fixScores = () => { while (S.scores.length < S.teams) S.scores.push(0); };

  function scoreboard() {
    if (!S.teams) return '';
    fixScores();
    let h = '<div class="rb-scores">';
    for (let i = 0; i < S.teams; i++) {
      h += `<div class="rb-team"><span class="rb-tname">${teamName(i)}</span><span class="rb-tscore">${S.scores[i]}</span>
        <span class="rb-adj"><button class="rb-mini" data-adj="${i}" data-d="-100" aria-label="Take 100 points from ${teamName(i)}">−100</button><button class="rb-mini" data-adj="${i}" data-d="100" aria-label="Give 100 points to ${teamName(i)}">+100</button></span></div>`;
    }
    return h + '</div>';
  }

  function toolbar() {
    let opt = '<option value="0">Off (I keep score)</option>';
    for (let n = 2; n <= 8; n++) opt += `<option value="${n}"${S.teams === n ? ' selected' : ''}>${n} groups</option>`;
    const left = 20 - Object.keys(S.played).length;
    return `<div class="rb-bar">
      <span class="rb-left">${left === 0 ? 'All questions played' : left + ' of 20 questions left'}</span>
      <span class="rb-tools">
        <label>Scoreboard <select id="rb-teams">${opt.replace('value="0"', 'value="0"' + (S.teams ? '' : ' selected'))}</select></label>
        <button class="btn btn-sm btn-outline-primary" id="rb-full">Full screen</button>
        <button class="btn btn-sm btn-outline-secondary" id="rb-reset">${armed ? 'Click again to reset' : 'New game'}</button>
      </span></div>`;
  }

  function board() {
    let h = toolbar() + scoreboard() + '<div class="rb-grid" role="grid">';
    CATS.forEach((c) => { h += `<div class="rb-cat" role="columnheader">${esc(c)}</div>`; });
    POINTS.forEach((p, r) => {
      CATS.forEach((c, ci) => {
        const pl = S.played[id(ci, r)];
        const who = pl && pl.team != null ? `<span class="rb-who">${pl.team < 0 ? 'No one' : teamName(pl.team)}</span>` : '';
        h += `<button class="rb-cell${pl ? ' played' : ''}" data-c="${ci}" data-r="${r}" aria-label="${esc(c)}, ${p} points${pl ? ', already played' : ''}">
          ${pl ? `<span class="rb-pts">${p}</span><span class="rb-done">✓ Played</span>${who}` : `<span class="rb-pts">${p}</span>`}</button>`;
      });
    });
    host.innerHTML = h + '</div>';
  }

  function question() {
    const { c, r, shown } = view;
    const it = Q[c][r], p = POINTS[r], pl = S.played[id(c, r)];
    let h = toolbar() + scoreboard() + `<div class="rb-q">
      <div class="rb-qhead"><span>${esc(CATS[c])}</span><span class="rb-qpts">${p} points</span></div>
      <div class="rb-qtext">${esc(it.q)}</div>${it.img ? `<div class="rb-img">${it.img}</div>` : ''}
      <ol class="rb-opts${it.opts.length === 2 ? ' tf' : ''}">`;
    it.opts.forEach((o, i) => {
      const cls = shown ? (i === it.ans ? ' right' : ' dim') : '';
      h += `<li class="rb-opt${cls}"><span class="rb-letter">${it.opts.length === 2 ? '' : L[i]}</span>${esc(o)}${shown && i === it.ans ? ' <span class="rb-tick-ok">✓</span>' : ''}</li>`;
    });
    h += '</ol>';
    if (!shown) {
      h += `<div class="rb-actions"><button class="btn btn-primary btn-lg" id="rb-show">Show the answer</button>
        <button class="btn btn-outline-secondary" id="rb-back-free">Back to the board (not played)</button></div>`;
    } else {
      h += `<div class="rb-why"><strong>Correct answer: ${it.opts.length === 2 ? '' : L[it.ans] + '. '}${esc(it.opts[it.ans])}</strong><p>${esc(it.why)}</p></div>`;
      if (S.teams) {
        h += `<div class="rb-award"><span>Who gets the ${p} points?</span>`;
        for (let i = 0; i < S.teams; i++) h += `<button class="btn btn-sm ${pl && pl.team === i ? 'btn-success' : 'btn-outline-success'}" data-award="${i}">${teamName(i)}</button>`;
        h += `<button class="btn btn-sm ${pl && pl.team === -1 ? 'btn-secondary' : 'btn-outline-secondary'}" data-award="-1">No one</button></div>`;
      }
      h += `<div class="rb-actions"><button class="btn btn-primary btn-lg" id="rb-back">Back to the board</button>
        ${pl ? '<button class="btn btn-outline-secondary" id="rb-unplay">Mark as not played</button>' : ''}</div>`;
    }
    host.innerHTML = h + '</div>';
    host.scrollIntoView({ block: 'start' });
  }

  const render = () => (view ? question() : board());

  function award(team) {
    const k = id(view.c, view.r), p = POINTS[view.r], pl = S.played[k] || {};
    if (pl.team != null && pl.team >= 0) S.scores[pl.team] -= p; // undo an earlier award
    S.played[k] = { team };
    if (team >= 0) S.scores[team] += p;
    save(); render();
  }

  host.addEventListener('click', (e) => {
    const b = e.target.closest('button');
    if (!b) return;
    if (b.id !== 'rb-reset') armed = false;
    if (b.classList.contains('rb-cell')) {
      const c = +b.dataset.c, r = +b.dataset.r;
      view = { c, r, shown: !!S.played[id(c, r)] };
    } else if (b.id === 'rb-show') {
      view.shown = true;
      if (!S.played[id(view.c, view.r)]) S.played[id(view.c, view.r)] = { team: null };
      save();
    } else if (b.id === 'rb-back' || b.id === 'rb-back-free') {
      view = null;
    } else if (b.id === 'rb-unplay') {
      const k = id(view.c, view.r), pl = S.played[k];
      if (pl && pl.team >= 0) S.scores[pl.team] -= POINTS[view.r];
      delete S.played[k]; save(); view = null;
    } else if (b.dataset.award != null) {
      award(+b.dataset.award); return;
    } else if (b.dataset.adj != null) {
      fixScores(); S.scores[+b.dataset.adj] += +b.dataset.d; save();
    } else if (b.id === 'rb-reset') {
      if (!armed) { armed = true; render(); return; }
      S = Object.assign(blank(), { teams: S.teams }); view = null; armed = false; save();
    } else if (b.id === 'rb-full') {
      const el = host;
      if (document.fullscreenElement) document.exitFullscreen();
      else if (el.requestFullscreen) el.requestFullscreen();
      return;
    } else return;
    render();
  });

  host.addEventListener('change', (e) => {
    if (e.target.id === 'rb-teams') { S.teams = +e.target.value; fixScores(); save(); render(); }
  });

  document.addEventListener('keydown', (e) => {
    if (!view) return;
    if (e.key === 'Escape' && !document.fullscreenElement) { view = null; render(); }
    if ((e.key === ' ' || e.key === 'Enter') && !view.shown && document.activeElement === document.body) {
      e.preventDefault(); host.querySelector('#rb-show').click();
    }
  });

  render();
})();
