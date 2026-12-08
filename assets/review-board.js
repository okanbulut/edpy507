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

  // The questions are encrypted so students can't read them before class.
  // To change them, edit the private questions.json and run
  // tools/lock-review-board.mjs (see the comment there).
  const LOCKED = { salt: 'uYjph6/etzdHmZKiqlUSTg==', iv: 'AObybLGJH8dXiYe9', data:
    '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' +
    'nr7aQ1EqgdAGrqSkS8GSpco=' };
  let Q = null;
  const PASS = 'edpy507-review-board-pass'; // remembered on the classroom computer only
  const b64 = (s) => Uint8Array.from(atob(s), (c) => c.charCodeAt(0));
  async function unlock(pass) {
    const enc = new TextEncoder();
    const base = await crypto.subtle.importKey('raw', enc.encode(pass.trim().toLowerCase()), 'PBKDF2', false, ['deriveKey']);
    const key = await crypto.subtle.deriveKey({ name: 'PBKDF2', salt: b64(LOCKED.salt), iterations: 200000, hash: 'SHA-256' }, base, { name: 'AES-GCM', length: 256 }, false, ['decrypt']);
    const out = await crypto.subtle.decrypt({ name: 'AES-GCM', iv: b64(LOCKED.iv) }, key, b64(LOCKED.data));
    Q = JSON.parse(new TextDecoder().decode(out));
    Q.forEach((col) => col.forEach((it) => { if (it.img === '@icc') it.img = iccSvg; }));
  }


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
        <button class="btn btn-sm btn-outline-secondary" id="rb-lockbtn" title="Hide the questions again on this computer">Lock</button>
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

  function lockScreen(msg) {
    let h = '<div class="rb-lockwrap"><div class="rb-grid rb-locked" aria-hidden="true">';
    CATS.forEach((c) => { h += `<div class="rb-cat">${esc(c)}</div>`; });
    POINTS.forEach((p) => CATS.forEach(() => { h += `<div class="rb-cell"><span class="rb-pts">${p}</span></div>`; }));
    h += `</div><div class="rb-lock"><div class="rb-lock-icon" aria-hidden="true">🔒</div><strong>We play this game together in class</strong>
      <p>The questions open in class. Your instructor will unlock the board on the projector.</p>
      <form id="rb-unlock"><label for="rb-pass">Instructor passcode</label>
      <span><input id="rb-pass" type="password" autocomplete="off"><button class="btn btn-primary" type="submit">Unlock</button></span></form>
      ${msg ? `<p class="rb-lock-msg">${msg}</p>` : ''}</div></div>`;
    host.innerHTML = h;
  }
  const render = () => (!Q ? lockScreen() : view ? question() : board());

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
    if (b.id === 'rb-lockbtn') { Q = null; view = null; try { localStorage.removeItem(PASS); } catch (err) { /* no storage */ } render(); return; }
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

  host.addEventListener('submit', async (e) => {
    if (e.target.id !== 'rb-unlock') return;
    e.preventDefault();
    const pass = host.querySelector('#rb-pass').value;
    try { await unlock(pass); try { localStorage.setItem(PASS, pass); } catch (err) { /* no storage */ } render(); }
    catch (err) { lockScreen('That passcode didn’t work. Try again.'); }
  });

  (async () => {
    let saved = null;
    try { saved = localStorage.getItem(PASS); } catch (e) { /* no storage */ }
    if (saved) { try { await unlock(saved); } catch (e) { Q = null; } }
    render();
  })();
})();
