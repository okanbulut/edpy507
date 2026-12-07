// EDPY 507 site helpers: "This week" card, self-check questions and glossary hover cards.
(function () {
  const offset = (document.querySelector('meta[name="quarto:offset"]') || {}).content || './';

  // ---- 1. This week card (home page). Keep SCHEDULE in step with schedule.qmd. --
  const SCHEDULE = [
    ['2027-01-06', 1, 'Introduction to Measurement Theory', null],
    ['2027-01-13', 2, 'Classical Test Theory', null],
    ['2027-01-20', 3, 'Scaling Using CTT; Item Analysis', null],
    ['2027-01-27', null, 'No lecture', 'CTT Quiz (25%)'],
    ['2027-02-03', 4, 'Item Response Theory', null],
    ['2027-02-10', 5, 'Scaling Using IRT; Item Analysis, Part I', null],
    ['2027-02-17', null, 'Reading Week: No class', null],
    ['2027-02-24', 6, 'Scaling Using IRT; Item Analysis, Part II', null],
    ['2027-03-03', 7, 'Item and Test Development (pre-recorded)', 'Assignment I (10%)'],
    ['2027-03-10', null, 'No lecture', 'IRT Quiz (25%)'],
    ['2027-03-17', 8, 'Test Fairness, DIF and Bias', null],
    ['2027-03-24', 9, 'Modern Test Administration', null],
    ['2027-03-31', 10, 'Standard Setting', 'Assignment II (10%)'],
    ['2027-04-07', null, 'No lecture', 'Cumulative Quiz (30%)']
  ];
  const card = document.getElementById('this-week');
  if (card) {
    const d = new Date(); const today = new Date(d.getFullYear(), d.getMonth(), d.getDate());
    const asDate = s => { const [y, m, dd] = s.split('-').map(Number); return new Date(y, m - 1, dd); };
    const fmt = s => asDate(s).toLocaleDateString('en-CA', { weekday: 'long', month: 'long', day: 'numeric' });
    const idx = SCHEDULE.findIndex(r => asDate(r[0]) >= today);
    let html;
    if (idx === -1) {
      html = '<div class="tw-label">The term is over</div><div class="tw-title">Thank you for a great term!</div><p>All pages stay online. Use the <a href="' + offset + 'glossary.html">glossary</a> and the labs whenever you need them.</p>';
    } else {
      const r = SCHEDULE[idx];
      const first = idx === 0;
      const label = first ? 'Classes start ' + fmt(r[0]) : (asDate(r[0]).getTime() === today.getTime() ? 'Today' : 'Next up: ' + fmt(r[0]));
      const title = r[1] ? '<a href="' + offset + 'weeks/week-' + String(r[1]).padStart(2, '0') + '.html">Lecture ' + r[1] + ': ' + r[2] + '</a>' : r[2];
      const due = SCHEDULE.slice(idx).find(x => x[3]);
      const bits = [];
      if (first) bits.push('Get ready: Follow the steps on <a href="' + offset + 'getting-started.html">Start here</a> before the first class.');
      if (r[1]) bits.push('Before class: Read the lecture page and try its "Try this" box.');
      if (due) bits.push((asDate(due[0]).getTime() === today.getTime() ? 'Due today: <b>' + due[3] + '</b>.' : 'Next due: <b>' + due[3] + '</b>, ' + fmt(due[0]) + '.'));
      html = '<div class="tw-label">' + label + '</div><div class="tw-title">' + title + '</div><ul>' + bits.map(b => '<li>' + b + '</li>').join('') + '</ul>';
    }
    card.innerHTML = html;
  }

  // ---- 2. Self-check questions -----------------------------------------
  document.querySelectorAll('.selfcheck').forEach(q => {
    const items = Array.from(q.querySelectorAll('ul.task-list > li, ul > li'));
    const why = q.querySelector('.why');
    items.forEach(li => {
      const box = li.querySelector('input[type=checkbox]');
      const right = box ? box.checked : false;
      if (box) box.remove();
      li.classList.add('sc-option'); li.dataset.right = right ? '1' : '0';
      li.setAttribute('role', 'button'); li.tabIndex = 0;
      const pick = () => {
        if (q.classList.contains('done')) return;
        li.classList.add(right ? 'sc-right' : 'sc-wrong');
        if (right) { q.classList.add('done'); items.forEach(o => { if (o !== li) o.classList.add('sc-dim'); }); if (why) why.classList.add('show'); }
      };
      li.addEventListener('click', pick);
      li.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); pick(); } });
    });
  });

  // ---- 3. Glossary hover cards (lecture pages) ---------------------------
  const scope = document.querySelectorAll('.idea, #topics ul');
  if (!scope.length) return;
  fetch(offset + 'assets/glossary.json').then(r => r.json()).then(gl => {
    const pairs = [];
    gl.forEach(e => [e.term.replace(/\s*\(.*\)$/, '')].concat(e.aliases).forEach(a => pairs.push([a, e])));
    pairs.sort((x, y) => y[0].length - x[0].length);
    const used = new Set();
    const esc = s => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    scope.forEach(root => {
      const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, { acceptNode: n => n.parentElement.closest('a, code, .gl, h2') ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT });
      const nodes = []; while (walker.nextNode()) nodes.push(walker.currentNode);
      nodes.forEach(node => {
        const text = node.nodeValue; const hits = [];
        for (const [alias, e] of pairs) {
          if (used.has(e.id)) continue;
          const re = new RegExp('(^|[^A-Za-z0-9-])(' + esc(alias) + ')(?![A-Za-z0-9-])', 'gi');
          let m;
          while ((m = re.exec(text))) {
            const start = m.index + m[1].length, end = start + m[2].length;
            if ((e.avoid || []).some(v => text.slice(start).toLowerCase().startsWith(v))) continue;
            if (hits.some(h => start < h.end && end > h.start)) continue;
            hits.push({ start, end, e }); used.add(e.id); break;
          }
        }
        if (!hits.length) return;
        hits.sort((x, y) => x.start - y.start);
        const frag = document.createDocumentFragment(); let pos = 0;
        hits.forEach(h => {
          frag.appendChild(document.createTextNode(text.slice(pos, h.start)));
          const span = document.createElement('span'); span.className = 'gl'; span.tabIndex = 0; span.textContent = text.slice(h.start, h.end);
          span.dataset.def = '<b>' + h.e.term + '</b><br>' + h.e.def + (h.e.more ? ' <a href="' + h.e.more + '" target="_blank">More</a>' : '');
          frag.appendChild(span); pos = h.end;
        });
        frag.appendChild(document.createTextNode(text.slice(pos)));
        node.replaceWith(frag);
      });
    });
    document.querySelectorAll('.gl').forEach(s => {
      if (window.tippy) window.tippy(s, { content: s.dataset.def, allowHTML: true, interactive: true, theme: 'gl', maxWidth: 320, appendTo: () => document.body });
      else s.title = s.dataset.def.replace(/<[^>]+>/g, '');
    });
  }).catch(() => {});
})();
