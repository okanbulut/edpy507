// Validity Quest: A course-long game about building a validity argument.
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
      const b = [-1.6, -0.5, 0.5, 1.5].map((x) => x + shift);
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

  if (NODE) { module.exports = { stats, alphaWithout, itemCorr, sbPredict, SENT_REVERSE, ITEMS, R, J, N }; return; }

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
  // 4. Content: Levels 1 to 3 (Phase 1). Levels 4 to 10 come later.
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
  ];
  const LATER = [
    [4, 'Choosing a model', 4], [5, 'Reading the curves', 5], [6, 'Where the test is precise', 6], [7, 'Back to the drawing board', 7],
    [8, 'Fair for everyone', 8], [9, 'Going adaptive', 9], [10, 'Drawing the line', 10], ['H', 'The hearing', 'All'],
  ];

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
    let h = `<div class="vq-banner vq-hero" style="background-image:url('${IMG(SCENES.office.img)}')"><div class="vq-banner-in"><span>EDPY 507 · A game for the whole course</span><strong>Validity Quest</strong><em>Build the validity argument for a new school anxiety screener, one lecture at a time.</em></div></div>`;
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

  function levelScreen() {
    const def = LEVELS[view.level - 1], s = lv(def.n);
    if (s.stage === 'intro') {
      host.innerHTML = levelHead(def, '') + def.intro.map(([who, t]) => say(who, typeof t === 'function' ? t() : t)).join('') + `<div class="vq-next"><button class="btn btn-primary" id="vq-go">Begin: Know</button></div>`;
    } else if (s.stage === 'know' || s.stage === 'transfer') quizScreen(def, s.stage);
    else if (s.stage === 'analyze') analyzeScreen(def);
    else if (s.stage === 'judge') judgeScreen(def);
    else if (s.stage === 'summary') summaryScreen(def);
    host.scrollIntoView({ block: 'start' });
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
    let h = levelHead(def, 'Analyze') + `<div class="vq-layer"><div class="vq-layer-h"><strong>Analyze</strong> · Task ${s.i + 1} of ${def.analyze.length}<span>Work with the pilot data. You can try again if you’re off.</span></div>`;
    const prompt = typeof task.prompt === 'function' ? task.prompt() : task.prompt;
    if (task.type === 'numeric') {
      const done = local.done;
      h += `<div class="vq-q">${prompt}</div><div class="vq-calc"><input id="vq-num" inputmode="decimal" size="8" ${done ? `value="${local.val}" disabled` : ''}> <button class="btn btn-outline-primary btn-sm" id="vq-check"${done ? ' disabled' : ''}>Check</button> <span class="vq-msg">${local.msg || ''}</span></div>`;
      if (done) h += `<div class="vq-why ok"><strong>${local.tries === 1 ? 'Right first time.' : 'Got it.'}</strong> ${task.why(task.answer())}</div>` + nextA(def);
    } else if (task.type === 'pick') {
      h += `<div class="vq-q">${prompt}</div><div class="vq-opts">`;
      task.opts.forEach((o, k) => { const cls = local.pick == null ? '' : k === task.ans ? ' right' : k === local.pick ? ' wrong' : ' dim'; h += `<button class="vq-opt${cls}" data-apick="${k}"${local.pick != null ? ' disabled' : ''}><span>${L[k]}</span>${o}</button>`; });
      h += '</div>';
      if (local.pick != null) h += `<div class="vq-why ${local.pick === task.ans ? 'ok' : 'no'}"><strong>${local.pick === task.ans ? 'Correct.' : 'Not quite.'}</strong> ${task.why}</div>` + nextA(def);
    } else if (task.type === 'classify') {
      local.sel = local.sel || {};
      h += `<div class="vq-q">${prompt}</div><div class="vq-classify">`;
      task.rows.forEach(([label, ans], r) => {
        const v = local.sel[r], checked = local.done;
        h += `<div class="vq-crow${checked ? (v === ans ? ' right' : ' wrong') : ''}"><span>${label}</span><select data-crow="${r}"${checked ? ' disabled' : ''}><option value="">Choose…</option>${task.levels.map((x, k) => `<option value="${k}"${v === k ? ' selected' : ''}>${x}</option>`).join('')}</select>${checked && v !== ans ? `<em>${task.levels[ans]}</em>` : ''}</div>`;
      });
      h += '</div>';
      if (!local.done) h += `<div class="vq-next"><button class="btn btn-primary" id="vq-classify">Check my answers</button></div>`;
      else h += `<div class="vq-why ${local.score === task.rows.length ? 'ok' : 'no'}"><strong>${local.score} of ${task.rows.length} right.</strong> ${task.why}</div>` + nextA(def);
    }
    host.innerHTML = h + '</div>';
  }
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
    if (b.dataset.apick != null && local.pick == null) { local.pick = +b.dataset.apick; s.analyze[s.i] = local.pick === task.ans ? 1 : 0; save(); levelScreen(); return; }
    if (b.id === 'vq-check') {
      const v = parseFloat(host.querySelector('#vq-num').value); local.tries = (local.tries || 0) + 1;
      if (!isNaN(v) && Math.abs(v - task.answer()) <= task.tol) { local.done = true; local.val = v; local.msg = '✓'; s.analyze[s.i] = local.tries === 1 ? 1 : 0.5; save(); }
      else local.msg = isNaN(v) ? 'Enter a number.' : local.tries >= 3 ? `The answer is ${task.answer().toFixed(2)}. ${task.hint}` : 'Not quite. ' + task.hint;
      if (!local.done && local.tries >= 3 && !isNaN(v)) { local.done = true; local.val = task.answer().toFixed(2); s.analyze[s.i] = 0; save(); }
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
  host.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && e.target.id === 'vq-num') host.querySelector('#vq-check').click();
    if ((e.key === 'Enter' || e.key === ' ') && e.target.classList && e.target.classList.contains('vq-row')) { e.preventDefault(); e.target.click(); }
  });

  home();
})();
