// Capitals Quest: A make-believe adaptive test of world capitals.
// Plain JS + SVG, no libraries. 3PL items, EAP scoring, maximum-information
// selection with an optional "randomesque" pick and a step rule at the start.
(() => {
  const host = document.getElementById('capitals');
  if (!host) return;

  // [country, capital, [three plausible wrong cities], difficulty b, region]
  // Difficulties are our own guesses of how well known each capital is. They
  // were not calibrated on real data.
  const RAW = [
    ['Canada', 'Ottawa', ['Toronto', 'Montreal', 'Vancouver'], -2.6, 'am'],
    ['the United States', 'Washington, D.C.', ['New York', 'Los Angeles', 'Chicago'], -2.5, 'am'],
    ['France', 'Paris', ['Lyon', 'Marseille', 'Nice'], -2.4, 'eu'],
    ['the United Kingdom', 'London', ['Manchester', 'Birmingham', 'Liverpool'], -2.4, 'eu'],
    ['Japan', 'Tokyo', ['Osaka', 'Kyoto', 'Yokohama'], -2.2, 'as'],
    ['Italy', 'Rome', ['Milan', 'Venice', 'Naples'], -2.2, 'eu'],
    ['Germany', 'Berlin', ['Munich', 'Frankfurt', 'Hamburg'], -2.0, 'eu'],
    ['Spain', 'Madrid', ['Barcelona', 'Seville', 'Valencia'], -2.0, 'eu'],
    ['Mexico', 'Mexico City', ['Guadalajara', 'Monterrey', 'Cancún'], -1.9, 'am'],
    ['China', 'Beijing', ['Shanghai', 'Hong Kong', 'Guangzhou'], -1.8, 'as'],
    ['Russia', 'Moscow', ['Saint Petersburg', 'Novosibirsk', 'Kazan'], -1.8, 'eu'],
    ['Ireland', 'Dublin', ['Cork', 'Galway', 'Limerick'], -1.4, 'eu'],
    ['Greece', 'Athens', ['Thessaloniki', 'Patras', 'Heraklion'], -1.4, 'eu'],
    ['Argentina', 'Buenos Aires', ['Córdoba', 'Rosario', 'Mendoza'], -1.2, 'am'],
    ['South Korea', 'Seoul', ['Busan', 'Incheon', 'Daegu'], -1.2, 'as'],
    ['Portugal', 'Lisbon', ['Porto', 'Coimbra', 'Faro'], -1.1, 'eu'],
    ['Thailand', 'Bangkok', ['Chiang Mai', 'Phuket', 'Pattaya'], -1.1, 'as'],
    ['India', 'New Delhi', ['Mumbai', 'Kolkata', 'Bengaluru'], -1.0, 'as'],
    ['Norway', 'Oslo', ['Bergen', 'Trondheim', 'Stavanger'], -1.0, 'eu'],
    ['Sweden', 'Stockholm', ['Gothenburg', 'Malmö', 'Uppsala'], -1.0, 'eu'],
    ['Austria', 'Vienna', ['Salzburg', 'Innsbruck', 'Graz'], -0.9, 'eu'],
    ['Cuba', 'Havana', ['Santiago de Cuba', 'Varadero', 'Camagüey'], -0.9, 'am'],
    ['Peru', 'Lima', ['Cusco', 'Arequipa', 'Trujillo'], -0.8, 'am'],
    ['Chile', 'Santiago', ['Valparaíso', 'Concepción', 'Antofagasta'], -0.7, 'am'],
    ['Brazil', 'Brasília', ['Rio de Janeiro', 'São Paulo', 'Salvador'], -0.6, 'am'],
    ['Belgium', 'Brussels', ['Antwerp', 'Bruges', 'Ghent'], -0.6, 'eu'],
    ['Denmark', 'Copenhagen', ['Aarhus', 'Odense', 'Aalborg'], -0.6, 'eu'],
    ['Kenya', 'Nairobi', ['Mombasa', 'Kisumu', 'Nakuru'], -0.5, 'af'],
    ['Poland', 'Warsaw', ['Kraków', 'Gdańsk', 'Wrocław'], -0.5, 'eu'],
    ['Australia', 'Canberra', ['Sydney', 'Melbourne', 'Brisbane'], -0.4, 'oc'],
    ['Czechia', 'Prague', ['Brno', 'Ostrava', 'Plzeň'], -0.4, 'eu'],
    ['Finland', 'Helsinki', ['Tampere', 'Turku', 'Oulu'], -0.4, 'eu'],
    ['Turkey', 'Ankara', ['Istanbul', 'Izmir', 'Antalya'], -0.3, 'as'],
    ['Hungary', 'Budapest', ['Debrecen', 'Szeged', 'Pécs'], -0.3, 'eu'],
    ['Ukraine', 'Kyiv', ['Lviv', 'Odesa', 'Kharkiv'], -0.3, 'eu'],
    ['Colombia', 'Bogotá', ['Medellín', 'Cali', 'Cartagena'], -0.2, 'am'],
    ['Vietnam', 'Hanoi', ['Ho Chi Minh City', 'Da Nang', 'Hue'], -0.1, 'as'],
    ['Switzerland', 'Bern', ['Zurich', 'Geneva', 'Basel'], 0.0, 'eu'],
    ['New Zealand', 'Wellington', ['Auckland', 'Christchurch', 'Queenstown'], 0.0, 'oc'],
    ['Iran', 'Tehran', ['Isfahan', 'Shiraz', 'Mashhad'], 0.0, 'as'],
    ['Iceland', 'Reykjavík', ['Akureyri', 'Keflavík', 'Húsavík'], 0.0, 'eu'],
    ['the Philippines', 'Manila', ['Cebu City', 'Davao City', 'Quezon City'], 0.1, 'as'],
    ['Saudi Arabia', 'Riyadh', ['Jeddah', 'Mecca', 'Medina'], 0.1, 'as'],
    ['Pakistan', 'Islamabad', ['Karachi', 'Lahore', 'Rawalpindi'], 0.2, 'as'],
    ['Romania', 'Bucharest', ['Cluj-Napoca', 'Timișoara', 'Iași'], 0.2, 'eu'],
    ['Iraq', 'Baghdad', ['Basra', 'Mosul', 'Erbil'], 0.2, 'as'],
    ['Nigeria', 'Abuja', ['Lagos', 'Kano', 'Ibadan'], 0.3, 'af'],
    ['Venezuela', 'Caracas', ['Maracaibo', 'Valencia', 'Barquisimeto'], 0.3, 'am'],
    ['the United Arab Emirates', 'Abu Dhabi', ['Dubai', 'Sharjah', 'Al Ain'], 0.3, 'as'],
    ['Morocco', 'Rabat', ['Casablanca', 'Marrakesh', 'Fez'], 0.4, 'af'],
    ['Ecuador', 'Quito', ['Guayaquil', 'Cuenca', 'Manta'], 0.4, 'am'],
    ['Croatia', 'Zagreb', ['Split', 'Dubrovnik', 'Rijeka'], 0.4, 'eu'],
    ['Ethiopia', 'Addis Ababa', ['Dire Dawa', 'Gondar', 'Mekelle'], 0.5, 'af'],
    ['Jamaica', 'Kingston', ['Montego Bay', 'Ocho Rios', 'Negril'], 0.5, 'am'],
    ['Ghana', 'Accra', ['Kumasi', 'Tamale', 'Takoradi'], 0.6, 'af'],
    ['Uruguay', 'Montevideo', ['Punta del Este', 'Salto', 'Colonia del Sacramento'], 0.6, 'am'],
    ['Syria', 'Damascus', ['Aleppo', 'Homs', 'Latakia'], 0.6, 'as'],
    ['Nepal', 'Kathmandu', ['Pokhara', 'Lalitpur', 'Biratnagar'], 0.6, 'as'],
    ['Afghanistan', 'Kabul', ['Kandahar', 'Herat', 'Mazar-i-Sharif'], 0.7, 'as'],
    ['Panama', 'Panama City', ['Colón', 'David', 'Santiago de Veraguas'], 0.8, 'am'],
    ['the Dominican Republic', 'Santo Domingo', ['Punta Cana', 'Santiago de los Caballeros', 'Puerto Plata'], 0.8, 'am'],
    ['Bulgaria', 'Sofia', ['Plovdiv', 'Varna', 'Burgas'], 0.9, 'eu'],
    ['Serbia', 'Belgrade', ['Novi Sad', 'Niš', 'Kragujevac'], 0.9, 'eu'],
    ['Lebanon', 'Beirut', ['Tripoli', 'Sidon', 'Tyre'], 0.9, 'as'],
    ['Tunisia', 'Tunis', ['Sfax', 'Sousse', 'Bizerte'], 0.9, 'af'],
    ['Bangladesh', 'Dhaka', ['Chittagong', 'Khulna', 'Sylhet'], 0.9, 'as'],
    ['Paraguay', 'Asunción', ['Ciudad del Este', 'Encarnación', 'Concepción'], 1.0, 'am'],
    ['Kazakhstan', 'Astana', ['Almaty', 'Shymkent', 'Karaganda'], 1.0, 'as'],
    ['Slovakia', 'Bratislava', ['Košice', 'Žilina', 'Nitra'], 1.0, 'eu'],
    ['Guatemala', 'Guatemala City', ['Antigua Guatemala', 'Quetzaltenango', 'Flores'], 1.0, 'am'],
    ['Costa Rica', 'San José', ['Limón', 'Liberia', 'Alajuela'], 1.0, 'am'],
    ['Jordan', 'Amman', ['Aqaba', 'Irbid', 'Zarqa'], 1.0, 'as'],
    ['Cambodia', 'Phnom Penh', ['Siem Reap', 'Battambang', 'Sihanoukville'], 1.0, 'as'],
    ['Belarus', 'Minsk', ['Brest', 'Gomel', 'Vitebsk'], 1.0, 'eu'],
    ['Algeria', 'Algiers', ['Oran', 'Constantine', 'Annaba'], 1.0, 'af'],
    ['Mongolia', 'Ulaanbaatar', ['Erdenet', 'Darkhan', 'Khovd'], 1.1, 'as'],
    ['Qatar', 'Doha', ['Al Wakrah', 'Al Khor', 'Lusail'], 1.1, 'as'],
    ['Haiti', 'Port-au-Prince', ['Cap-Haïtien', 'Gonaïves', 'Les Cayes'], 1.1, 'am'],
    ['Latvia', 'Riga', ['Daugavpils', 'Liepāja', 'Jelgava'], 1.2, 'eu'],
    ['Estonia', 'Tallinn', ['Tartu', 'Pärnu', 'Narva'], 1.2, 'eu'],
    ['Senegal', 'Dakar', ['Saint-Louis', 'Touba', 'Thiès'], 1.2, 'af'],
    ['El Salvador', 'San Salvador', ['Santa Ana', 'San Miguel', 'La Libertad'], 1.2, 'am'],
    ['Bosnia and Herzegovina', 'Sarajevo', ['Mostar', 'Banja Luka', 'Tuzla'], 1.2, 'eu'],
    ['Slovenia', 'Ljubljana', ['Maribor', 'Celje', 'Koper'], 1.3, 'eu'],
    ['Lithuania', 'Vilnius', ['Kaunas', 'Klaipėda', 'Šiauliai'], 1.3, 'eu'],
    ['Uganda', 'Kampala', ['Entebbe', 'Gulu', 'Jinja'], 1.3, 'af'],
    ['Libya', 'Tripoli', ['Benghazi', 'Misrata', 'Sabha'], 1.3, 'af'],
    ['Albania', 'Tirana', ['Durrës', 'Vlorë', 'Shkodër'], 1.4, 'eu'],
    ['Zimbabwe', 'Harare', ['Bulawayo', 'Mutare', 'Gweru'], 1.4, 'af'],
    ['Somalia', 'Mogadishu', ['Kismayo', 'Baidoa', 'Berbera'], 1.5, 'af'],
    ['Myanmar', 'Naypyidaw', ['Yangon', 'Mandalay', 'Bago'], 1.5, 'as'],
    ['Nicaragua', 'Managua', ['León', 'Granada', 'Masaya'], 1.5, 'am'],
    ['Georgia', 'Tbilisi', ['Batumi', 'Kutaisi', 'Rustavi'], 1.5, 'as'],
    ['Zambia', 'Lusaka', ['Ndola', 'Kitwe', 'Livingstone'], 1.6, 'af'],
    ['Angola', 'Luanda', ['Huambo', 'Lobito', 'Benguela'], 1.6, 'af'],
    ['Honduras', 'Tegucigalpa', ['San Pedro Sula', 'La Ceiba', 'Choluteca'], 1.6, 'am'],
    ['Uzbekistan', 'Tashkent', ['Samarkand', 'Bukhara', 'Namangan'], 1.6, 'as'],
    ['Azerbaijan', 'Baku', ['Ganja', 'Sumqayit', 'Lankaran'], 1.6, 'as'],
    ['Oman', 'Muscat', ['Salalah', 'Sohar', 'Nizwa'], 1.6, 'as'],
    ['Laos', 'Vientiane', ['Luang Prabang', 'Pakse', 'Savannakhet'], 1.7, 'as'],
    ['Rwanda', 'Kigali', ['Huye', 'Rubavu', 'Musanze'], 1.7, 'af'],
    ['Armenia', 'Yerevan', ['Gyumri', 'Vanadzor', 'Dilijan'], 1.7, 'as'],
    ['Namibia', 'Windhoek', ['Walvis Bay', 'Swakopmund', 'Lüderitz'], 1.7, 'af'],
    ['Cameroon', 'Yaoundé', ['Douala', 'Bamenda', 'Garoua'], 1.8, 'af'],
    ['Mozambique', 'Maputo', ['Beira', 'Nampula', 'Quelimane'], 1.8, 'af'],
    ['Botswana', 'Gaborone', ['Francistown', 'Maun', 'Kasane'], 1.8, 'af'],
    ['North Macedonia', 'Skopje', ['Bitola', 'Ohrid', 'Tetovo'], 1.9, 'eu'],
    ['Mali', 'Bamako', ['Timbuktu', 'Mopti', 'Sikasso'], 1.9, 'af'],
    ['Bahrain', 'Manama', ['Muharraq', 'Riffa', 'Isa Town'], 1.9, 'as'],
    ['Moldova', 'Chișinău', ['Tiraspol', 'Bălți', 'Cahul'], 2.0, 'eu'],
    ['Madagascar', 'Antananarivo', ['Toamasina', 'Antsirabe', 'Mahajanga'], 2.0, 'af'],
    ['Fiji', 'Suva', ['Nadi', 'Lautoka', 'Labasa'], 2.0, 'oc'],
    ['Sierra Leone', 'Freetown', ['Bo', 'Kenema', 'Makeni'], 2.0, 'af'],
    ['Montenegro', 'Podgorica', ['Nikšić', 'Budva', 'Kotor'], 2.1, 'eu'],
    ['Liberia', 'Monrovia', ['Buchanan', 'Gbarnga', 'Harper'], 2.1, 'af'],
    ['Kyrgyzstan', 'Bishkek', ['Osh', 'Jalal-Abad', 'Karakol'], 2.2, 'as'],
    ['Bhutan', 'Thimphu', ['Paro', 'Punakha', 'Phuntsholing'], 2.2, 'as'],
    ['Burkina Faso', 'Ouagadougou', ['Bobo-Dioulasso', 'Koudougou', 'Banfora'], 2.2, 'af'],
    ['Guyana', 'Georgetown', ['Linden', 'New Amsterdam', 'Lethem'], 2.2, 'am'],
    ['Tajikistan', 'Dushanbe', ['Khujand', 'Kulob', 'Bokhtar'], 2.3, 'as'],
    ['Niger', 'Niamey', ['Zinder', 'Maradi', 'Agadez'], 2.3, 'af'],
    ['Malawi', 'Lilongwe', ['Blantyre', 'Mzuzu', 'Zomba'], 2.3, 'af'],
    ['Papua New Guinea', 'Port Moresby', ['Lae', 'Mount Hagen', 'Madang'], 2.3, 'oc'],
    ['Turkmenistan', 'Ashgabat', ['Türkmenabat', 'Daşoguz', 'Mary'], 2.4, 'as'],
    ['Chad', "N'Djamena", ['Moundou', 'Abéché', 'Sarh'], 2.4, 'af'],
    ['Togo', 'Lomé', ['Sokodé', 'Kara', 'Atakpamé'], 2.4, 'af'],
    ['Mauritania', 'Nouakchott', ['Nouadhibou', 'Kiffa', 'Atar'], 2.5, 'af'],
    ['Suriname', 'Paramaribo', ['Nieuw Nickerie', 'Lelydorp', 'Moengo'], 2.5, 'am'],
    ['Guinea', 'Conakry', ['Kankan', 'Nzérékoré', 'Kindia'], 2.5, 'af'],
    ['Gabon', 'Libreville', ['Port-Gentil', 'Franceville', 'Oyem'], 2.6, 'af'],
    ['Eritrea', 'Asmara', ['Massawa', 'Keren', 'Assab'], 2.6, 'af'],
    ['Lesotho', 'Maseru', ['Teyateyaneng', 'Mafeteng', 'Hlotse'], 2.6, 'af'],
    ['Brunei', 'Bandar Seri Begawan', ['Kuala Belait', 'Seria', 'Tutong'], 2.7, 'as'],
    ['Vanuatu', 'Port Vila', ['Luganville', 'Isangel', 'Lakatoro'], 2.9, 'oc'],
  ];
  const REGION = { am: ['🌎', 'The Americas'], eu: ['🌍', 'Europe'], af: ['🌍', 'Africa'], as: ['🌏', 'Asia'], oc: ['🌏', 'Oceania'] };
  const C = 0.2; // a lower asymptote: some lucky guesses even with four plausible options
  const BANK = RAW.map(([country, capital, wrong, b, region], i) => ({
    id: i, country, capital, wrong, b, region, a: 1.1 + 0.8 * (((i * 37) % 11) / 10),
  }));

  // ---- IRT helpers -----------------------------------------------------------
  const P = (t, it) => C + (1 - C) / (1 + Math.exp(-it.a * (t - it.b)));
  const info = (t, it) => { const p = P(t, it), q = 1 - p; return it.a * it.a * ((p - C) ** 2 / (1 - C) ** 2) * (q / p); };
  const GRID = []; for (let t = -4; t <= 4.0001; t += 0.05) GRID.push(t);
  const eap = resp => {
    let w = GRID.map(t => Math.exp(-t * t / 2));
    resp.forEach(r => { w = w.map((v, i) => { const p = P(GRID[i], r.it); return v * (r.x ? p : 1 - p); }); });
    const z = w.reduce((s, v) => s + v, 0), m = w.reduce((s, v, i) => s + v * GRID[i], 0) / z;
    return { m, se: Math.sqrt(w.reduce((s, v, i) => s + v * (GRID[i] - m) ** 2, 0) / z) };
  };
  const fmt = (x, d = 2) => (Math.abs(x) < 0.5 * 10 ** -d ? 0 : x).toFixed(d);
  const shuffle = a => { const b = a.slice(); for (let i = b.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [b[i], b[j]] = [b[j], b[i]]; } return b; };
  const RANKS = [[-9, '🧳', 'Armchair traveller'], [-1.5, '🎒', 'Backpacker'], [-0.5, '🗺️', 'Globetrotter'], [0.5, '✈️', 'Diplomat'], [1.5, '🧭', 'Cartographer'], [2.3, '🏆', 'Master of the atlas']];
  const rankOf = t => RANKS.filter(r => t >= r[0]).pop();
  const level = b => (b < -1.5 ? 'Very easy' : b < -0.5 ? 'Easy' : b < 0.5 ? 'Medium' : b < 1.5 ? 'Hard' : 'Very hard');

  // ---- Layout ----------------------------------------------------------------
  const el = (tag, cls, parent, html) => { const e = document.createElement(tag); if (cls) e.className = cls; if (html !== undefined) e.innerHTML = html; if (parent) parent.appendChild(e); return e; };
  host.innerHTML = '';
  const setup = el('div', 'cq-setup', host);
  setup.innerHTML = `
    <div class="cq-title">🌍 Capitals Quest</div>
    <p>Name the capital of each country. The test adapts to you: Answer right and the next country gets harder, answer wrong and it gets easier. At the end you get your traveller rank and a look at what the test was doing.</p>
    <div class="cq-opts">
      <label>When should the test stop?
        <select id="cq-rule" class="form-select form-select-sm">
          <option value="fixed">Fixed length: After a set number of questions</option>
          <option value="se">Precision: When the conditional SEM is small enough</option>
          <option value="stable">Stability: When θ stops moving (changes less than 0.10)</option>
          <option value="info">Information: When no item left can tell much more about me</option>
        </select></label>
      <label><span id="cq-len-l">Test length</span>: <b id="cq-len-v">12</b> questions<input id="cq-len" type="range" min="5" max="30" step="1" value="12"></label>
      <label id="cq-se-box" hidden>Stop when the SEM is at most <b id="cq-se-v">0.35</b><input id="cq-se" type="range" min="0.25" max="0.6" step="0.01" value="0.35"></label>
      <label class="cq-check"><input id="cq-rand" type="checkbox" checked> Pick among the 5 best items at random (so a retake asks different countries)</label>
      <label class="cq-check"><input id="cq-peek" type="checkbox"> Show the test's thinking while I play</label>
    </div>
    <button class="btn btn-primary cq-go" type="button">Start the quest</button>`;
  const game = el('div', 'cq-game', host); game.hidden = true;
  const end = el('div', 'cq-end', host); end.hidden = true;
  const lenIn = setup.querySelector('#cq-len');
  lenIn.addEventListener('input', () => { setup.querySelector('#cq-len-v').textContent = lenIn.value; });
  const ruleIn = setup.querySelector('#cq-rule'), seIn = setup.querySelector('#cq-se');
  seIn.addEventListener('input', () => { setup.querySelector('#cq-se-v').textContent = (+seIn.value).toFixed(2); });
  ruleIn.addEventListener('change', () => {
    setup.querySelector('#cq-se-box').hidden = ruleIn.value !== 'se';
    setup.querySelector('#cq-len-l').textContent = ruleIn.value === 'fixed' ? 'Test length' : 'Most questions allowed';
  });
  const RULES = { fixed: 'it reached the set length', se: 'your SEM reached the target', stable: 'your θ estimate stopped moving', info: 'no remaining item could add much information', max: 'it hit the most questions allowed' };

  let S;
  const start = () => {
    S = {
      n: +lenIn.value, rule: ruleIn.value, seT: +seIn.value, why: null, rand: setup.querySelector('#cq-rand').checked,
      peek: setup.querySelector('#cq-peek').checked, resp: [], path: [eap([])], target: -2.5, streak: 0, best: 0, used: new Set(),
    };
    setup.hidden = true; end.hidden = true; game.hidden = false;
    next();
  };
  setup.querySelector('.cq-go').addEventListener('click', start);

  // Before a person has both a right and a wrong answer, the estimate cannot settle,
  // so the test moves in steps of 0.7 from an easy start (θ = -2.5).
  const mixed = () => S.resp.some(r => r.x) && S.resp.some(r => !r.x);
  const aim = () => (mixed() ? S.path[S.path.length - 1].m : S.target);
  const pick = () => {
    const t = aim();
    const ranked = BANK.filter(it => !S.used.has(it.id)).map(it => ({ it, I: info(t, it) })).sort((x, y) => y.I - x.I);
    const pool = S.rand ? ranked.slice(0, 5) : ranked.slice(0, 1);
    return { choice: pool[Math.floor(Math.random() * pool.length)], top: ranked.slice(0, 5), t };
  };

  // Termination rules. Variable-length rules wait for at least 5 questions,
  // and the slider value is always the most questions allowed.
  const stopNow = () => {
    const k = S.resp.length, p = S.path;
    if (k >= S.n) { S.why = S.rule === 'fixed' ? 'fixed' : 'max'; return true; }
    if (S.rule === 'fixed' || k < 5) return false;
    const now = p[p.length - 1];
    if (S.rule === 'se' && now.se <= S.seT) { S.why = 'se'; return true; }
    if (S.rule === 'stable' && Math.abs(now.m - p[p.length - 2].m) < 0.10) { S.why = 'stable'; return true; }
    if (S.rule === 'info') {
      const best = Math.max(...BANK.filter(it => !S.used.has(it.id)).map(it => info(now.m, it)));
      const gain = 1 / Math.sqrt(1 / now.se ** 2) - 1 / Math.sqrt(1 / now.se ** 2 + best);
      if (gain < 0.02) { S.why = 'info'; return true; }
    }
    return false;
  };

  const next = () => {
    if (stopNow()) return finish();
    const { choice, top, t } = pick();
    const it = choice.it; S.used.add(it.id);
    const k = S.resp.length + 1, est = S.path[S.path.length - 1];
    const opts = shuffle([it.capital, ...it.wrong]);
    const [emoji, rname] = REGION[it.region];
    game.innerHTML = `
      <div class="cq-top">
        <span class="cq-count">Question <b>${k}</b> ${S.rule === 'fixed' ? 'of ' + S.n : '(at most ' + S.n + ')'}</span>
        <span class="cq-streak">${S.streak >= 2 ? `🔥 ${S.streak} in a row` : ''}</span>
      </div>
      <div class="cq-bar"><span style="width:${100 * (k - 1) / S.n}%"></span></div>
      <div class="cq-sem">SEM now: <b>${fmt(est.se)}</b>${S.rule === 'se' ? ` · target ${fmt(S.seT)}` : ''}</div>
      <div class="cq-card">
        <div class="cq-region">${emoji} ${rname} · <span class="cq-lvl cq-lvl-${level(it.b).replace(' ', '-').toLowerCase()}">${level(it.b)}</span></div>
        <div class="cq-q">What is the capital of <b>${it.country}</b>?</div>
        <div class="cq-answers">${opts.map(o => `<button type="button" class="cq-ans">${o}</button>`).join('')}</div>
        <div class="cq-feedback" aria-live="polite"></div>
      </div>
      ${S.peek ? `<div class="cq-peek"><b>The test's thinking.</b> Your estimate so far: θ = ${fmt(est.m)} (SE ${fmt(est.se)}). ` +
        (mixed() ? `It looked for the most informative item at θ = ${fmt(t)}.` : `You don't have both a right and a wrong answer yet, so it steps ${S.resp.length ? (S.resp[S.resp.length - 1].x ? 'up' : 'down') + ' by 0.7 to' : 'in at'} θ = ${fmt(t)}.`) +
        `<br>The 5 best items there: ${top.map(c => `${c.it.country} (b ${fmt(c.it.b, 1)}, info ${fmt(c.I)})`).join(', ')}. ${S.rand ? 'It picked one of them at random.' : 'It took the best one.'}</div>` : ''}`;
    game.querySelectorAll('.cq-ans').forEach(btn => btn.addEventListener('click', () => answer(it, btn, t)));
  };

  const answer = (it, btn, t) => {
    const x = btn.textContent === it.capital ? 1 : 0;
    game.querySelectorAll('.cq-ans').forEach(b => { b.disabled = true; if (b.textContent === it.capital) b.classList.add('right'); });
    if (!x) btn.classList.add('wrong');
    S.streak = x ? S.streak + 1 : 0; S.best = Math.max(S.best, S.streak);
    if (!mixed()) S.target = Math.max(-3, Math.min(3, t + (x ? 0.7 : -0.7)));
    S.resp.push({ it, x, at: t }); S.path.push(eap(S.resp));
    const cheers = ['Spot on!', 'Correct!', 'Nice one!', 'You know your atlas!', 'Bullseye!'];
    const fb = game.querySelector('.cq-feedback');
    fb.innerHTML = (x ? `✅ ${cheers[S.resp.length % cheers.length]} ${it.capital} it is.` : `❌ Not quite: The capital of ${it.country} is <b>${it.capital}</b>.`) +
      ` <button type="button" class="btn btn-sm btn-primary cq-next">${stopNow() ? 'See my results' : 'Next country →'}</button>`;
    fb.className = 'cq-feedback ' + (x ? 'ok' : 'no');
    fb.querySelector('.cq-next').addEventListener('click', next);
    fb.querySelector('.cq-next').focus();
  };

  // ---- Results ---------------------------------------------------------------
  const finish = () => {
    game.hidden = true; end.hidden = false;
    const last = S.path[S.path.length - 1], [icon, title] = rankOf(last.m).slice(1);
    const right = S.resp.filter(r => r.x).length;
    // How long would a fixed test need to be to match this SE at this θ?
    const need = S.resp.reduce((s, r) => s + info(last.m, r.it), 0) + 1; // +1 for the N(0,1) prior
    const order = BANK.slice().sort((x, y) => Math.abs(x.b) - Math.abs(y.b)); // a "middle-of-the-road" fixed form
    let fixedN = 0, acc = 1; for (const it of order) { if (acc >= need) break; acc += info(last.m, it); fixedN++; }
    end.innerHTML = `
      <div class="cq-rank"><div class="cq-rank-icon">${icon}</div><div><div class="cq-rank-t">${title}</div>
        <div>${right} of ${S.resp.length} right · longest streak ${S.best} · θ = <b>${fmt(last.m)}</b> (SE ${fmt(last.se)})</div></div></div>
      <p class="cq-why">🛑 The test stopped after <b>${S.resp.length}</b> questions because ${RULES[S.why]}.</p>
      <div class="cq-chart"></div>
      <div class="cq-legend"><span><i style="background:#1F6FB5"></i>Your θ estimate after each question</span><span><i class="band"></i>95% band (±1.96 SE)</span><span><i class="dot"></i>Difficulty of the item asked (filled = right, open = wrong)</span></div>
      <p class="cq-note">A fixed test built from the middle of this bank would need about <b>${fixedN >= BANK.length ? 'more than ' + BANK.length : fixedN}</b> questions to measure you this precisely. You took <b>${S.resp.length}</b>. ${fixedN > S.resp.length ? 'That gap is the whole point of adaptive testing.' : 'For a θ near the middle, a fixed test does about as well. Try again and see what happens at the extremes.'}</p>
      <details class="cq-details"><summary>Every question, step by step</summary><div class="cq-table"><table><thead><tr><th>#</th><th>Country</th><th>Difficulty b</th><th>Aimed at θ</th><th>Answer</th><th>New θ (SE)</th></tr></thead><tbody>
        ${S.resp.map((r, k) => `<tr><td>${k + 1}</td><td>${r.it.country}</td><td>${fmt(r.it.b, 1)}</td><td>${fmt(r.at)}</td><td>${r.x ? '✅' : '❌'}</td><td>${fmt(S.path[k + 1].m)} (${fmt(S.path[k + 1].se)})</td></tr>`).join('')}
      </tbody></table></div></details>
      <div class="cq-again"><button type="button" class="btn btn-primary cq-retake">Play again</button><button type="button" class="btn btn-outline-primary cq-settings">Change the settings</button></div>`;
    drawChart(end.querySelector('.cq-chart'));
    end.querySelector('.cq-retake').addEventListener('click', start);
    end.querySelector('.cq-settings').addEventListener('click', () => { end.hidden = true; setup.hidden = false; setup.scrollIntoView({ behavior: 'smooth', block: 'start' }); });
  };

  const drawChart = box => {
    const W = 640, H = 300, m = { l: 46, r: 14, t: 14, b: 40 }, n = S.resp.length;
    const X = k => m.l + (W - m.l - m.r) * k / Math.max(n, 1), Y = t => m.t + (H - m.t - m.b) * (3.5 - t) / 7;
    const ns = 'http://www.w3.org/2000/svg', svg = document.createElementNS(ns, 'svg');
    svg.setAttribute('viewBox', `0 0 ${W} ${H}`); svg.setAttribute('class', 'cq-svg'); svg.setAttribute('role', 'img');
    svg.setAttribute('aria-label', 'Your theta estimate after each question, with the difficulty of each item asked');
    const add = (tag, at) => { const e = document.createElementNS(ns, tag); for (const k in at) e.setAttribute(k, at[k]); svg.appendChild(e); return e; };
    [-3, -2, -1, 0, 1, 2, 3].forEach(t => { add('line', { x1: m.l, x2: W - m.r, y1: Y(t), y2: Y(t), stroke: '#E3EDF6' }); add('text', { x: m.l - 8, y: Y(t) + 4, 'text-anchor': 'end', class: 'cq-tick' }).textContent = t; });
    for (let k = 0; k <= n; k += Math.max(1, Math.ceil(n / 10))) add('text', { x: X(k), y: H - m.b + 16, 'text-anchor': 'middle', class: 'cq-tick' }).textContent = k;
    add('text', { x: (W + m.l) / 2, y: H - 4, 'text-anchor': 'middle', class: 'cq-axis' }).textContent = 'Questions answered';
    add('text', { x: 12, y: H / 2, transform: `rotate(-90 12 ${H / 2})`, 'text-anchor': 'middle', class: 'cq-axis' }).textContent = 'θ (geography ability)';
    let up = '', dn = '', d = '';
    S.path.forEach((p, k) => { up += (k ? 'L' : 'M') + X(k) + ' ' + Y(Math.min(3.5, p.m + 1.96 * p.se)); d += (k ? 'L' : 'M') + X(k) + ' ' + Y(p.m); });
    for (let k = S.path.length - 1; k >= 0; k--) dn += 'L' + X(k) + ' ' + Y(Math.max(-3.5, S.path[k].m - 1.96 * S.path[k].se));
    add('path', { d: up + dn + 'Z', fill: '#1F6FB5', opacity: 0.14 });
    add('path', { d, fill: 'none', stroke: '#1F6FB5', 'stroke-width': 2.5 });
    S.resp.forEach((r, k) => {
      const c = add('circle', { cx: X(k + 1), cy: Y(r.it.b), r: 5.5, fill: r.x ? '#D9822B' : '#fff', stroke: '#D9822B', 'stroke-width': 2 });
      const tt = document.createElementNS(ns, 'title'); tt.textContent = `${k + 1}. ${r.it.country}: b = ${fmt(r.it.b, 1)}, ${r.x ? 'right' : 'wrong'}`; c.appendChild(tt);
    });
    box.appendChild(svg);
  };
})();
