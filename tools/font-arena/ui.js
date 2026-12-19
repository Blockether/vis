const $ = (s) => document.querySelector(s);
const app = $('#app');
const dialog = $('#detail');
const esc = (value) =>
  String(value)
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;');
const letters = ['A', 'B'];
const icons = {
  activity: 'M2 9h3l3-6 3 12 3-6h2',
  thought: 'M6 13h6m-5 3h4M6 11C0 5 5 2 9 2s9 3 3 9',
  code: 'M5 5L1 9l4 4m8-8 4 4-4 4M11 2L7 16',
};
const icon = (id) =>
  `<svg width="15" height="15" viewBox="0 0 18 18" fill="none" stroke="currentColor" stroke-width="1.5" aria-hidden="true"><path d="${icons[id]}"/></svg>`;
let state,
  busy = false,
  ready = false,
  side = 0,
  timer,
  refreshTimer,
  generation = 0;
function message(text) {
  clearTimeout(timer);
  $('#toast').textContent = text;
  timer = setTimeout(() => ($('#toast').textContent = ''), 2100);
}
function details(html) {
  $('#inside').innerHTML = html;
  dialog.showModal();
}
$('#close').onclick = () => dialog.close();
dialog.onclick = (e) => {
  if (e.target === dialog) dialog.close();
};
function showPair(id) {
  details(`<h2>Próbka ${id + 1}</h2>${sample(id)}`);
}
function sample(id) {
  const [text, code] = state.pairs[id];
  const s = state.sample;
  const lines = s.code.map((raw) =>
    raw
      .split(/("[^"]*")/g)
      .map((token, i) =>
        i % 2
          ? '<span class="str">' + esc(token) + '</span>'
          : esc(token)
              .replace(/\b(await|for|in)\b/g, '<span class="kw">$1</span>')
              .replace(/\b(bash|print|range)\b/g, '<span class="fn">$1</span>'),
      )
      .join(''),
  );
  return `<div class="sample" style="--text:'${text}';--code:'${code}'">
    <div><p>${esc(s.note)
      .split(String.fromCharCode(96))
      .map((t, i) => (i % 2 ? '<span class="file">' + t + '</span>' : t))
      .join('')}</p></div>
    <div><div class="label">${icon('activity')} Activity</div>
    <div class="activity">${s.activity.map((line) => '<div>' + esc(line) + '</div>').join('')}</div></div>
    <div><div class="label">${icon('thought')} Thinking</div><p class="thought">${esc(s.thinking)}</p></div>
    <div class="code"><div class="label">${icon('code')} Code</div><pre>${lines.join('\n')}</pre></div>
  </div>`;
}
async function request(path = 'state', data) {
  const response = await fetch(
    path,
    data
      ? { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(data) }
      : {},
  );
  const result = await response.json();
  if (!response.ok) throw Error(result.error || 'Błąd połączenia');
  return result;
}
async function load(path, data) {
  if (busy) return;
  busy = true;
  clearTimeout(refreshTimer);
  try {
    state = await request(path, data);
    side = 0;
    render();
    if (path === 'vote' || path === 'undo') window.scrollTo(0, 0);
  } catch (e) {
    message(e.message);
    if (!state)
      app.innerHTML =
        '<div class="panel join">Nie udało się połączyć. <button id="retry">Spróbuj ponownie</button></div>';
    if ($('#retry')) $('#retry').onclick = () => load();
    if (path === 'vote' || path === 'undo') refreshTimer = setTimeout(() => load(), 700);
  } finally {
    busy = false;
  }
}
function selectSide(i) {
  side = i;
  document.querySelectorAll('.card').forEach((el, k) => el.classList.toggle('visible', i === k));
  document
    .querySelectorAll('[data-side]')
    .forEach((el, k) => el.setAttribute('aria-pressed', String(i === k)));
}
function vote(i) {
  if (!busy && ready && state.match && !dialog.open) load('vote', { done: state.done, win: state.match[i] });
}
function undo() {
  if (!busy && state.done && !dialog.open) load('undo', { done: state.done });
}
function login() {
  app.innerHTML = `<form class="panel join"><div><div class="eyebrow">Finał · 20 par</div><h1>Kto głosuje?</h1></div>
  <p>50 pojedynków. W każdym wybierz zestaw, w którym wygodniej czytać rozmowę i kod.</p>
  <div class="left"><button type="button">Aleks</button><button type="button">Wojtek</button></div>
  <label>Imię lub pseudonim<input required name="person" maxlength="28" autocomplete="given-name" placeholder="Wpisz swoje imię"></label>
  <button class="primary">Zaczynam →</button><small>Organizator zobaczy imię i postęp. Wróć w tej samej przeglądarce, żeby dokończyć głosowanie.</small></form>`;
  const form = $('form');
  form
    .querySelectorAll('button[type=button]')
    .forEach((b) => (b.onclick = () => (form.elements.person.value = b.textContent)));
  form.onsubmit = (e) => {
    e.preventDefault();
    load('join', { name: form.elements.person.value });
  };
}
async function waitForFonts(ids, version) {
  const promises = ids.flatMap((id) =>
    state.pairs[id].map(async (font, i) => {
      const faces = await document.fonts.load(
        '400 ' + (i ? '11' : '14') + 'px "' + font + '"',
        'Zażółć gęślą jaźń 0Il1 {}',
      );
      if (faces.length < 2) throw Error(font);
      if (!i) await document.fonts.load('600 12px "' + font + '"', 'Ab ć');
    }),
  );
  try {
    await Promise.all(promises);
    if (version !== generation) return;
    ready = true;
    document.querySelectorAll('[data-vote]').forEach((b) => (b.disabled = false));
    $('#saved').hidden = true;
  } catch {
    if (version === generation) $('#saved').innerHTML = 'Brakuje kroju. <button>Odśwież</button>';
    if ($('#saved button')) $('#saved button').onclick = () => location.reload();
  }
}
function duel() {
  const { match, done } = state;
  const action = (i) =>
    `<button data-vote="${i}" class="pick" disabled>Wybieram ${letters[i]}<kbd aria-hidden="true">${i ? '→' : '←'}</kbd></button>`;
  app.innerHTML = `
    <div class="mobile switch" role="group" aria-label="Porównaj próbki">
      <button data-side="0" aria-label="Podgląd A">A</button>
      <button data-side="1" aria-label="Podgląd B">B</button>
    </div>
    <div class="columns">${match
      .map(
        (id, i) => `<article aria-label="Próbka ${letters[i]}" class="card">
      <div class="letter">${letters[i]}</div>${sample(id)}${action(i)}</article>`,
      )
      .join('')}</div>
    <div class="mobile choices">${action(0)}${action(1)}</div>
    <div id="saved" role="status">Ładowanie…</div>`;
  selectSide(side);
  document.querySelectorAll('[data-side]').forEach((el) => (el.onclick = () => selectSide(+el.dataset.side)));
  document.querySelectorAll('[data-vote]').forEach((el) => (el.onclick = () => vote(+el.dataset.vote)));
  $('#back').disabled = !done;
  $('#back').onclick = undo;
  waitForFonts(match, generation);
}
function finalView() {
  const { admin, phase, ranking, participants = [], invite, starting, tunnelError } = state;
  const closed = phase === 'closed';
  const count = participants.filter((p) => p.done === 50).length;
  if (state.phone && !closed) {
    app.innerHTML =
      '<div class="panel join"><h1>20 par w finale</h1><p>Otwórz panel na komputerze, żeby zaprosić znajomych.</p>' +
      (phase === 'solo' ? '<button id="undo">Cofnij ostatni wybór</button>' : '') +
      '</div>';
    if ($('#undo')) $('#undo').onclick = undo;
    return;
  }
  if (!admin && !closed) {
    app.innerHTML = `<div class="panel join"><div class="eyebrow">50 / 50</div><h1>Dzięki!</h1><p>Wszystkie wybory zapisane. Piątka pojawi się tutaj po zamknięciu głosowania.</p><button id="undo">Cofnij ostatni głos</button></div>`;
    $('#undo').onclick = undo;
    refreshTimer = setTimeout(() => load(), 15000);
    return;
  }
  const scores = closed || count > 0;
  app.innerHTML = `<div class="title"><div><div class="eyebrow">${closed ? 'Wynik końcowy' : 'Selekcja ukończona'}</div>
    <h1>${closed ? 'Pięć najlepszych par' : '20 par w finale'}</h1></div>
    ${phase === 'solo' ? '<button id="undo">↶ Cofnij ostatni głos</button>' : ''}</div>
    ${
      admin
        ? `<div class="panel">
      ${
        closed
          ? '<h2>Głosowanie zakończone</h2>'
          : `<h2>Głosowanie znajomych</h2>
      <p>Każda osoba wybiera 50 razy. Każdy zestaw pojawi się pięć razy. Wyniki uwzględniają wyłącznie pełne karty.</p>
      ${
        !invite && !starting
          ? `<p class="quiet">Udostępnisz przez Cloudflare tylko finał i próbkę sesji. Link działa, gdy komputer jest włączony. Po starcie finału nie cofniesz selekcji.</p>
      <button id="share" class="primary">Utwórz link Cloudflare →</button>`
          : ''
      }
      ${starting ? 'Łączę z Cloudflare…' : ''}
      ${tunnelError ? '<p>' + tunnelError + '</p>' : ''}`
      }
      ${closed && !invite && !starting ? '<button id="share">Utwórz link do wyników</button>' : ''}
      ${closed && starting ? 'Łączę z Cloudflare…' : ''}
      ${invite ? `<input id="invite" readonly value="${esc(invite)}"><div class="left"><button id="copy">Kopiuj link</button><button id="stop">Wyłącz link</button></div>` : ''}
      <p>Ukończone karty · ${count} / ${participants.length}</p>
      ${participants.map((p) => '<div class="row"><span>' + esc(p.name) + '</span><span class="mono">' + p.done + ' / 50</span></div>').join('')}
      ${!closed && phase === 'group' ? '<button id="finish" ' + (count < 2 ? 'disabled' : '') + '>Zamknij i wybierz piątkę · min. 2 osoby</button>' : ''}
    </div>`
        : ''
    }
    <p class="quiet">${scores ? 'Wygrane pojedynki' : 'Kolejność bez znaczenia'} · wybierz parę, by zobaczyć próbkę</p>
    ${ranking
      .slice(0, closed ? 5 : 20)
      .map(({ id, wins }, i) => {
        return `<div class="result"><span class="mono">${String(i + 1).padStart(2, '0')}</span>
        <button class="name" data-id="${id}" style="font-family:'${state.pairs[id][0]}'">Próbka ${id + 1} <small style="font-family:'${state.pairs[id][1]}'">print(r.stdout)</small></button>
        <span class="score">${scores ? wins : '↗'}</span></div>`;
      })
      .join('')}`;
  document.querySelectorAll('[data-id]').forEach((b) => (b.onclick = () => showPair(+b.dataset.id)));
  if ($('#undo')) $('#undo').onclick = undo;
  for (const name of ['share', 'stop', 'finish'])
    if ($('#' + name))
      $('#' + name).onclick = () => {
        if (
          name === 'stop' &&
          !confirm(
            'Wyłączyć link? Nowy link zmieni adres i uczestnicy nie odzyskają w nim niedokończonych kart.',
          )
        )
          return;
        if (name !== 'finish' || confirm('Zamknąć głosowanie? Niepełne karty nie wejdą do wyniku.'))
          load(name, {});
      };
  if ($('#copy'))
    $('#copy').onclick = async () => {
      try {
        await navigator.clipboard.writeText(invite);
        message('Skopiowano link');
      } catch {
        $('#invite').select();
      }
    };
  if (starting || (!closed && invite)) refreshTimer = setTimeout(() => load(), starting ? 1500 : 10000);
}
function render() {
  ready = false;
  generation++;
  $('header').hidden = !state.match;
  $('#back').hidden = !state.match;
  $('#progress').innerHTML = state.match ? `<b>${state.done}</b> / ${state.total}` : '';

  $('#track div').style.width = state.login ? '0%' : (100 * state.done) / state.total + '%';
  if (state.login) {
    if (state.phase === 'closed') app.innerHTML = '<div class="panel join">Głosowanie zakończone.</div>';
    else login();
  } else if (state.match && state.phase !== 'closed') duel();
  else finalView();
}
document.addEventListener('keydown', (e) => {
  if (
    e.repeat ||
    dialog.open ||
    e.altKey ||
    e.ctrlKey ||
    e.metaKey ||
    !state?.match ||
    state.phase === 'closed'
  )
    return;
  if (e.key === 'ArrowLeft' || e.key === 'ArrowRight') {
    e.preventDefault();
    vote(e.key === 'ArrowLeft' ? 0 : 1);
  }
});
let start;
app.addEventListener(
  'touchstart',
  (e) => {
    start = e.touches[0];
  },
  { passive: true },
);
app.addEventListener(
  'touchend',
  (e) => {
    if (!start || !state?.match || !window.matchMedia('(max-width: 700px)').matches) return;
    const dx = e.changedTouches[0].clientX - start.clientX;
    if (Math.abs(dx) > 55 && Math.abs(dx) > Math.abs(e.changedTouches[0].clientY - start.clientY) * 2)
      selectSide(dx < 0 ? 1 : 0);
  },
  { passive: true },
);
load();
