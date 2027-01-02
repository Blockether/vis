import type { BrowserPost as Post } from '../lib/wire.generated.ts';
import { record } from '../lib/unchecked.ts';

type Language = Post['lang'];
const ageLimit = 72 * 3600000;
const x = 'https://x.com';
function search(lang: Language) {
  const since = new Date(Date.now() - ageLimit).toISOString().slice(0, 10);
  const words =
    lang === 'PL'
      ? 'AI OR LLM OR "sztuczna inteligencja" OR ChatGPT OR Claude OR Gemini OR OpenAI'
      : 'AI OR LLM OR "artificial intelligence" OR ChatGPT OR Claude OR Gemini OR OpenAI';
  return (
    x +
    '/search?' +
    new URLSearchParams({
      q:
        '(' +
        words +
        ') lang:' +
        lang.toLowerCase() +
        ' since:' +
        since +
        ' -filter:replies -filter:retweets',
      src: 'typed_query',
      f: 'top',
    })
  );
}
// Only this fixed extractor runs on a public search page. Read a short preview, never a full timeline.
export function extract(snapshot?: Document) {
  const page = snapshot ?? document;
  if (page.location.origin !== 'https://x.com' || page.location.pathname !== '/search') return [];
  return Array.from(page.querySelectorAll<HTMLElement>('article[data-testid=tweet]'))
    .slice(0, 14)
    .flatMap((a) => {
      const t = a.querySelector<HTMLElement>('[data-testid=tweetText]');
      const time = a.querySelector('time');
      const url = time?.closest('a')?.href;
      if (
        !t ||
        !time ||
        !url ||
        (!snapshot && !a.getClientRects().length) ||
        a.closest('[hidden],[aria-hidden=true]') ||
        a.querySelector('[data-testid=placementTracking],[data-testid=icon-lock]') ||
        a.closest('[data-testid=placementTracking]')
      )
        return [];
      const label = a.querySelector('[data-testid=like],[data-testid=unlike]')?.getAttribute('aria-label');
      const n = label?.match(/^(\d{1,3}(?:[,.\s]\d{3})+|\d+)(?=\s+(?:likes?\b|polubie|polubił|lubię))/i);
      if (!n) return [];
      const text = (snapshot ? t.textContent ?? '' : t.innerText).replace(/\s+/g, ' ').trim();
      const subject = text.match(
        /\b(ChatGPT|OpenAI|Claude|Gemini|GPT[-.\d]*|LLMs?|AI|artificial intelligence|sztuczn\S* inteligencj\S*)\b/i,
      )?.[0];
      if (!subject) return [];
      const area = /honeypot|trapman/i.test(text)
        ? 'traps'
        : /prywatno|telemetr|privacy|tracking|spyware|secrets?|lokalizacj|location data|plaud/i.test(text)
        ? 'privacy'
        : /głos|\bmow[ayę]\b|voice|speech|\btts\b|audio/i.test(text)
        ? 'voice'
        : /koszt|token|cost|price|cen[ay]|pricing|\$\d/i.test(text)
          ? 'cost'
          : /agent|narzędzi|tools?/i.test(text)
            ? 'agents'
            : /kod|cod(e|ing)|programow|repo/i.test(text)
              ? 'code'
              : /local|lokaln|offline|on.device/i.test(text)
                ? 'local'
                : 'quality';
      return [
        {
          url,
          lang: t.lang.toUpperCase(),
          published: time.dateTime,
          likes: n[1].replace(/\D/g, ''),
          subject,
          area,
          preview: text.slice(0, 300).replace(/[\uD800-\uDBFF]$/, '') + (text.length > 300 ? '…' : ''),
        },
      ];
    });
}
const ideas = {
  traps: ['Kiedy agent powinien przestać otwierać linki?', 'When should an agent stop following links?'],
  privacy: ['Jak sprawdzić, co aplikacja wysyła poza komputer?', 'What data leaves the device?'],
  voice: [
    'Czy głos startuje szybciej niż kończy się odpowiedź?',
    'Does speech start before the answer finishes?',
  ],
  cost: ['Ile kosztuje jedno poprawne rozwiązanie?', 'What does one correct result cost?'],
  agents: ['Po ilu krokach agent potrzebuje pomocy?', 'How many steps before an agent needs help?'],
  code: ['Czy poprawka przechodzi test regresji?', 'Does the patch pass a regression test?'],
  local: ['Co da się uruchomić bez sieci?', 'What can run offline?'],
  quality: [
    'Czy wynik da się powtórzyć na tym samym zadaniu?',
    'Can we reproduce the result on the same task?',
  ],
};

function ranked(raw: string, lang: Language, posts: Map<string, Post>) {
  const rows: unknown = JSON.parse(raw);
  if (!Array.isArray(rows)) throw new Error('Invalid X results.');
  for (const item of rows) {
    const row = record<ReturnType<typeof extract>[number]>(item);
    if (!row || row.lang !== lang || typeof row.url !== 'string' || typeof row.published !== 'string' ||
      typeof row.likes !== 'string' || typeof row.subject !== 'string' || typeof row.area !== 'string' ||
      typeof row.preview !== 'string') continue;
    const match = /^https:\/\/x\.com\/(\w{1,15})\/status\/(\d+)$/.exec(row.url);
    const age = Date.now() - Date.parse(row.published);
    if (!match || !Number.isFinite(age) || age < 0 || age > ageLimit || !/^\d{1,12}$/.test(row.likes) ||
      !Object.hasOwn(ideas, row.area) || !/^[-\p{L}0-9. ]{1,32}$/u.test(row.subject)) continue;
    const title = row.subject + ' · ' + ideas[row.area as keyof typeof ideas][lang === 'PL' ? 0 : 1];
    posts.set(match[2], { url: row.url, lang, published: new Date(row.published).toISOString(),
      likes: row.likes, title: title.slice(0, 92), summary: '“' + row.preview.slice(0, 301) + '”' });
  }
}

export function xSearchPlan() {
  return {
    urls: [search('PL'), search('EN')],
    reader: '(' + extract.toString() + ')()',
  };
}

export function rankXPages(pages: readonly string[][]) {
  if (pages.length !== 2) throw Error('Expected PL and EN search pages.');
  return (['PL', 'EN'] as const).flatMap((lang, index) => {
    const posts = new Map<string, Post>();
    for (const raw of pages[index]) ranked(raw, lang, posts);
    return [...posts.values()].sort((a, b) => Number(b.likes) - Number(a.likes)).slice(0, 10);
  });
}
