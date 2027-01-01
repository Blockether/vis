import type { browserTabs, BrowserAction } from '../lib/browser-control';
import { record } from '../lib/unchecked.ts';

type Language = 'PL' | 'EN';
type Tabs = ReturnType<typeof browserTabs>;
type Post = { lang: Language; url: string; published: string; likes: string; title: string; summary: string };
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
function extract() {
  if (location.origin !== 'https://x.com' || location.pathname !== '/search') return [];
  return Array.from(document.querySelectorAll<HTMLElement>('article[data-testid=tweet]'))
    .slice(0, 14)
    .flatMap((a) => {
      const t = a.querySelector<HTMLElement>('[data-testid=tweetText]');
      const time = a.querySelector('time');
      const url = time?.closest('a')?.href;
      if (
        !t ||
        !time ||
        !url ||
        !a.getClientRects().length ||
        a.querySelector('[data-testid=placementTracking],[data-testid=icon-lock]') ||
        a.closest('[data-testid=placementTracking]')
      )
        return [];
      const label = a.querySelector('[data-testid=like],[data-testid=unlike]')?.getAttribute('aria-label');
      const n = label?.match(/^(\d{1,3}(?:[,.\s]\d{3})+|\d+)(?=\s+(?:likes?\b|polubie|polubił|lubię))/i);
      if (!n) return [];
      const text = t.innerText.replace(/\s+/g, ' ').trim();
      const subject = text.match(
        /\b(ChatGPT|OpenAI|Claude|Gemini|GPT[-.\d]*|LLMs?|AI|artificial intelligence|sztuczn\S* inteligencj\S*)\b/i,
      )?.[0];
      if (!subject) return [];
      const area = /głos|mow[ayę]|voice|speech|tts|audio/i.test(text)
        ? 'voice'
        : /koszt|token|cost|price|cen[ay]|pricing/i.test(text)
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
          preview: text.slice(0, 132) + (text.length > 132 ? '…' : ''),
        },
      ];
    });
}
const ideas = {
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
      likes: row.likes, title: title.slice(0, 92), summary: '“' + row.preview.slice(0, 133) + '”' });
  }
}

// Only the selected, visible Vis tab can run the fixed reader. Navigation revokes JS.
export async function scanX(tabs: Tabs, tab: string, signal: AbortSignal) {
  const collected: Post[] = [];
  const visible = () => tabs.xTabs().some(item => item.id === tab);
  const run = async (action: BrowserAction) => {
    signal.throwIfAborted();
    if (!visible()) throw new Error('Sign in to X in the selected Browser profile.');
    const reply = await tabs.run({ kind: 'page', tab, action }, () => {}, signal);
    if (typeof reply !== 'string') throw new Error('Missing Browser reply.');
    return reply;
  };
  if (!visible()) throw new Error('Select an open X tab.');
  await tabs.run({ kind: 'tabs.focus', tab }, () => {}, signal);
  for (const lang of ['PL', 'EN'] as const) {
    const posts = new Map<string, Post>();
    await run({ kind: 'navigate', url: search(lang) });
    const limit = Date.now() + 45000;
    while (!tabs.canRead(tab)) {
      signal.throwIfAborted();
      if (!visible() || Date.now() > limit) throw new Error('Allow JS on each visible X search page.');
      await new Promise(resolve => setTimeout(resolve, 250));
    }
    for (let pass = 0; pass < 6; pass++) {
      await run({ kind: 'snapshot' });
      ranked(await run({ kind: 'evaluate', expression: '(' + extract.toString() + ')()' }), lang, posts);
      if (pass === 5 || posts.size >= 40) break;
      await run({ kind: 'scroll', direction: 'down' });
      await new Promise(resolve => setTimeout(resolve, 750));
    }
    collected.push(...[...posts.values()].sort((a, b) => Number(b.likes) - Number(a.likes)).slice(0, 10));
  }
  return collected;
}
