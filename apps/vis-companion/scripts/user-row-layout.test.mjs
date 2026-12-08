import { fileURLToPath } from 'node:url';
import { THEMES } from '../src/lib/themes.generated.ts';
import { chromium } from 'playwright';
import { build } from 'vite';
import { beforeAll, expect, it } from 'vitest';

const fixture = `
import { createRoot } from 'react-dom/client';
import { StoredTurnRow, transcriptColumnClass } from './components/TranscriptRows';
import './index.css';

const turns = ['First request', 'Next request'].map((request, i) => ({
  turn_id: String(i), position: i + 1, request, content: [{ type: 'text', text: 'Reply' }],
}));
createRoot(document.getElementById('root')!).render(
  <main className={transcriptColumnClass({ zen: false, outline: false, empty: false })}>
    {turns.map(turn => <StoredTurnRow key={turn.turn_id} turn={turn} settled />)}
  </main>,
);
`;

let output;
beforeAll(async () => {
  if (!process.env.CI) return;
  ({ output } = await build({
    root: fileURLToPath(new URL('..', import.meta.url)),
    logLevel: 'error',
    plugins: [{
      name: 'user-row-fixture',
      enforce: 'pre',
      transform(code, id) {
        return id.endsWith('/src/main.tsx') ? { code: fixture, map: null } : undefined;
      },
    }],
    build: { write: false },
  }));
}, 60_000);

it.runIf(process.env.CI)('aligns each user heading and body with one line above the heading', async () => {
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage({ viewport: { width: 1200, height: 80 } });
    await page.route('http://127.0.0.1/**', async route => {
      const pathname = new URL(route.request().url()).pathname.slice(1) || 'index.html';
      const asset = output.find(entry => entry.fileName === pathname);
      if (!asset) return route.fulfill({ status: 404, body: '' });
      await route.fulfill({
        contentType: pathname.endsWith('.js') ? 'text/javascript'
          : pathname.endsWith('.css') ? 'text/css'
            : pathname.endsWith('.html') ? 'text/html' : 'application/octet-stream',
        body: asset.type === 'chunk' ? asset.code : Buffer.from(asset.source),
      });
    });
    await page.goto('http://127.0.0.1/');
    await page.getByText('Next request', { exact: true }).waitFor();
    for (const { id } of THEMES) {
      await page.evaluate(id => { document.documentElement.dataset.theme = id; }, id);
      const rows = await page.locator('[data-turn-id] > article[data-transcript-message]:first-child').evaluateAll(articles =>
        articles.map(article => {
          const [heading, body] = article.children;
          const row = article.parentElement;
          const previous = row.previousElementSibling;
          const top = previous ? previous.getBoundingClientRect().bottom : row.parentElement.getBoundingClientRect().top;
          const range = document.createRange();
          range.selectNodeContents(body);
          return {
            gap: heading.getBoundingClientRect().top - top,
            line: parseFloat(getComputedStyle(article).lineHeight),
            inset: range.getBoundingClientRect().left - heading.getBoundingClientRect().left,
            borders: [getComputedStyle(body).borderLeftWidth, getComputedStyle(body).borderRightWidth],
            align: getComputedStyle(body.querySelector('p')).textAlign,
          };
        }));
      expect(rows).toHaveLength(2);
      for (const row of rows) {
        expect(row.gap).toBeCloseTo(row.line, 1);
        expect(row.inset).toBe(0);
        expect(row.borders).toEqual(['0px', '0px']);
        // The human's prose keeps the justified edge of the agent's prose.
        expect(row.align).toBe('justify');
      }
    }
  } finally {
    await browser.close();
  }
}, 60_000);
