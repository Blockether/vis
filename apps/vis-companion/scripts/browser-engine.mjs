// Private engine adapter. The Rust worker owns handles, profiles and method dispatch.
import { createInterface } from 'node:readline';
import { join } from 'node:path';
import { rankXPages, xSearchPlan } from '../src/plugins/x-search.ts';

const contexts = new Map();
const pages = new Map();
const root = process.argv[2];

// A handle may switch to the native X store before any page needs an engine.
function open(spec) {
  pages.set(spec.id, {spec});
}

async function materialize(id) {
  const tab = pages.get(id);
  if (!tab) throw Error('Unknown page');
  if (tab.page) return tab.page;
  const {profile, engine} = tab.spec;
  if (process.platform === 'darwin' && profile === 'X') throw Error('X requires the gateway browser host');
  const { chromium, firefox, webkit } = await import('playwright');
  const name = Buffer.from(profile).toString('hex');
  let context = contexts.get(name);
  if (!context) {
    const driver = { chrome: chromium, webkit, firefox }[engine];
    context = await driver.launchPersistentContext(join(root, engine, name), {
      headless: true, ...(engine === 'chrome' && { channel: 'chrome' }),
      timeout: 15000, acceptDownloads: false, viewport: { width: 1280, height: 900 },
    });
    contexts.set(name, context);
    context.on('close', () => contexts.delete(name));
    for (const old of context.pages()) await old.close();
  }
  const page = await context.newPage();
  page.on('popup', popup => void popup.close());
  tab.page = page;
  return page;
}

async function close(id) {
  const tab = pages.get(id);
  if (!tab) throw Error('Unknown page');
  await tab.page?.close();
  pages.delete(id);
}

async function search(page, url, reader) {
  const response = await page.goto(url, { waitUntil: 'domcontentloaded', timeout: 14000 });
  if (!response?.ok()) throw Error('HTTP ' + response?.status());
  const deadline = Date.now() + 8500;
  const batches = [];
  while (Date.now() < deadline && batches.length < 6) {
    await page.waitForTimeout(800);
    const location = new URL(page.url());
    if (location.origin !== 'https://x.com') throw Error('Unexpected search origin');
    if (/^\/(login|i\/flow\/login|i\/jf\/onboarding)(\/|$)/.test(location.pathname) ||
        await page.locator('[data-testid=loginButton], input[autocomplete=username]').count()) {
      throw Error('X sign-in required');
    }
    if (location.pathname !== '/search' ||
        location.searchParams.get('q') !== new URL(url).searchParams.get('q')) continue;
    const rows = await page.evaluate(reader);
    batches.push(JSON.stringify(rows));
    if (rows.length) await page.mouse.wheel(0, 720);
  }
  if (!batches.length) throw Error('No search page');
  return batches;
}

async function scan(page) {
  const { urls, reader } = xSearchPlan();
  const batches = [], errors = [];
  for (const url of urls) {
    try {
      batches.push(await search(page, url, reader));
      errors.push('');
    } catch (reason) {
      batches.push([]);
      errors.push(reason.message.split('\n')[0].slice(0, 128));
    }
  }
  const posts = rankXPages(batches);
  if (!posts.length && errors.some(Boolean)) throw Error('PL: ' + errors[0] + ' / EN: ' + errors[1]);
  return posts;
}

async function run(command) {
  switch (command.operation) {
    case 'open': open(command.page); break;
    case 'switch':
      open(command.page);
      await close(command.previous);
      break;
    case 'close': await close(command.tab); break;
    case 'scan_safari': {
      if (process.platform !== 'darwin' || pages.get(command.tab)?.spec.profile !== 'X') {
        throw Error('Expected the gateway X profile');
      }
      const { scanSafari } = await import('./safari-x.mjs');
      return scanSafari();
    }
    case 'scan': return scan(await materialize(command.tab));
    default: throw Error('Unknown engine command');
  }
  return null;
}

try {
  for await (const line of createInterface({ input: process.stdin })) {
    try {
      const result = await run(JSON.parse(line));
      console.log(JSON.stringify({ status: 'success', result }));
    } catch (error) {
      console.log(JSON.stringify({ status: 'failure', error: { type: 'BrowserError', message: error.message.split('\n')[0].slice(0, 320) } }));
    }
  }
} finally {
  await Promise.allSettled([...contexts.values()].map(context => context.close()));
}
