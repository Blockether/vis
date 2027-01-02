// macOS Automation reads only public search results. Never run script inside a page.
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { JSDOM } from 'jsdom';
import { extract, rankXPages, xSearchPlan } from '../src/plugins/x-search.ts';

// Keep outer articles intact without counting quotes or returning embedded data.
export function articleMarkup(source) {
  const html = source.replace(/<script\b[^>]*>[\s\S]*?<\/script>/gi, '');
  const tags = /<\/?article\b[^>]*>/gi;
  const rows = [];
  let depth = 0, start = 0, row = '', match;
  while ((match = tags.exec(html)) && rows.length < 14) {
    if (match[0][1] !== '/') {
      if (depth === 0) start = match.index;
      if (depth === 1) row += html.slice(start, match.index);
      depth++;
    } else if (depth > 0) {
      depth--;
      if (depth === 1) start = tags.lastIndex;
      if (depth === 0) {
        row += html.slice(start, tags.lastIndex);
        if (/^<article\b[^>]*(?:data-testid="tweet"|role="none")/.test(row)) rows.push(row);
        row = '';
      }
    }
  }
  return rows;
}

const automation = String.raw`
${articleMarkup.toString()}
function run(args) {
  const safari = Application('Safari');
  if (!safari.running() || !safari.windows.length) return 'closed';
  const win = safari.windows[0];
  const target = args[0];
  win.tabs.push(safari.Tab({url: target}));
  const tab = win.tabs[win.tabs.length - 1];
  try {
    for (let i = 0; i < 10; i++) {
      delay(0.65);
      const url = tab.url();
      if (url === 'about:blank' || !url) continue;
      if (url !== target) return 'redirect';
      const source = tab.source() || '';
      if (tab.url() !== target) return 'redirect';
      if (source.includes('data-testid="loginButton"')) return 'login';
      const articles = articleMarkup(source);
      if (articles.length && (articles.length >= 4 || i >= 8)) {
        return articles.join('').replace(/<(?:img|source|video)\b[^>]*>|<svg\b[^>]*>[\s\S]*?<\/svg>/gi,'');
      }
    }
    return 'empty';
  } finally {
    if (tab.url() === target && win.currentTab().url() !== target) tab.close();
  }
}`;

// X also serves semantic articles without test IDs or <time> in Safari.
function normalize(document, lang) {
  for (const article of document.querySelectorAll('article[role="none"]:not([data-testid])')) {
    if (article.querySelector('[aria-label*="protected" i],[aria-label*="promoted" i],[aria-label="Ad"]')) continue;
    const link = article.querySelector('a[href*="/status/"]');
    const id = link?.getAttribute('href')?.match(/^\/\w{1,15}\/status\/(\d{18,20})$/)?.[1];
    const text = article.querySelector('div[dir="auto"]:has(> span)');
    const likes = [...article.querySelectorAll('[role=group] button[aria-label]')]
      .find(button => /^\d[\d,.\s]* (likes?\b|polubie|polubił|lubię)/i.test(button.ariaLabel));
    if (!id || !text || !likes) continue;
    const time = document.createElement('time');
    time.dateTime = new Date(Number(BigInt(id) >> 22n) + 1288834974657).toISOString();
    link.append(time);
    article.dataset.testid = 'tweet';
    const count = likes.closest('[role=group]').ariaLabel?.match(/(?:^|, )(\d{1,3}(?:[,.\s]\d{3})+|\d+) (?:likes?\b|polubie|polubił|lubię)/i);
    if (count) likes.setAttribute('aria-label', count[1] + ' Likes');
    likes.dataset.testid = 'like';
    text.dataset.testid = 'tweetText';
    text.lang ||= lang;
    if (article.querySelector('[aria-label="About automatic translation"]')) text.prepend('[X translation] ');
  }
}

export function safariPosts(pages) {
  return rankXPages(pages.map((html,index) => {
    const dom = new JSDOM(html, {url:xSearchPlan().urls[index]});
    try {
      for (const control of dom.window.document.querySelectorAll('button, a, [role=button]')) {
        if (/^(show more|pokaż więcej)$/i.test(control.textContent.trim())) control.replaceWith('…');
      }
      normalize(dom.window.document, index ? 'en' : 'pl');
      return [JSON.stringify(extract(dom.window.document))];
    } finally {
      dom.window.close();
    }
  }));
}

export async function scanSafari() {
  const pages = [];
  for (const url of xSearchPlan().urls) {
    const {stdout} = await promisify(execFile)('/usr/bin/osascript',[
      '-l','JavaScript','-e',automation,url+'#vis-scan-'+crypto.randomUUID()
    ],{timeout:16000,maxBuffer:6000000}).catch(error => {
      if (error.killed) throw Error('Safari Automation timed out. Check macOS Automation permission for the gateway.');
      if (error.stderr?.includes('-1743')) throw Error('Safari Automation denied');
      const code = error.stderr?.match(/\((-?\d+)\)/)?.[1];
      throw Error('Safari Automation unavailable' + (code ? ' (' + code + ')' : ''));
    });
    const html = stdout.trim();
    if (!html.startsWith('<article')) {
      const errors = new Map([['closed','Open Safari first'],['redirect','Safari left X search'],
        ['login','Sign in to X in Safari'],['empty','Safari returned no X articles']]);
      throw Error(errors.get(html) ?? 'Invalid Safari search result');
    }
    pages.push(html);
  }
  const posts = safariPosts(pages);
  if (!posts.length) throw Error('No matching public X results in Safari');
  return posts;
}
