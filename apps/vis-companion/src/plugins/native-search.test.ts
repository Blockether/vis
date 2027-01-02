// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { nativeTab } from '@/lib/browser-profile';
import { xProfileScope } from '@/lib/browser-profiles';
import { nativeSearch } from './native-search';
import { panelTools } from './panel-tools';
import type { BrowserReply } from '@/components/DesktopPage';

afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
});

it.each([false, true])('shares the visible profile and closes every hidden tab (login required %s)', async login => {
  vi.useFakeTimers();
  vi.stubGlobal('__TAURI__', {core:{Channel: class {
    send: (reply: BrowserReply) => void; constructor(send: (reply: BrowserReply) => void) { this.send = send; }
  }}});
  const scope = JSON.stringify(['https://gw.test', ['team']]);
  const visible = nativeTab('visible', xProfileScope(scope));
  const urls: string[] = [];
  let closes = 0;
  const browser = nativeSearch(scope, async (command, payload) => {
    const data = payload as {
      background:boolean; url:string; tab:{panel:number[];profile:number[]}; bounds:{x:number};
      action:{kind:string;id:string;query:string;reply:{send:(reply: BrowserReply) => void}};
    };
    if (command === 'browser_panel_open') {
      expect(data.background).toBe(true);
      expect(data.tab.profile).toEqual(visible.profile.id);
      expect(data.tab.panel).not.toEqual(visible.tab.panel);
      expect(data.bounds.x).toBeLessThan(0);
      urls.push(data.url);
    } else if (data.action.kind === 'close') closes++;
    else {
      const {id, query, reply, kind} = data.action;
      expect(kind).toBe('readX');
      expect(query).toBe(new URL(urls.at(-1)!).searchParams.get('q'));
      const lang = query.includes('lang:pl') ? 'PL' : 'EN';
      const text = JSON.stringify([{lang, url:'https://x.com/test/status/'+urls.length,
        published:new Date().toISOString(), likes:'3', subject:'AI', area:'code', preview:'AI'}]);
      reply.send({kind:'browser', id, ok:!login, text:login ? 'X sign-in required' : text});
    }
  });
  const bridge = panelTools(browser, 'sid', () => true, () => true);
  const first = await bridge.run('sid', {name:'browser.tabs.open', args:[], kwargs:{}});
  if (!first || Array.isArray(first)) throw Error();
  const next = await bridge.run('sid', {name:'browser.profiles.use', args:[], kwargs:{tab:first.id,profile:'X'}});
  if (!next || Array.isArray(next)) throw Error();
  const scan = bridge.run('sid', {name:'browser.scan_x', args:[], kwargs:{tab:next.id}});
  const result = scan.catch((error: Error) => error);
  await vi.runAllTimersAsync();
  if (login) expect(await result).toEqual(Error('X sign-in required'));
  else expect(await result).toMatchObject([{lang:'PL'}, {lang:'EN'}]);
  await bridge.dispose();
  expect(closes).toBe(login ? 1 : 2);
});
