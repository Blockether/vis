import { pageChannel } from '@/lib/page-channel';
import { nativeTab } from '@/lib/browser-profile';
import { xProfileScope } from '@/lib/browser-profiles';
import { currentPrivateRoute, proxyOptions, type HostInvoke } from '@/lib/private-links';
import { randomUuid } from '@/lib/uuid';
import type { BrowserTab } from '@/lib/wire.generated';
import type { SearchBrowser } from './panel-tools';
import { rankXPages, xSearchPlan } from './x-search';

function read(invoke: HostInvoke, panel: number[], query: string) {
  const id = randomUuid();
  return new Promise<string>((resolve, reject) => {
    const timer = setTimeout(() => reject(Error('X search timed out.')), 5000);
    const reply = pageChannel(page => {
      if (page.kind !== 'browser' || page.id !== id) return;
      clearTimeout(timer);
      if (page.reset) resolve('[]');
      else if (page.ok) resolve(page.text);
      else reject(Error(page.text));
    });
    invoke('browser_panel_update', {panel, action: {kind: 'readX', id, query, reply}})
      .catch(error => { clearTimeout(timer); reject(error); });
  });
}

// The host supplies both URLs. The plugin never receives the native profile or panel ID.
export function nativeSearch(scope: string, invoke: HostInvoke, active: () => boolean = () => true): SearchBrowser {
  const {profile, tab} = nativeTab('gateway-x-search', xProfileScope(scope));
  const panel = tab.panel;
  let current: BrowserTab | undefined;
  function select(profile: string): BrowserTab {
    current = {id: randomUuid(), engine: 'webkit', profile};
    return current;
  }
  function check(id: string) {
    if (!active() || id !== current?.id) throw Error('Expired browser tab.');
  }
  async function search(url: string, id: string) {
    check(id);
    const route = currentPrivateRoute();
    const query = new URL(url).searchParams.get('q');
    if (!query || !profile.persistent) throw Error('Enable persistent storage for X · Gateway.');
    const bounds = {x:-4096, y:-4096, width:1280, height:900};
    await invoke('browser_panel_open', {
      tab: {panel, profile: profile.id}, url, bounds, background: true, events: pageChannel(() => {}),
      route: route && proxyOptions(route),
    });
    try {
      const rows: string[] = [];
      const deadline = Date.now() + 18000;
      let samples = 0;
      while (Date.now() < deadline && samples < 6) {
        await new Promise(resolve => setTimeout(resolve, 850));
        check(id);
        const batch = await read(invoke, panel, query);
        if (batch !== '[]') rows.push(batch);
        if (rows.length) samples++;
      }
      return rows;
    } finally {
      await invoke('browser_panel_update', {panel, action:{kind:'close'}});
    }
  }
  return {
    tabs: {
      open: async () => select('Default'),
      close: async ({tab}) => { if (tab === current?.id) current = undefined; return null; },
    },
    profiles: {
      use: async ({tab, profile}) => {
        check(tab);
        if (profile !== 'X') throw Error('Unsupported profile.');
        return select(profile);
      },
    },
    scan_x: ({tab:id}) => new Promise((resolve, reject) => {
      tab.enqueue(async () => {
        check(id);
        if (current?.profile !== 'X') throw Error('Select X first.');
        const [pl, en] = xSearchPlan().urls;
        resolve(rankXPages([await search(pl, id), await search(en, id)]));
      }, reject);
    }),
  };
}
