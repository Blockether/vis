import type { GatewayClient } from '../lib/gateway';
import type { BrowserTab, SessionToolRequest } from '../lib/wire.generated';

type Browser = ReturnType<GatewayClient['tools']>['browser'];

export type SearchBrowser = Pick<Browser, 'scan_x'> & {
  tabs: Pick<Browser['tabs'], 'open' | 'close'>;
  profiles: Pick<Browser['profiles'], 'use'>;
  start?: Browser['start'];
};

// The host owns the tab. Never forward a frame's arbitrary method, URL, arguments or tab handle.
export function panelTools(browser: SearchBrowser, sid: string, active: () => boolean, approve: () => boolean | Promise<boolean>, authorized: () => Promise<boolean> = async () => true) {
  let tab: BrowserTab | undefined;
  let disposed = false;
  let running = false;
  let allowed = false;
  const denied = () => Error('Browser request denied.');
  const check = () => { if (disposed || !active()) throw denied(); };
  async function close() {
    const current = tab;
    tab = undefined;
    if (current) await browser.tabs.close({tab: current.id});
  }
  async function perform({name, kwargs}: SessionToolRequest) {
    if (name === 'browser.tabs.open' && !tab) {
      allowed ||= await approve();
      if (!allowed) throw denied();
      check();
      try {
        tab = await browser.tabs.open();
      } catch (error) {
        if (!browser.start || !(error instanceof Error && 'refusal' in error && error.refusal &&
            typeof error.refusal === 'object' && 'type' in error.refusal && error.refusal.type === 'browser_inactive')) throw error;
        check();
        await browser.start({engine:'webkit'});
        check();
        tab = await browser.tabs.open();
      }
      return {...tab};
    }
    if (!tab || kwargs?.tab !== tab.id) throw denied();
    if (name === 'browser.tabs.close') {
      await close();
      return null;
    }
    if (name === 'browser.profiles.use' && kwargs.profile === 'X') {
      tab = await browser.profiles.use({tab:tab.id, profile:'X'});
      return {...tab};
    }
    if (name === 'browser.scan_x' && tab.profile === 'X') {
      return (await browser.scan_x({tab:tab.id})).map(post => ({...post}));
    }
    throw denied();
  }
  return {
    async run(session: string, body: SessionToolRequest) {
      if (running || session !== sid || !body || !Array.isArray(body.args) || body.args.length) throw denied();
      check();
      running = true;
      try {
        if (!await authorized()) throw denied();
        check();
        const result = await perform(body);
        if (!await authorized()) throw denied();
        check();
        return result;
      } finally {
        running = false;
        if (disposed || !active()) await close();
      }
    },
    async dispose() {
      disposed = true;
      if (!running) await close();
    },
  };
}
