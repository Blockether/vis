import { createVisClient } from './index.ts';

/** Use an authenticated gateway session. Clients never start a local engine. */
export function createBrowser({ url, token, sid }: { url: string; token: string; sid: string }) {
  return createVisClient({ url, token }).browser(sid);
}
