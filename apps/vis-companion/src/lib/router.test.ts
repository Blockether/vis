import { describe, expect, it } from 'vitest';

import { isSessionEntered, parseRoute, parseSessionDeepLink, screenKey, sessionHash } from './router';

describe('Companion routes', () => {
  it.each(['', '#/', '#/unknown', '#/s', '#/CONNECT'])('uses the navigator for %j', (hash) => {
    expect(parseRoute(hash)).toEqual({ name: 'sessions' });
  });

  it('routes Machines without changing the address format', () => {
    expect(parseRoute('#/connect')).toEqual({ name: 'connect' });
    expect(parseRoute('#connect/legacy')).toEqual({ name: 'connect' });
  });

  it('preserves escaped session ids, the gateway id, and MCP app targets', () => {
    const hash = sessionHash('run/id %', 'gateway id');
    expect(parseRoute(`${hash}&app=iter-1/2`)).toEqual({
      name: 'session', sid: 'run/id %', gw: 'gateway id', app: 'iter-1/2',
    });
    expect(parseRoute(parseSessionDeepLink('vis://s/run%2Fid%20%25?gw=gateway%20id')!)).toEqual({
      name: 'session', sid: 'run/id %', gw: 'gateway id',
    });
  });
});

const gw = (url: string) => ({ conn: { url }, sid: 's1' });

describe('screenKey', () => {

  it('separates gateway from session so neither can forge the other', () => {
    // A naive `url + sid` join would make these two collide.
    expect(screenKey({ conn: { url: 'https://a/b' }, sid: 'c' })).not.toBe(
      screenKey({ conn: { url: 'https://a' }, sid: '/bc' }),
    );
  });
});

describe('isSessionEntered', () => {
  const enter = (target: Parameters<typeof screenKey>[0], from: Parameters<typeof screenKey>[0]) =>
    isSessionEntered(screenKey(from), screenKey(target));

  it('is true when the shell swaps to a different session or gateway', () => {
    expect(isSessionEntered(screenKey(gw('https://a')), screenKey(gw('https://b')))).toBe(true);
    expect(
      isSessionEntered(
        screenKey({ conn: { url: 'https://a' }, sid: 's1' }),
        screenKey({ conn: { url: 'https://a' }, sid: 's2' }),
      ),
    ).toBe(true);
  });

  it('is false for a re-render of the same session', () => {
    expect(enter(gw('https://a'), gw('https://a'))).toBe(false);
  });

  // The reported bug: tap "new session", open Settings while the POST is in
  // flight, and the create resolves into a screen change under the open modal.
  // The overlay must be dismissed on that landing, not left floating over a
  // transcript whose shell it was never measured against.
  it('dismisses overlays when an in-flight create lands under an open dialog', () => {
    let overlayOpen = false;
    let shown = screenKey(null);

    const navigate = (target: Parameters<typeof screenKey>[0]) => {
      const next = screenKey(target);
      const entered = isSessionEntered(shown, next);
      shown = next;
      if (entered) overlayOpen = false;
    };

    overlayOpen = true; // user opens Settings from the sessions list
    navigate(gw('https://a')); // POST /sessions resolves, App sets openTarget
    expect(overlayOpen).toBe(false);
  });

  // Its mirror: the gateway settings dialog closes the open session itself when
  // it promotes a gateway to primary, and has to outlive that.
  it('leaves an overlay alone when a session closes underneath it', () => {
    expect(isSessionEntered(screenKey(gw('https://a')), screenKey(null))).toBe(false);
  });
});
