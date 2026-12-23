import { describe, expect, it } from 'vitest';

import { isSessionEntered, screenKey } from './router';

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

  // Its mirror: the gateway settings dialog closes the open session itself when
  // it promotes a gateway to primary, and has to outlive that.
  it('leaves an overlay alone when a session closes underneath it', () => {
    expect(isSessionEntered(screenKey(gw('https://a')), screenKey(null))).toBe(false);
  });
});
