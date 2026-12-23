import { expect, it, vi } from 'vitest';
import { identityLink, takeIdentityLink } from './identity-link';

const secret = `${'ab'.repeat(32)}#${'cd'.repeat(32)}`;
const invitation = `vis://invite/person/${secret}`;
const hash = `#/identity?invite=${encodeURIComponent(invitation)}`;

function page(at: string) {
  const history = { state: null, replaceState: vi.fn() };
  return { history, location: { hash: at, pathname: '/', search: '' } } as unknown as
    Pick<Window, 'location' | 'history'> & { history: typeof history };
}

it('reads both forms of an owner link and an invitation', () => {
  for (const link of [invitation, `vis://owner/${secret}`]) {
    expect(identityLink(link)).toBe(link);
    expect(identityLink(`https://vis.example.com/#/identity?invite=${encodeURIComponent(link)}`)).toBe(link);
  }
});

it('refuses other text', () => {
  for (const text of ['', 'https://vis.example.com/', `${invitation}0`, 'vis://gateway?url=http://x',
    `https://vis.example.com/sub${hash}`, '#/identity?invite=%', `javascript:${hash}`]) {
    expect(identityLink(text)).toBeNull();
  }
});

it('takes the secret out of the address bar, also when the link is damaged', () => {
  for (const [at, link] of [[hash, invitation], ['#/identity?invite=%', null], ['#/identity?other', null]] as const) {
    const win = page(at);
    expect(takeIdentityLink(win)).toBe(link);
    expect(win.history.replaceState).toHaveBeenCalledExactlyOnceWith(null, '', '/#/identity');
  }
  for (const at of ['#/identity', '#/s/one', '']) {
    const win = page(at);
    expect(takeIdentityLink(win)).toBeNull();
    expect(win.history.replaceState).not.toHaveBeenCalled();
  }
});
