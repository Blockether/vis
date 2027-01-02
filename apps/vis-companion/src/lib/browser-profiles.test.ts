// @vitest-environment jsdom
import { expect, it } from 'vitest';
import { renderHook } from '@testing-library/react';
import { browserScope, nativeTab } from './browser-profile';
import { useBrowserProfiles, xProfileScope } from './browser-profiles';

it('uses the normal X store across sessions on one gateway without merging Default or other gateways', () => {
  const scope = browserScope('https://one.test', 'a', ['team'])!;
  const {result} = renderHook(() => useBrowserProfiles(scope, 'a', true));
  const shared = result.current.rows.find(row => row.name === 'X · Gateway')!;
  expect(shared).toBeDefined();
  localStorage.setItem('vis.browserTabProfile.a', shared.id);
  const selected = renderHook(() => useBrowserProfiles(scope, 'a', true)).result.current;
  expect(selected.scope).toBe(xProfileScope(scope));
  const id = nativeTab('a', selected.scope).profile.id;
  expect(nativeTab('b', xProfileScope(browserScope('https://one.test', 'b', ['other'])!)).profile.id).toEqual(id);
  expect(nativeTab('a', scope).profile.id).not.toEqual(id);
  expect(nativeTab('a', xProfileScope(browserScope('https://two.test', 'a', ['team'])!)).profile.id).not.toEqual(id);
});
