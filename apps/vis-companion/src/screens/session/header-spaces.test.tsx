// @vitest-environment jsdom
import { act, cleanup, renderHook } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import { useDeskRail } from '../../lib/fit-rows';
import { useSidebar } from '../../lib/sidebar';
import { onSpaceReveal } from '../../lib/space-changes';
import { useSessionSpaces } from './header';

vi.mock('../../lib/fit-rows', async original => ({
  ...await original<typeof import('../../lib/fit-rows')>(),
  useDeskRail: vi.fn(),
}));

afterEach(() => { cleanup(); localStorage.clear(); });

type Args = Parameters<typeof useSessionSpaces>;

function show(isDesk: boolean, isHeld: boolean) {
  vi.mocked(useDeskRail).mockReturnValue(isDesk);
  const off = onSpaceReveal(id => isHeld && id === 'brief');
  const [onBack, setError] = [vi.fn(), vi.fn()];
  const session = { id: 's1', project_id: 'p', root: '/work', space_ids: ['away', 'brief'] } as Args[2];
  const { result } = renderHook(() =>
    useSessionSpaces({ base: 'b' } as Args[0], 's1', session, vi.fn(), false, onBack, setError));
  act(() => result.current?.show());
  off();
  return { onBack, setError };
}

it('leaves the session for its Space only in a narrow window', () => {
  expect(show(false, true).onBack).toHaveBeenCalledOnce();
  expect(show(true, true).onBack).not.toHaveBeenCalled();
});

it('stays in the session and says so when the list does not hold the Space', () => {
  const { onBack, setError } = show(false, false);
  expect(onBack).not.toHaveBeenCalled();
  expect(setError).toHaveBeenCalledExactlyOnceWith('This Space is not in the session list now.');
});

it('brings a hidden sidebar back for a Space it holds', () => {
  const { result } = renderHook(() => useSidebar('pane'));
  act(() => result.current[1]());
  expect(result.current[0]).toBe(false);
  show(true, false);
  expect(result.current[0]).toBe(false);
  show(true, true);
  expect(result.current[0]).toBe(true);
  show(true, true);
  expect(result.current[0]).toBe(true);
});
