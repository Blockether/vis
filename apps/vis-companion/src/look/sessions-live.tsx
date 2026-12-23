import { useEffect, useRef } from 'react';
import { renderSessionsScreen } from '../screens/sessions-screen-harness';
import type { Session, SessionGroup } from '../lib/wire.generated';
import { projectTally, sessionGroup, sessionRow } from '../test-wire';

/**
 * Select inside one group on the Sessions screen.
 * States: menu (Select sessions in the group's menu), select (two of three rows), actions (the group's bulk menu),
 * shift (Shift-click on a row starts the same mode, with no menu).
 */
const ROOT = '/Users/dev/vis';
const ago = (minutes: number) => Date.now() - minutes * 60_000;
const GROUPS: SessionGroup[] = [
  sessionGroup({ id: 'g-ui', name: 'Refactor UI', color: 'blue', session_count: 3 }),
  sessionGroup({ id: 'g-gw', name: 'Gateway', color: 'amber', session_count: 2 }),
];
const ROWS: Session[] = ([
  ['1fa3f991', 'Usuwanie napisów z interfejsu', 4, 3, 'g-ui'],
  ['06fe95b7', 'Delete or Not Provider Decision', 1, 55, 'g-ui'],
  ['215644cb', 'Casual Polish Greeting Chat', 7, 60, 'g-ui'],
  ['9c01ab42', 'Companion bulk actions', 12, 120, 'g-gw'],
  ['4e77d210', 'Gateway IPv6 bind', 3, 1500, 'g-gw'],
  ['b81f0c3e', 'Release notes v0.5.36', 2, 2900, null],
  ['c3d2e1f0', 'Fix flaky TUI test', 5, 4000, null],
] satisfies [string, string, number, number, string | null][]).map(([id, title, turns, minutes, group]) =>
  sessionRow({ id: `${id}-0000-4000-8000-000000000000`, title, turn_count: turns, modified_at: ago(minutes), root: ROOT, project_id: 'p-vis', group_ids: group ? [group] : [] }),
);
const GROUP = 'Refactor UI';
const PICKED = ['Usuwanie napisów z interfejsu', 'Casual Polish Greeting Chat'];

const wait = (ms: number) => new Promise((done) => setTimeout(done, ms));
const button = (label: string) => document.querySelector<HTMLButtonElement>(`button[aria-label="${label}"]`);

export function SessionsLiveScene({ state, ready }: { state: string; ready: () => void }) {
  const once = useRef(false);
  useEffect(() => {
    if (once.current) return;
    once.current = true;
    void (async () => {
      // Mount after React's commit: the harness renders its own root.
      await wait(0);
      const view = renderSessionsScreen({
        machines: [{ label: 'mac', sessions: ROWS, groups: GROUPS, projects: [projectTally({ root: ROOT, project_id: 'p-vis', name: 'vis', session_count: ROWS.length, live_count: 0, awaiting_count: 0, last_activity_ms: Date.now() })] }],
      });
      // The harness mounts in its own div after the look root, so pin it over the viewport.
      Object.assign(view.container.style, { position: 'fixed', inset: '0', zIndex: '1' });
      const actions = `Actions for ${GROUP}`;
      for (let i = 0; i < 100 && !button(actions); i++) await wait(50);
      for (const band of document.querySelectorAll<HTMLButtonElement>('button[aria-expanded="false"][aria-label^="Expand"]')) band.click();
      await wait(400);
      if (state === 'shift') {
        // A plain click anchors the range; Shift on another row in the same group selects it.
        const row = (title: string) => [...document.querySelectorAll<HTMLButtonElement>('button[aria-pressed]')]
          .find((surface) => surface.textContent?.includes(title));
        row('Companion bulk actions')?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await wait(100);
        row('Gateway IPv6 bind')?.dispatchEvent(new MouseEvent('click', { bubbles: true, shiftKey: true }));
        await wait(400);
        ready();
        return;
      }
      button(actions)?.click();
      await wait(300);
      if (state !== 'menu') {
        const select = [...document.querySelectorAll<HTMLButtonElement>('button[data-slot="dropdown-menu-item"]')]
          .find((item) => item.textContent?.trim() === 'Select sessions');
        select?.click();
        await wait(300);
        for (const title of PICKED) {
          button(`Select ${title}`)?.click();
          await wait(50);
        }
        if (state === 'actions') button(actions)?.click();
      }
      await wait(400);
      ready();
    })();
  }, [ready, state]);
  return null;
}
