// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

// The system back crosses the Capacitor bridge, so the plugin is the seam: this is where
// the button is pressed, and what it reaches is the shell's own handler.
const native = vi.hoisted(() => ({
  back: null as (() => void) | null,
  exits: 0,
}));
vi.mock('@capacitor/app', () => ({
  App: {
    addListener: vi.fn(async (event: string, handler: () => void) => {
      if (event === 'backButton') native.back = handler;
      return { remove: vi.fn() };
    }),
    getLaunchUrl: vi.fn(async () => ({ url: '' })),
    exitApp: vi.fn(async () => {
      native.exits += 1;
    }),
  },
}));

import { renderApp } from './app-harness';
import { Dialog } from '@/components/Dialog/Dialog';
import { listSession } from '@/scenes/Sessions/sessions-screen-harness';
import { sessionAgent } from './test-wire';

let restore = () => {};
afterEach(() => {
  restore();
  restore = () => {};
  native.back = null;
  native.exits = 0;
  vi.clearAllMocks();
});

const fleet = () => [
  {
    label: 'laptop',
    sessions: [
      listSession({
        id: 'one',
        title: 'Alpha one',
        root: '/Users/dev/alpha',
        modified_at: Date.parse('2024-05-01T11:00:00Z'),
      }),
    ],
  },
];

/** Open the one session in the fixture, and wait until its transcript is on screen. */
async function openSession() {
  window.location.hash = '';
  const view = renderApp({ machines: fleet() });
  restore = view.restore;
  await screen.findByText('Alpha one');
  fireEvent.click(screen.getByText('Alpha one'));
  await screen.findByLabelText('Message Vis');
  return view;
}

// Reported: inside an opened LIVE run on Android, back left the SESSION and took the run
// with it. The shell's handler knew the settings sheet, the open session and the tabs, and
// nothing at all about what was standing over them.
describe("the phone's back button", () => {
  it('takes down the dialog standing over the session, and keeps the session', async () => {
    const view = await openSession();
    const onDismiss = vi.fn();
    const dialog = render(
      <Dialog onOpenChange={onDismiss} within="session">
        <p>an opened run</p>
      </Dialog>,
    );

    act(() => native.back?.());

    expect(onDismiss).toHaveBeenCalledTimes(1);
    expect(screen.getByLabelText('Message Vis')).toBeVisible();
    expect(native.exits).toBe(0);
    dialog.unmount();
    view.unmount();
  });

  it('leaves the session when nothing stands over it', async () => {
    const view = await openSession();

    act(() => native.back?.());

    await waitFor(() => expect(screen.queryByLabelText('Message Vis')).toBeNull());
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    expect(native.exits).toBe(0);
    view.unmount();
  });

  // Reported: back in a subagent session went to the list, not to the leader that started it.
  it('takes a subagent session back to its parent, and the parent back to the list', async () => {
    const lead = listSession({ id: 'lead', title: 'Leader session' });
    const child = listSession({
      id: 'child',
      title: 'Child task',
      agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }),
    });
    window.location.hash = '#/s/child';
    const view = renderApp({
      machines: [
        {
          sessions: [lead],
          routes: {
            session: ({ params }) => ({ ...(params.sid === 'lead' ? lead : child), queued_turns: [] }),
          },
        },
      ],
    });
    restore = view.restore;
    await screen.findByRole('heading', { name: 'Child task' });

    act(() => native.back?.());

    await screen.findByLabelText('Message Vis');
    expect(window.location.hash).toMatch(/^#\/s\/lead/);

    act(() => native.back?.());

    await waitFor(() => expect(screen.queryByLabelText('Message Vis')).toBeNull());
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    expect(native.exits).toBe(0);
    view.unmount();
  });

  // Reported: during the back swipe of a subagent, the phone showed white under it, and
  // the leader came up only after the stroke.
  it('keeps the parent session mounted under its subagent, and brings up the same pane', async () => {
    const lead = listSession({ id: 'lead', title: 'Leader session' });
    const child = listSession({
      id: 'child',
      title: 'Child task',
      agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }),
    });
    window.location.hash = '#/s/child';
    const view = renderApp({
      machines: [
        {
          sessions: [lead],
          routes: {
            session: ({ params }) => ({ ...(params.sid === 'lead' ? lead : child), queued_turns: [] }),
          },
        },
      ],
    });
    restore = view.restore;
    const under = await waitFor(() => {
      // A closed fold is inert too, so find the pane by what it holds.
      // The hidden session list is inert as well.
      const pane = [...document.querySelectorAll<HTMLElement>('[inert]')].find((el) =>
        el.textContent?.includes('Leader session') && !el.querySelector('section[aria-label="Sessions"]'),
      );
      expect(pane?.textContent).toContain('Leader session');
      return pane!;
    });

    act(() => native.back?.());

    await waitFor(() => expect(window.location.hash).toMatch(/^#\/s\/lead/));
    await waitFor(() => expect(under.hasAttribute('inert')).toBe(false));
    expect(under.isConnected).toBe(true);
    view.unmount();
  });

  // Reported: the leader came back at another place after its first subagent was opened.
  it('keeps the leader pane when it opens a subagent for the first time', async () => {
    const lead = listSession({ id: 'lead', title: 'Leader session' });
    const child = listSession({
      id: 'child',
      title: 'Child task',
      agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }),
    });
    const agent = {
      session_id: 'child', parent_id: 'lead', leader_id: 'lead', team_id: 'turn-1', task: 'Check',
      title: 'Child task', role: 'verify', status: 'completed', iterations_used: 2,
      created_at: Date.now(),
    };
    window.location.hash = '#/s/lead';
    const view = renderApp({
      machines: [
        {
          sessions: [lead],
          routes: {
            session: ({ params }) => params.sid === 'child' ? { ...child, queued_turns: [] } : {
              ...lead, queued_turns: [], transcript: {
                turns: [{ turn_id: 'turn-1', request: 'Go', status: 'done', content: [{ id: 'answer', type: 'prose', markdown: 'Done.' }], steps: [], revisions: [], agents: [agent] }],
                offset: 0, total: 1, has_more: false,
              },
            },
          },
        },
      ],
    });
    restore = view.restore;
    const team = within(await screen.findByRole('region', { name: 'Subagents' }));
    const fold = team.getByRole('button', { name: /^Team/, expanded: false });
    const leaderPane = fold.closest<HTMLElement>('.inset-0.bg-ink')!;
    fireEvent.click(fold);
    const row = within(team.getByRole('listitem'));
    expect(row.getByRole('img', { name: 'verify' })).toBeVisible();
    expect(row.getByText('Child task')).toBeVisible();
    fireEvent.click(row.getByRole('button', { name: 'Open session for A1' }));

    await waitFor(() => expect(window.location.hash).toMatch(/^#\/s\/child/));
    await screen.findByRole('heading', { name: 'Child task' });
    expect(leaderPane.isConnected).toBe(true);
    expect(leaderPane.hasAttribute('inert')).toBe(true);
    fireEvent.click(screen.getByRole('button', { name: 'Previous session' }));
    await waitFor(() => expect(window.location.hash).toMatch(/^#\/s\/lead/));
    expect(screen.getByRole('button', { name: 'Previous session' })).toBeDisabled();
    fireEvent.click(screen.getByRole('button', { name: 'Next session' }));
    await waitFor(() => expect(window.location.hash).toMatch(/^#\/s\/child/));
    view.unmount();
  });
});
