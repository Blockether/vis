// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

// The list's fleet-wide pass over the rows, counted where it actually runs: once
// per machine in scope, every time the sessions list recomputes what it shows.
const counters = vi.hoisted(() => ({ passes: 0 }));
vi.mock('./lib/fleet', async (importOriginal) => {
  const actual = await importOriginal<typeof import('./lib/fleet')>();
  return {
    ...actual,
    projectGroups: (...args: Parameters<typeof actual.projectGroups>) => {
      counters.passes += 1;
      return actual.projectGroups(...args);
    },
  };
});

import { renderApp, sessionArrived } from './app-harness';
import { flushDraftMessages } from './lib/draft-messages';
import { listSession } from './screens/sessions-screen-harness';
import { skipWaits } from './test-clock';

let restore = () => {};
let initialUrl: string;
beforeEach(() => {
  initialUrl = window.location.href;
});
afterEach(() => {
  restore();
  restore = () => {};
  window.history.replaceState(null, '', initialUrl);
});

// A fleet the list has to do real work over: one machine, four projects, and a
// first session with no title of its own, so what a composer holds is the only
// thing that can name its row.
const fleet = () => [
  {
    label: 'laptop',
    sessions: Array.from({ length: 12 }, (_, index) =>
      listSession({
        id: `s${index}`,
        title: index === 0 ? '' : `Session ${index}`,
        root: `/Users/dev/project-${index % 4}`,
        // The first session has sent nothing, so its draft may name the header.
        ...(index === 0 ? { turn_count: 0 } : {}),
      }),
    ),
  },
];

const settle = (ms = 0) => new Promise((resolve) => setTimeout(resolve, ms));

const openFirstSession = async () => {
  const view = renderApp({ machines: fleet() });
  restore = view.restore;
  fireEvent.click(await screen.findByText('Untitled session'));
  const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
  await sessionArrived();
  // The stored draft message is read asynchronously and nothing is recorded
  // until it lands, so let it land before a keystroke is measured.
  await settle(50);
  return { view, composer };
};

const type = async (composer: HTMLTextAreaElement, text: string) => {
  for (let index = 1; index <= text.length; index += 1) {
    fireEvent.change(composer, { target: { value: text.slice(0, index) } });
    await settle();
  }
};

// Regression, reported from the phone ("writing in the input of the companion
// app hangs for half a second, many times, on iOS"): the sessions list stays
// MOUNTED behind an open transcript, and every keystroke in the composer wrote
// the draft message through the store that list subscribes to. Each write
// published a fresh snapshot object, so a character re-ran the fleet-wide pass
// over every machine and every session, and re-rendered every project group, for
// a screen the reader cannot see.
describe('typing in the composer', () => {
  it('names an untitled header from the first line as you type', async () => {
    const { view, composer } = await openFirstSession();
    const heading = screen.getByRole('heading', { name: 'Untitled session' });
    await type(composer, 'Hello');
    expect(heading.textContent).toBe('Hello');
    fireEvent.change(composer, { target: { value: 'New title\nMore' } });
    expect(heading.textContent).toBe('New title');
    fireEvent.change(composer, { target: { value: '' } });
    expect(heading.textContent).toBe('Untitled session');
    view.unmount();
  });

  // The iOS report includes fleet reads during typing. The first dirty character
  // and each persisted pause used to wake the hidden list despite paused polling.
  it('does not reload the hidden fleet when a draft first becomes dirty', async () => {
    const { view, composer } = await openFirstSession();
    const listReads = () =>
      view.requests.filter((request) => new URL(request).pathname === '/v1/sessions').length;
    const before = listReads();

    await type(composer, 'h');

    expect(listReads() - before).toBe(0);
    expect(composer.value).toBe('h');
    view.unmount();
  });

  it('persists typing pauses without recomputing the hidden fleet', async () => {
    const { view, composer } = await openFirstSession();
    await type(composer, 'h');
    const before = counters.passes;

    for (const text of ['hello', 'hello there', 'hello there again']) {
      await type(composer, text);
      await flushDraftMessages();
      await settle();
    }

    expect(counters.passes - before).toBe(0);
    expect(localStorage.getItem('vis.draftMessages')).toContain('hello there again');
    view.unmount();
  });

  it('does not reload the session on foreground window focus', async () => {
    skipWaits();
    const { view, composer } = await openFirstSession();
    await type(composer, 'keep these words');
    const reads = (section: string) => view.requests.filter((request) => {
      const url = new URL(request);
      if (section === 'transcript' && url.pathname === '/v1/sessions/s0/transcript') return true;
      return url.pathname === '/v1/sessions/s0' &&
        url.searchParams.get('include')?.split(',').includes(section);
    }).length;
    await waitFor(() => expect(reads('transcript')).toBeGreaterThan(0));
    const before = { transcript: reads('transcript'), slashes: reads('slashes') };
    expect(before.slashes).toBe(0);

    // These signals are spaced beyond wake coalescing, as in the phone diagnostics.
    // The app never left the foreground, so focus must not reload the transcript.
    for (let index = 0; index < 3; index += 1) {
      window.dispatchEvent(new Event('focus'));
      await settle(350);
    }

    expect(composer.value).toBe('keep these words');
    expect({ transcript: reads('transcript'), slashes: reads('slashes') }).toEqual(before);
    view.unmount();
  });

  it('hands the list the words on the way out', async () => {
    const { view, composer } = await openFirstSession();
    await type(composer, 'half a thought');

    fireEvent.click(screen.getByRole('button', { name: 'Back to sessions' }));

    // Leaving persists the message, and that is when the list is told: the row
    // of a session with no title of its own is named by what is waiting in it.
    expect(await screen.findByText('half a thought')).toBeVisible();
    // ONE mark, in the column that already says LIVE or IDLE: a session holding
    // words you never sent is not idle, and it never wore two labels for it.
    const status = screen.getByText('DIRTY');
    expect(status).toBeVisible();
    expect(screen.queryByText('dirty')).not.toBeInTheDocument();
    view.unmount();
  });
});
