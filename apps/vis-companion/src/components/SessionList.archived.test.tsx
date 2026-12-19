// @vitest-environment jsdom
import { render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';

import { STORY_GATEWAYS, STORY_SESSION_ROW } from '../dev/story-data';
import { EMPTY_DRAFT_MESSAGE } from '../lib/draft-messages';
import { GatewayError } from '../lib/gateway';
import type { GatewayConn, Session } from '../lib/types';
import { SessionRow, type SessionRowCommands } from './SessionList';

// A conversation that has stopped. The archive is for sessions nobody is waiting on, so
// every row that is put away here starts from this, not from the story's running turn.
const idle = {
  status: 'idle',
  live: false,
  current_turn_id: null,
  is_awaiting_input: false,
  was_interrupted: false,
  is_unread: false,
  unread_answers: 0,
} satisfies Partial<Session>;

// Putting a session away is a decision about the conversation, and the GATEWAY holds it,
// so every row that paints that session — the list, a project's reveal, a search result —
// reads the same stamp. The status cell is the one place a row says what it is, and for
// an archived session that is what it says.
describe('an archived session row', () => {
  const row = (session: Partial<Session>) =>
    render(
      <SessionRow
        session={{ ...STORY_SESSION_ROW, ...session }}
        group={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={{
          open: vi.fn(),
          rename: vi.fn(async () => {}),
          requestDelete: vi.fn(),
          toggleStar: vi.fn(),
        }}
        deletion={null}
      />,
    ).container;

  const statusCell = (session: Partial<Session>) =>
    row(session).querySelector('[data-session-status]')!;

  it('outranks whatever the row was doing when it was filed', () => {
    // A row left open on another screen still carries the flags of the turn it was
    // watching. The archive is the newer fact about that session, and the gateway
    // refuses work on it either way, so the mark cannot keep saying it is waiting.
    expect(statusCell({ archived_at: 1717 }).textContent).toContain('ARCHIVED');
    expect(screen.queryByText('HITL')).not.toBeInTheDocument();
    expect(screen.queryByTitle('Input needed')).not.toBeInTheDocument();
  });
});

// THE VERB THAT MOVES A SESSION ACROSS THE ARCHIVE is the row's own, in the same drawer as
// Rename and Delete, and it reads whichever way it is pointing. The gateway holds the stamp,
// so the row asks and takes the answer back; the one thing it settles by itself is a session
// still working, which it refuses in the words the gateway refuses it with.
describe('the archive verb on a session row', () => {
  const STILL_WORKING = 'This session is still active. Archive it once its turn is done.';

  const drawer = (session: Partial<Session>, archive?: SessionRowCommands['archive']) => {
    const commands: SessionRowCommands = {
      open: vi.fn(),
      rename: vi.fn(async () => {}),
      requestDelete: vi.fn(),
      toggleStar: vi.fn(),
      archive,
    };
    const view = render(
      <SessionRow
        session={{ ...STORY_SESSION_ROW, ...session }}
        group={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={commands}
        deletion={null}
      />,
    );
    const update = (next: Partial<Session>) =>
      view.rerender(
        <SessionRow
          session={{ ...STORY_SESSION_ROW, ...next }}
          group={null}
          draft={EMPTY_DRAFT_MESSAGE}
          conn={STORY_GATEWAYS[0]}
          needle=""
          commands={commands}
          deletion={null}
        />,
      );
    return Object.assign(commands, { update });
  };

  const verbs = () =>
    within(screen.getByRole('group', { name: `${STORY_SESSION_ROW.title} actions` }));

  it('puts the session away once, on the machine the row belongs to', async () => {
    const archive = vi.fn(async (session: Session, _conn: GatewayConn, _away: boolean) => ({
      ...session,
      archived_at: 1717,
    }));
    drawer(idle, archive);
    await userEvent.click(verbs().getByRole('button', { name: 'Archive' }));
    await waitFor(() => expect(archive).toHaveBeenCalledTimes(1));
    expect(archive.mock.calls[0][1]).toBe(STORY_GATEWAYS[0]);
    expect(archive.mock.calls[0][2]).toBe(true);
  });

  it('reads Unarchive on a row the gateway has already stamped', async () => {
    const archive = vi.fn(async (session: Session, _conn: GatewayConn, _away: boolean) => ({
      ...session,
      archived_at: null,
    }));
    drawer({ ...idle, archived_at: 1717 }, archive);
    expect(verbs().queryByRole('button', { name: 'Archive' })).not.toBeInTheDocument();
    await userEvent.click(verbs().getByRole('button', { name: 'Unarchive' }));
    await waitFor(() => expect(archive).toHaveBeenCalledTimes(1));
    expect(archive.mock.calls[0][2]).toBe(false);
  });

  it('keeps a session that is still working, and sends nothing', async () => {
    // The story row is live and parked on a human: archiving it would bury the very turn
    // that is waiting for an answer.
    const archive = vi.fn(async (session: Session) => session);
    drawer({}, archive);
    await userEvent.click(verbs().getByRole('button', { name: 'Archive' }));
    expect(await screen.findByText(STILL_WORKING)).toBeInTheDocument();
    expect(archive).not.toHaveBeenCalled();
  });

  it('reads a gateway that refuses a turn started meanwhile the same way', async () => {
    const archive = vi.fn(async () => {
      throw new GatewayError(409, 'session is still working', {
        error: {
          type: 'session-busy',
          message: 'this session is still working',
          session_id: STORY_SESSION_ROW.id,
        },
      });
    });
    drawer(idle, archive);
    await userEvent.click(verbs().getByRole('button', { name: 'Archive' }));
    expect(await screen.findByText(STILL_WORKING)).toBeInTheDocument();
  });

  it('clears the refusal by itself once the turn is done', async () => {
    const commands = drawer({}, vi.fn(async (session: Session) => session));
    await userEvent.click(verbs().getByRole('button', { name: 'Archive' }));
    expect(await screen.findByText(STILL_WORKING)).toBeInTheDocument();
    commands.update(idle);
    await waitFor(() => expect(screen.queryByText(STILL_WORKING)).not.toBeInTheDocument());
  });

  it('offers nothing to a row standing only because its group was put away', () => {
    // The session itself was never archived; the band around it was. There is nothing of
    // its own to take back, so the drawer carries no archive verb at all.
    drawer(idle);
    expect(verbs().queryByRole('button', { name: 'Archive' })).not.toBeInTheDocument();
    expect(verbs().queryByRole('button', { name: 'Unarchive' })).not.toBeInTheDocument();
  });
});

// Regression, user report: the status words had different widths, so the dots, stars and
// ages of the list sat at a different x in every row. The status is now a dot in one slot
// before the title; the word stays for screen readers and the tooltip.
describe('the status dot of a session row', () => {
  const cell = (session: Partial<Session>) =>
    render(
      <SessionRow
        session={{ ...STORY_SESSION_ROW, ...idle, favorite_rank: null, ...session }}
        group={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={{ open: vi.fn(), rename: vi.fn(async () => {}), requestDelete: vi.fn(), toggleStar: vi.fn() }}
        deletion={null}
      />,
    ).container.querySelector<HTMLElement>('[data-session-status]')!;

  it('keeps the same slot before the title whether a row has a status or not', () => {
    const quiet = cell({});
    const fresh = cell({ is_unread: true, unread_answers: 1 });
    // Only the ink differs; the size and place of the slot do not.
    const layout = (element: HTMLElement) => element.className.split(' ').filter((name) => !name.startsWith('text-')).join(' ');
    expect(layout(quiet)).toBe(layout(fresh));
    // IDLE has a dot too, hollow; only a status that is news fills it.
    expect(quiet.querySelector('[data-session-status-dot]')).toHaveClass('border');
    expect(fresh.querySelector('[data-session-status-dot]')).toHaveClass('bg-current');
    expect(quiet.textContent).toBe('');
    // The slot sits before the title, so no label width can move what follows.
    expect(fresh.nextElementSibling?.textContent).toBe(STORY_SESSION_ROW.title);
  });

  it('names its state for screen readers and in the tooltip, not on screen', () => {
    const fresh = cell({ is_unread: true, unread_answers: 1 });
    expect(fresh.title).toBe('NEW');
    expect(within(fresh).getByText('NEW')).toHaveClass('sr-only');
  });

  it('gives each state its own colour', () => {
    const tones = [
      cell({ is_unread: true, unread_answers: 1 }),
      cell({ live: true, status: 'running', current_turn_id: 't-1' }),
      cell({ live: true, status: 'running', current_turn_id: 't-1', is_awaiting_input: true }),
      cell({}),
      cell({ was_interrupted: true, is_unread: true, unread_answers: 1 }),
      cell({ archived_at: 1717 }),
    ].map((element) => element.className.split(' ').find((name) => name.startsWith('text-')));
    expect(new Set(tones).size).toBe(tones.length);
  });
});

// Regression, user report: the star, the age, the chevron and the menu stood 12-20px,
// 20px and 28px apart, because the age sat right-aligned in a fixed column. jsdom has no layout, so this pins the classes the even gaps
// come from; `npm run look -- SessionStatus` shows them.
describe('the right edge of a session row', () => {
  it('spaces star, age and chevron at the menu pitch', () => {
    const { container } = render(
      <SessionRow
        session={{ ...STORY_SESSION_ROW, ...idle }}
        group={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={{ open: vi.fn(), rename: vi.fn(async () => {}), requestDelete: vi.fn(), toggleStar: vi.fn() }}
        deletion={null}
      />,
    );
    const age = container.querySelector<HTMLElement>('.figures-table[title]')!;
    expect(age.className).not.toMatch(/\bw-\[/);
    expect(age.parentElement).toHaveClass('gap-x-(--layout-fixed-27)');
    expect(container.querySelector('[data-session-id]')).toHaveClass('pr-(--layout-wide)', 'mouse:pr-(--layout-lg)');
  });
});
