// @vitest-environment jsdom
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { STORY_GATEWAYS, STORY_SESSION_ROW } from '../dev/story-data';
import { EMPTY_DRAFT_MESSAGE } from '../lib/draft-messages';
import { SessionRow } from './SessionList';

const conn = STORY_GATEWAYS[0];

function pointing(kind: 'fine' | 'coarse') {
  vi.stubGlobal('matchMedia', (query: string) => ({
    matches: query.includes('pointer: fine') ? kind === 'fine' : false,
    media: query,
    onchange: null,
    addListener: () => undefined,
    removeListener: () => undefined,
    addEventListener: () => undefined,
    removeEventListener: () => undefined,
    dispatchEvent: () => false,
  }));
}

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

function deferred() {
  let resolve!: () => void;
  let reject!: (cause: Error) => void;
  const promise = new Promise<void>((accept, refuse) => {
    resolve = accept;
    reject = refuse;
  });
  return { promise, resolve, reject };
}

function row(rename = vi.fn(async () => {})) {
  const commands = {
    open: vi.fn(),
    rename,
    requestDelete: vi.fn(),
    toggleStar: vi.fn(),
  };
  render(
    <SessionRow
      session={STORY_SESSION_ROW}
      group={null}
      draft={EMPTY_DRAFT_MESSAGE}
      conn={conn}
      needle=""
      commands={commands}
      deletion={null}
    />,
  );
  return commands;
}

it.each([
  ['[IMAGE #1] [IMAGE #2] [IMAGE #3]', '', 'Untitled session'],
  ['[IMAGE #1] XD to nie wygląda dobrze', '', 'XD to nie wygląda dobrze'],
  ['', '/plan [Pasted #2: 3 lines, 95 B] popraw tekst', 'popraw tekst'],
])('filters session titles and drafts: %s %s', (title, text, expected) => {
  pointing('fine');
  render(
    <SessionRow
      session={{ ...STORY_SESSION_ROW, title }}
      group={null}
      draft={{ ...EMPTY_DRAFT_MESSAGE, text }}
      conn={conn}
      needle=""
      commands={{ open: vi.fn(), rename: vi.fn(), requestDelete: vi.fn(), toggleStar: vi.fn() }}
      deletion={null}
    />,
  );
  expect(screen.getByText(expected)).toBeTruthy();
});

function startRename() {
  const actions = screen.getByRole('group', {
    name: `${STORY_SESSION_ROW.title} actions`,
  });
  return userEvent.click(within(actions).getByRole('button', { name: 'Rename' }));
}

describe('session row inline rename', () => {
  // Regression, user report: entering rename replaced the session row with a field,
  // so metadata, status, and disclosure disappeared instead of only the title changing.
  it('edits only the title and saves the trimmed name', async () => {
    pointing('fine');
    const request = deferred();
    const rename = vi.fn(() => request.promise);
    row(rename);

    await startRename();

    expect(screen.queryByRole('dialog')).toBeNull();
    const field = screen.getByRole('textbox', {
      name: `Rename ${STORY_SESSION_ROW.title}`,
    });
    expect(field).toHaveValue(STORY_SESSION_ROW.title);
    expect(field).toHaveFocus();
    expect((field as HTMLInputElement).selectionStart).toBe(0);
    expect((field as HTMLInputElement).selectionEnd).toBe((field as HTMLInputElement).value.length);
    expect((field as HTMLInputElement).selectionDirection).toBe('backward');
    expect(document.querySelector(`[data-session-id="${STORY_SESSION_ROW.id}"]`)).toBeInTheDocument();
    // One line: the row carries no hash and no turn count.
    expect(screen.queryByText(`${STORY_SESSION_ROW.turn_count} turns`)).toBeNull();
    expect(screen.getByText('HITL')).toBeVisible();
    expect(
      screen.getByRole('button', {
        name: `Show details for ${STORY_SESSION_ROW.title}`,
      }),
    ).toBeVisible();
    // Regression, user report: the row's `⋯` menu disappeared while the title was edited.
    expect(
      screen.getByRole('button', { name: `Actions for ${STORY_SESSION_ROW.title}` }),
    ).toBeInTheDocument();

    const user = userEvent.setup();
    await user.clear(field);
    await user.type(field, '  Release notes  {Enter}');

    expect(rename).toHaveBeenCalledWith(STORY_SESSION_ROW, conn, 'Release notes');
    expect(screen.getByText('Saving')).toBeVisible();
    expect(screen.queryByRole('textbox')).toBeNull();
    expect(screen.getByText('Release notes')).toBeVisible();
    request.resolve();
    await waitFor(() => expect(screen.queryByText('Saving')).toBeNull());
    await waitFor(() => expect(screen.queryByRole('textbox')).toBeNull());
  });

  it('cancels with Escape and keeps a refused name in the row', async () => {
    const rename = vi.fn(async () => {
      throw new Error('Name already exists');
    });
    row(rename);
    const user = userEvent.setup();

    await startRename();
    let field = screen.getByRole('textbox');
    await user.clear(field);
    await user.type(field, 'Discard me{Escape}');
    expect(screen.queryByRole('textbox')).toBeNull();
    expect(rename).not.toHaveBeenCalled();

    await startRename();
    field = screen.getByRole('textbox');
    await user.clear(field);
    await user.type(field, 'Existing{Enter}');
    expect(await screen.findByRole('status')).toHaveTextContent('Name already exists');
    expect(screen.getByRole('textbox')).toHaveValue('Existing');
  });

});
