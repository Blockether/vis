// @vitest-environment jsdom
import userEvent from '@testing-library/user-event';
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { ActivityProjection, ActivityRow } from '../lib/activity';
import { OpenPathContext } from '../lib/open-path';
import { ActivityPanel } from './ActivityPanel';

afterEach(cleanup);

const TARGET = '~/vis/AGENTS.md';

function patchRow(): ActivityRow {
  return {
    id: 'patch-1',
    sequence: 1,
    operation: 'patch',
    presenter: 'patch',
    signal: 'mutation',
    state: 'succeeded',
    summary: TARGET,
    argument_key: '1'.repeat(64),
    duration_ms: 1,
    resources: [{ type: 'file', id: TARGET }],
    presentation: { headline: 'Patched', summary: TARGET, content: [] },
    evidence: [
      {
        kind: 'diff',
        text: TARGET,
        additions: 1,
        deletions: 1,
        modifications: 1,
        is_truncated: false,
        is_redacted: false,
        lines: [
          { kind: 'hunk', text: '@@ -1 +1 @@' },
          { kind: 'deletion', text: 'before-1' },
          { kind: 'addition', text: 'after-1' },
        ],
      },
    ],
  };
}

function projection(): ActivityProjection {
  return {
    state: 'succeeded',
    rows: [patchRow()],
    counts: { succeeded: 1, running: 0, failed: 0, cancelled: 0 },
  };
}

function paths(): HTMLElement[] {
  return [...document.querySelectorAll<HTMLElement>('[data-path]')];
}

it.each([
  [TARGET, ' · lines 12–13'],
  [TARGET, ' · lines 12–13, 18–20'],
  [TARGET, ''],
  ['~/vis/notes · lines 12–13', ''],
  ['~/vis/notes · lines 12–13', ' · lines 18–20'],
])(
  'opens the read target %s without its annotation %s',
  async (target, note) => {
    const openPath = vi.fn();
    const activity = projection();
    activity.rows = [
      {
        ...patchRow(),
        operation: 'cat',
        presenter: 'generic',
        signal: 'observation',
        summary: target,
        resources: [],
        evidence: [],
        presentation: { headline: 'Read', summary: target + note, content: [] },
      },
    ];
    render(
      <OpenPathContext.Provider value={openPath}>
        <ActivityPanel activity={activity} />
      </OpenPathContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    const group = screen.queryByRole('button', { name: /Read ×/ });
    if (group) fireEvent.click(group);
    const path = paths()[0];
    expect(path).toHaveAttribute('data-path', target);
    const button = path.querySelector('button')!;
    expect(button).toHaveAccessibleName(`Open ${target}`);
    expect(path).toHaveAttribute('title', target);
    expect(path).toHaveTextContent(target);
    if (note) {
      const annotation = screen.getByText(note.trim());
      expect(annotation).toBeVisible();
      expect(annotation.closest('[data-path]')).toBeNull();
      fireEvent.click(annotation);
      expect(openPath).not.toHaveBeenCalled();
    }
    fireEvent.click(path);
    button.focus();
    await userEvent.keyboard('{Enter} ');
    expect(openPath.mock.calls).toEqual([[target], [target], [target]]);
    expect(document.querySelector('[data-activity-content]')).toBeNull();
  },
);

// BLO-172: a listing printed file names nobody could press. Each listed file
// now carries the path that opens it; a directory keeps plain words.
const LISTED = '/w/src/core.rs';

function listingProjection(): ActivityProjection {
  return {
    state: 'succeeded',
    rows: [
      {
        id: 'ls-1',
        sequence: 1,
        operation: 'ls',
        presenter: 'observation',
        signal: 'observation',
        state: 'succeeded',
        summary: '/w/src · 1 directory · 1 file',
        argument_key: '2'.repeat(64),
        duration_ms: 1,
        resources: [],
        presentation: {
          headline: 'Listed directory',
          summary: '/w/src · 1 directory · 1 file',
          content: [
            {
              type: 'table',
              columns: ['Name', 'Kind'],
              rows: [
                ['core.rs', 'File'],
                ['util/', 'Directory'],
              ],
              paths: [LISTED, ''],
            },
          ],
        },
        evidence: [],
      },
    ],
    counts: { succeeded: 1, running: 0, failed: 0, cancelled: 0 },
  };
}

it('opens the file a listed row names, and leaves a directory plain', () => {
  const openPath = vi.fn();
  render(
    <OpenPathContext.Provider value={openPath}>
      <ActivityPanel activity={listingProjection()} />
    </OpenPathContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  const group = screen.queryByRole('button', { name: /List ×/ });
  if (group) fireEvent.click(group);
  fireEvent.click(screen.getByRole('button', { name: /Listed directory/ }));

  const cell = screen.getByText('core.rs');
  expect(cell.closest('[data-path]')).toHaveAttribute('data-path', LISTED);
  fireEvent.click(cell);
  expect(openPath).toHaveBeenCalledWith(LISTED);
  expect(screen.getByText('util/').closest('[data-path]')).toBeNull();
});
