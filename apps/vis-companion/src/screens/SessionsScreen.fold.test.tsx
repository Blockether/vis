// @vitest-environment jsdom
import { act, fireEvent, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { forgetListScroll, parkedListScroll, rememberListScroll } from '../lib/list-scroll';
import { revealSpace } from '../lib/space-changes';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { projectTally, sessionGroup } from '../test-wire';

// One machine, two projects: `alpha` moved last, so the list's own order puts it on
// top; `beta` is the history under it.
const at = (day: number) => new Date(`2024-05-0${day}T10:00:00Z`).toISOString();

const rows = [
  ...Array.from({ length: 3 }, (_, index) =>
    listSession({
      id: `a${index}`,
      title: `alpha ${index}`,
      root: '/Users/dev/alpha',
      modified_at: Date.parse(at(4 - index)),
    }),
  ),
  ...Array.from({ length: 2 }, (_, index) =>
    listSession({
      id: `b${index}`,
      title: `beta ${index}`,
      root: '/Users/dev/beta',
      modified_at: Date.parse(at(2 - index)),
    }),
  ),
];

afterEach(() => {
  globalThis.localStorage?.clear();
});

// Regression, user report: a project folded on the sessions list came back OPEN
// after a session was read and left, and every project was open to begin with — so
// a machine with several checkouts painted all of their history at once.
describe('folding a project', () => {
  it('opens the top project and no other', async () => {
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(view.getByText('alpha 0')).toBeVisible());
      // The one project that opens by itself is the one the order put on top.
      // A machine without a Space still offers to create one.
      expect(within(view.getByRole('region', { name: 'Spaces' })).getAllByRole('button')).toHaveLength(2);
      const project = view.getByLabelText('Collapse alpha');
      expect(project).toBeVisible();
      expect(project.closest('header')).toHaveClass('project-row-height');
      expect(project.closest('header')?.querySelector('[title="alpha"]')).toHaveClass('type-navigation-detail');
      expect(view.getByLabelText('Expand beta')).toBeVisible();
      expect(view.queryAllByText(/beta \d/)).toHaveLength(0);
    } finally {
      view.restore();
    }
  });

  it('remembers a fold across a relaunch of the screen', async () => {
    const first = renderSessionsScreen({ machines: [{ sessions: rows }] });
    let conns;
    try {
      await waitFor(() => expect(first.getByText('alpha 0')).toBeVisible());
      conns = first.conns;
      // The reader disagrees with both defaults: the top project is one they are done
      // with, the one under it is the one they are in.
      fireEvent.click(first.getByLabelText('Collapse alpha'));
      fireEvent.click(first.getByLabelText('Expand beta'));
      expect(first.queryAllByText(/alpha \d/)).toHaveLength(0);
      expect(first.queryAllByText(/beta \d/)).toHaveLength(2);
      first.unmount();
    } finally {
      first.restore();
    }

    // The app comes back: the same machine, a screen built from nothing.
    const again = renderSessionsScreen({ machines: [{ sessions: rows }], at: conns });
    try {
      await waitFor(() => expect(again.getByText('beta 0')).toBeVisible());
      expect(again.getByLabelText('Expand alpha')).toBeVisible();
      expect(again.getByLabelText('Collapse beta')).toBeVisible();
      expect(again.queryAllByText(/alpha \d/)).toHaveLength(0);
    } finally {
      again.restore();
    }
  });

  // Reported (paraphrased: projects like Codex, with the list's options by Projects):
  // the Projects header folds and opens every project at once, and the fold is kept.
  it('folds and opens every project from the Projects header', async () => {
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(view.getByText('alpha 0')).toBeVisible());
      fireEvent.click(view.getByRole('button', { name: 'Project list options' }));
      fireEvent.click(await view.findByText('Expand all projects'));
      await waitFor(() => expect(view.getByLabelText('Collapse beta')).toBeVisible());
      expect(view.getByLabelText('Collapse alpha')).toBeVisible();
      fireEvent.click(view.getByRole('button', { name: 'Project list options' }));
      fireEvent.click(await view.findByText('Collapse all projects'));
      await waitFor(() => expect(view.getByLabelText('Expand alpha')).toBeVisible());
      expect(view.getByLabelText('Expand beta')).toBeVisible();
      expect(view.queryAllByText(/(alpha|beta) \d/)).toHaveLength(0);
    } finally {
      view.restore();
    }
  });

  it('shows what a query matched, fold or no fold', async () => {
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(view.getByText('alpha 0')).toBeVisible());
      expect(view.queryAllByText(/beta \d/)).toHaveLength(0);
      // A filter is a fleet-wide question. Answering it with a folded project would
      // be the screen saying it found nothing while holding the row.
      view.setQuery('beta 1');
      // The title's marks split its text, so the row is found by its whole title.
      await waitFor(() =>
        expect(view.getByText((_, node) => node?.getAttribute('data-slot') === 'result-title' && node.textContent === 'beta 1')).toBeVisible(),
      );
    } finally {
      view.restore();
    }
  });

  // Regression, user report, Vis session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25:
  // a persisted empty project needs a meaningful disclosure: its Sessions and Groups
  // sets expose creation and archived items even when there are no session rows.
  it('discloses an empty project so its sets remain accessible', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [],
          projects: [
            projectTally({
              root: '/Users/dev/vis',
              project_id: 'p-vis',
              name: 'vis',
              session_count: 0,
              live_count: 0,
              awaiting_count: 0,
              last_activity_ms: 0,
            }),
          ],
        },
      ],
    });
    try {
      await waitFor(() => expect(view.getByLabelText('Collapse vis')).toBeVisible());
      expect(view.getByLabelText('Collapse vis')).toBeEnabled();
      expect(
        view.getByRole('group', { name: 'Sessions outside Spaces' }),
      ).toBeVisible();
      fireEvent.click(view.getByLabelText('Collapse vis'));
      expect(
        view.queryByRole('group', { name: 'Sessions outside Spaces' }),
      ).toBeNull();
      fireEvent.click(view.getByLabelText('Expand vis'));
      expect(
        view.getByRole('group', { name: 'Sessions outside Spaces' }),
      ).toBeVisible();
    } finally {
      view.restore();
    }
  });
});

it('keeps a colored Space above Projects when its project is folded', async () => {
  const opened: string[] = [];
  const view = renderSessionsScreen({
    onOpen: (_, id) => { opened.push(id); },
    machines: [{
      sessions: [{ ...rows[0]!, group_ids: ['brief'] }],
      groups: [sessionGroup({ id: 'brief', name: 'Brief', color: 'blue', session_count: 1 })],
    }],
  });
  try {
    const space = await view.findByLabelText('Space Brief');
    const spaces = await view.findByRole('region', { name: 'Spaces' });
    const project = view.getByLabelText('Collapse alpha');
    expect(spaces.contains(space)).toBe(true);
    expect(spaces.compareDocumentPosition(project) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(spaces.querySelector('.bg-group-blue')).toBeVisible();
    fireEvent.click(project);
    expect(space).toHaveAttribute('aria-expanded', 'true');
    fireEvent.click(view.getByText('alpha 0'));
    expect(opened).toEqual(['a0']);
    await waitFor(() => expect(view.getByText('alpha 0')).toBeVisible());
    expect(view.getByLabelText('Expand alpha')).toBeVisible();
    fireEvent.click(view.getByLabelText('Collapse Spaces'));
    expect(view.getByText('Brief')).not.toBeVisible();
    fireEvent.click(view.getByLabelText('Expand Spaces'));
    expect(view.getByText('alpha 0')).toBeVisible();
  } finally {
    view.restore();
  }
});

it('opens folded Spaces and scrolls to the Space a session asks for', async () => {
  const view = renderSessionsScreen({
    machines: [{
      sessions: [{ ...rows[0]!, group_ids: ['brief'] }],
      groups: [sessionGroup({ id: 'brief', name: 'Brief', color: 'blue', session_count: 1 })],
    }],
  });
  const scroll = vi.spyOn(Element.prototype, 'scrollIntoView');
  try {
    const space = await view.findByLabelText('Space Brief');
    fireEvent.click(space);
    expect(space).toHaveAttribute('aria-expanded', 'false');
    fireEvent.click(view.getByLabelText('Collapse Spaces'));
    act(() => revealSpace('brief'));
    expect(space).toHaveAttribute('aria-expanded', 'true');
    expect(view.getByLabelText('Collapse Spaces')).toHaveAttribute('aria-expanded', 'true');
    await waitFor(() => expect(scroll).toHaveBeenCalled());
    expect((scroll.mock.contexts[0] as Element).contains(space)).toBe(true);
    // A phone parks the list behind the session: scroll only once it is back, over its old mark.
    scroll.mockClear();
    rememberListScroll({ top: 400, anchor: null });
    view.setVisible(false);
    let isFound = false;
    act(() => { isFound = revealSpace('brief'); });
    expect(isFound).toBe(true);
    expect(scroll).not.toHaveBeenCalled();
    view.setVisible(true);
    await waitFor(() => expect(scroll).toHaveBeenCalledOnce());
    expect(parkedListScroll()).toBeNull();
    // A Space the list does not hold changes nothing.
    act(() => { isFound = revealSpace('elsewhere'); });
    expect(isFound).toBe(false);
    expect(scroll).toHaveBeenCalledOnce();
  } finally {
    forgetListScroll();
    scroll.mockRestore();
    view.restore();
  }
});

it('loads linked sessions and empty Spaces on a cold start with a folded project', async () => {
  const machine = {
    sessions: [{ ...rows[0]!, group_ids: ['brief'] }],
    groups: [
      sessionGroup({ id: 'brief', name: 'Brief', color: 'blue', session_count: 1 }),
      sessionGroup({ id: 'ideas', name: 'Ideas', color: 'green' }),
    ],
  };
  const first = renderSessionsScreen({ machines: [machine] });
  try {
    fireEvent.click(await first.findByLabelText('Collapse alpha'));
    first.unmount();
  } finally {
    first.restore();
  }
  const view = renderSessionsScreen({ machines: [machine], at: first.conns });
  try {
    expect(await view.findByLabelText('Expand alpha')).toBeVisible();
    await waitFor(() => expect(view.getByLabelText('New session in Ideas')).toBeVisible());
    expect(view.getByLabelText('Space Brief')).toHaveAttribute('aria-expanded', 'true');
    expect(await view.findByText('alpha 0')).toBeVisible();
    expect(view.getByText('In Space Brief')).toBeInTheDocument();
    expect(view.getByLabelText('Expand alpha')).toBeVisible();
  } finally {
    view.restore();
  }
});
