// @vitest-environment jsdom

import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { STORY_GOAL } from '../dev/story-data';
import { onSpaceChange } from '../lib/space-changes';
import { SessionHeader } from './SessionHeader';
import type { SessionGoal } from '../lib/wire.generated';
import { spaceRow, sessionRow } from '../test-wire';

const model = {
  title: 'Investigate stalled stream',
  sessionId: '123e4567-e89b-12d3-a456-426614174000',
  artifacts: { count: 3, isOpen: false },
} as const;

describe('SessionHeader', () => {
  // User request: like Codex, the session menu opens from a down chevron beside the title,
  // always shown, not from a trailing kebab. A press on the title opens it too.
  it('opens the session menu from a down chevron beside the title', () => {
    render(<SessionHeader model={model} commands={{ toggleArtifacts: vi.fn() }} />);
    const heading = screen.getByRole('heading', { name: model.title });
    const trigger = screen.getByRole('button', { name: /^Session actions/ });
    expect(heading.nextElementSibling).toBe(trigger);
    expect(trigger.querySelector('svg')).toHaveClass('lucide-chevron-down');
    expect(document.querySelector('.lucide-ellipsis-vertical')).toBeNull();
    const title = within(heading).getByRole('button', { name: model.title });
    expect(title).toHaveAttribute('aria-haspopup', 'dialog');
    vi.spyOn(trigger, 'getBoundingClientRect').mockReturnValue(new DOMRect(320, 10, 12, 12));
    fireEvent.click(title);
    const menu = screen.getByRole('dialog', { name: 'Session actions' });
    expect(menu.style.getPropertyValue('--menu-left')).toBe('320px');
  });

  it('aligns the right edges when the menu cannot fit to the right', () => {
    render(<SessionHeader model={model} commands={{ toggleArtifacts: vi.fn() }} />);
    const trigger = screen.getByRole('button', { name: /^Session actions/ });
    const right = window.innerWidth - 24;
    vi.spyOn(trigger, 'getBoundingClientRect').mockReturnValue(new DOMRect(right - 12, 10, 12, 12));
    fireEvent.click(trigger);
    const menu = screen.getByRole('dialog', { name: 'Session actions' });
    expect(menu.style.getPropertyValue('--menu-left')).toBe(`${right - 240}px`);
  });

  it('names the account the session runs on beside the title', () => {
    render(<SessionHeader model={{ ...model, route: 'openai-codex@work/gpt-5' }} commands={{ toggleArtifacts: vi.fn() }} />);
    expect(screen.getByRole('heading', { name: model.title }).closest('[data-session-title]')?.nextElementSibling).toHaveTextContent('openai-codex@work/gpt-5');
  });

  // Regression, user report (paraphrased): the trailing mark's dots ran across instead
  // of down, and behind it the artifacts sat over a captioned id chip. Both verbs are
  // rows now — a mark, then what pressing it does — stacked one under the other.
  it('hangs both session verbs as marked rows and copies without closing the menu', async () => {
    const written: string[] = [];
    Object.defineProperty(navigator, 'clipboard', {
      configurable: true,
      value: { writeText: async (text: string) => void written.push(text) },
    });
    render(
      <SessionHeader
        model={{ ...model, artifacts: { count: 3, isOpen: true } }}
        commands={{ toggleArtifacts: vi.fn() }}
      />,
    );
    fireEvent.click(screen.getByRole('button', { name: /^Session actions/ }));

    const rows = within(screen.getByRole('dialog', { name: 'Session actions' })).getAllByRole(
      'button',
    );
    expect(rows).toHaveLength(2);
    // An open surface names the verb that closes it, and every row LEADS with its mark.
    expect(rows[0]).toHaveTextContent('Hide artifacts (3)');
    expect(rows[1]).toHaveTextContent('Copy session id');
    expect(rows.map((row) => Boolean(row.firstElementChild?.querySelector('svg')))).toEqual([
      true,
      true,
    ]);

    fireEvent.click(rows[1]);
    await waitFor(() =>
      expect(written).toEqual(['vis_session_id#123e4567-e89b-12d3-a456-426614174000']),
    );
    // The clipboard answers nothing on its own, so the row keeps the panel standing and
    // says so itself.
    expect(screen.getByRole('dialog', { name: 'Session actions' })).toBeInTheDocument();
    // The tick alone answers the press: no second "copied" word beside it.
    await waitFor(() => expect(rows[1].querySelector('svg.lucide-check')).toBeInTheDocument());
    expect(rows[1]).not.toHaveTextContent(/copied/i);
    expect(screen.getByRole('status')).toHaveTextContent('Session id copied');
  });

  it('offers Export in the menu, and a press asks for the formats under the menu control', () => {
    const exportSession = vi.fn();
    render(
      <SessionHeader
        model={{ ...model, artifacts: { count: 0, isOpen: false } }}
        commands={{ toggleArtifacts: vi.fn(), exportSession }}
      />,
    );
    const kebab = screen.getByRole('button', { name: 'Session actions' });
    fireEvent.click(kebab);
    fireEvent.click(
      within(screen.getByRole('dialog', { name: 'Session actions' })).getByRole('button', { name: /^Export/ }),
    );
    expect(exportSession).toHaveBeenCalledExactlyOnceWith(kebab.getBoundingClientRect(), expect.any(Function));
    // The formats replace this menu.
    expect(screen.queryByRole('dialog', { name: 'Session actions' })).toBeNull();
  });

  it('toggles the right sidebar from the header without opening the menu', () => {
    const toggle = vi.fn();
    const header = (isOpen: boolean) => (
      <SessionHeader
        model={model}
        commands={{ toggleArtifacts: vi.fn() }}
        panel={{ onToggle: toggle, isOpen }}
      />
    );
    const { rerender } = render(header(false));
    fireEvent.click(screen.getByRole('button', { name: 'Right sidebar', expanded: false }));
    expect(toggle).toHaveBeenCalledOnce();
    rerender(header(true));
    fireEvent.click(screen.getByRole('button', { name: 'Right sidebar', expanded: true }));
    expect(toggle).toHaveBeenCalledTimes(2);
  });

  // User report: the session apps must be in the three-dots menu by name, not in a dialog.
  it('lists each session app by name in the menu, and a press opens or closes it', () => {
    const onPick = vi.fn();
    const onClose = vi.fn();
    render(
      <SessionHeader
        model={{ ...model, artifacts: { count: 0, isOpen: false } }}
        commands={{ toggleArtifacts: vi.fn() }}
        apps={{
          items: [
            { id: 'review', title: 'Review' },
            { id: 'board', title: 'Release board' },
          ],
          openId: 'review',
          onPick,
          onClose,
        }}
      />,
    );
    expect(screen.queryByRole('button', { name: /^Session apps/ })).toBeNull();
    const kebab = screen.getByRole('button', { name: 'Session actions' });
    fireEvent.click(kebab);
    fireEvent.click(screen.getByRole('button', { name: 'Release board' }));
    expect(onPick).toHaveBeenCalledWith('board');
    expect(screen.queryByRole('dialog', { name: 'Session actions' })).toBeNull();
    fireEvent.click(kebab);
    fireEvent.click(screen.getByRole('button', { name: /^Review/ }));
    expect(onClose).toHaveBeenCalledTimes(1);
    expect(onPick).toHaveBeenCalledTimes(1);
  });

  // The screen under this header reads Escape as "cancel the running turn", so an open
  // menu has to spend that key itself.
  it('closes its menu on Escape without spending the key on the screen below', () => {
    const below = vi.fn();
    window.addEventListener('keydown', below);
    try {
      render(
        <SessionHeader model={model} commands={{ toggleArtifacts: vi.fn() }} />,
      );
      fireEvent.click(screen.getByRole('button', { name: /^Session actions/ }));
      expect(screen.getByRole('dialog', { name: 'Session actions' })).toBeInTheDocument();

      fireEvent.keyDown(document.body, { key: 'Escape' });
      expect(screen.queryByRole('dialog', { name: 'Session actions' })).not.toBeInTheDocument();
      expect(below).not.toHaveBeenCalled();
    } finally {
      window.removeEventListener('keydown', below);
    }
  });
  it('shows the goal in the header and opens its details', () => {
    const { rerender } = render(
      <SessionHeader model={model} commands={{ toggleArtifacts: vi.fn() }} />,
    );
    expect(screen.queryByTitle(/^Goal:/)).not.toBeInTheDocument();
    const goal = {
      ...STORY_GOAL,
      objective: 'Verify a very long objective '.repeat(50),
      status: 'blocked' as const,
    };
    rerender(
      <SessionHeader
        model={{ ...model, goal }}
        commands={{ toggleArtifacts: vi.fn() }}
      />,
    );
    const goalText = screen.getByRole('button', { name: /^Goal: Blocked/ });
    expect(screen.queryByText(/^Goal:/)).toBeNull();
    expect(goalText).toHaveAttribute('title', 'Goal: Blocked - 32s');
    expect(goalText.closest('[data-session-header]')).not.toBeNull();
    // A phone shows the icon only.
    expect(within(goalText).getByText(goal.objective.trim())).toHaveClass('truncate', 'max-sm:hidden');
    expect(goalText).not.toHaveTextContent('32s');
    expect(goalText).toHaveClass('bg-err-ink/15');
    expect(goalText).not.toHaveTextContent('Goal blocked');
    // The status is the icon of the same state in Team.
    expect(goalText.querySelector('.lucide-lock')).toBeInTheDocument();
    fireEvent.click(goalText);
    expect(screen.getByRole('dialog', { name: 'Goal' })).toHaveTextContent(goal.objective.trim());
    expect(screen.getByRole('dialog', { name: 'Goal' })).toHaveTextContent('Goal blocked12/30');
    fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument();
    expect(goalText).toHaveFocus();
  });
  it('gives each goal status the icon and ink of Team', () => {
    const show = (status: SessionGoal['status']) => (
      <SessionHeader model={{ ...model, goal: { ...STORY_GOAL, status } }} commands={{ toggleArtifacts: vi.fn() }} />
    );
    const { rerender } = render(show('active'));
    for (const [status, icon, ink] of [
      ['active', 'lucide-loader-circle', 'text-accent-ink'],
      ['complete', 'lucide-circle-check', 'text-ok-ink'],
      ['paused', 'lucide-circle-pause', 'text-warn'],
      ['blocked', 'lucide-lock', 'text-err-ink'],
      ['budget_limited', 'lucide-timer-off', 'text-warn'],
    ] as const) {
      rerender(show(status));
      const mark = screen.getByTitle(/^Goal:/).querySelector('svg');
      expect(mark).toHaveClass(icon);
      expect(mark?.closest(`.${ink}`)).toBeInTheDocument();
    }
  });
  it('spins only the present interval of the goal history', () => {
    const start = { status: 'active' as const, changed_at: 1000, actor: 'user' as const, reason: 'goal_set' as const };
    const end = { status: 'complete' as const, changed_at: 5000, actor: 'model' as const, reason: 'model_complete' as const };
    const show = (goal: SessionGoal) => <SessionHeader model={{ ...model, goal }} commands={{ toggleArtifacts: vi.fn() }} />;
    const { rerender } = render(show({ ...STORY_GOAL, history: [start] }));
    fireEvent.click(screen.getByTitle(/^Goal:/));
    const mark = () => within(screen.getByRole('dialog')).getByLabelText('active').querySelector('svg');
    expect(mark()).toHaveClass('motion-safe:animate-spin');
    rerender(show({ ...STORY_GOAL, status: 'complete', history: [start, end] }));
    expect(mark()).not.toHaveClass('motion-safe:animate-spin');
  });
  it('counts the iterations of a goal without a limit', () => {
    render(<SessionHeader model={{ ...model, goal: { ...STORY_GOAL, iteration_budget: null, iterations_used: 1 } }}
      commands={{ toggleArtifacts: vi.fn() }} />);
    fireEvent.click(screen.getByTitle(/^Goal:/));
    expect(screen.getByText('1 iteration')).toBeInTheDocument();
  });
  it('shows only model explanations below goal events', () => {
    const goal: SessionGoal = { ...STORY_GOAL, status: 'blocked', history: [
      { status: 'active', changed_at: 1000, actor: 'user', reason: 'goal_set', turn_id: 't1' },
      { status: 'paused', changed_at: 2000, actor: 'gateway', reason: 'turn_failed', turn_id: 't2' },
      { status: 'active', changed_at: 3000, actor: 'user', reason: 'resume_command', turn_id: 't3' },
      { status: 'blocked', changed_at: 4000, actor: 'model', reason: 'model_blocked', turn_id: 't3' },
    ] };
    const goalExcerpt = vi.fn(() => 'Missing test data.');
    render(<SessionHeader model={{ ...model, goal }} commands={{ toggleArtifacts: vi.fn(), goalExcerpt }} />);
    fireEvent.click(screen.getByTitle(/^Goal:/));
    const list = within(screen.getByRole('dialog')).getByRole('list');
    expect(list.querySelectorAll('p')).toHaveLength(1);
    expect(list).toHaveClass('face-app', 'type-team');
    const note = within(list).getByText('Missing test data.');
    expect(note).toHaveClass('type-trace-detail', 'text-dialog-hint');
    const toggle = within(list).getByRole('button', { expanded: true });
    expect(toggle).toHaveClass('py-(--layout-compact)', 'gap-x-(--layout-gap)', 'flex');
    fireEvent.click(toggle);
    expect(toggle).toHaveAttribute('aria-expanded', 'false');
    fireEvent.click(toggle);
    expect(toggle).toHaveAttribute('aria-expanded', 'true');
    expect(goalExcerpt).toHaveBeenCalledWith('t3');
    expect(goalExcerpt).not.toHaveBeenCalledWith('t2');
  });

  it('links goal intervals to their turns and leaves the total in the header', () => {
    const jumpToGoalTurn = vi.fn();
    const goal: SessionGoal = { ...STORY_GOAL, status: 'paused', history: [
      { status: 'active', changed_at: 1000, actor: 'user', reason: 'goal_set', turn_id: 't1' },
      { status: 'paused', changed_at: 13000, actor: 'gateway', reason: 'turn_failed', turn_id: 't2' },
    ] };
    render(<SessionHeader model={{ ...model, goal }} commands={{ toggleArtifacts: vi.fn(), jumpToGoalTurn }} />);
    fireEvent.click(screen.getByTitle(/^Goal:/));
    const panel = within(screen.getByRole('dialog', { name: 'Goal' }));
    expect(panel.queryByText('32s')).toBeNull();
    expect(panel.queryByText('12s')).toBeNull();
    expect(panel.queryByText('Now')).toBeNull();
    expect(within(panel.getByRole('list')).getAllByRole('button', { name: /Go to message/ })).toHaveLength(2);
    expect(panel.queryByText('Turn failed')).toBeNull();
    expect(panel.queryByText('Goal set')).toBeNull();
    expect(panel.queryByText('Gateway')).toBeNull();
    expect(panel.getByText(goal.objective)).toHaveClass('line-clamp-2', 'type-transcript');
    const chart = within(panel.getByRole('group', { name: 'Goal intervals' }));
    expect(chart.getAllByRole('button')).toHaveLength(2);
    fireEvent.click(chart.getByRole('button', { name: /Turn failed/ }));
    expect(jumpToGoalTurn).toHaveBeenCalledWith('t2');
    expect(screen.queryByRole('dialog')).toBeNull();
  });

  it('dims a past goal and leaves only an icon for a cleared one', () => {
    const show = (isGoalPast: boolean, status: SessionGoal['status'] = 'complete') => (
      <SessionHeader model={{ ...model, goal: { ...STORY_GOAL, status }, isGoalPast }} commands={{ toggleArtifacts: vi.fn() }} />
    );
    const { rerender } = render(show(false));
    expect(screen.getByTitle(/^Goal: Complete/)).toHaveTextContent(STORY_GOAL.objective);
    expect(screen.getByTitle(/^Goal: Complete/)).toHaveClass('text-white');
    rerender(show(true));
    expect(screen.getByTitle(/^Goal: Complete/)).toHaveTextContent(STORY_GOAL.objective);
    expect(screen.getByTitle(/^Goal: Complete/)).toHaveClass('text-dialog-hint');
    rerender(show(true, 'cleared'));
    expect(screen.queryByTitle(/^Goal:/)).not.toBeInTheDocument();
    const icon = screen.getByRole('button', { name: 'Goals of this session' });
    expect(icon).toHaveTextContent('');
    expect(icon.closest('[data-session-header]')).not.toBeNull();
    fireEvent.click(icon);
    expect(screen.getByRole('dialog', { name: 'Goal' })).toHaveTextContent(STORY_GOAL.objective);
  });
  it('lists the earlier goals below the present one, newest first', async () => {
    const past = (id: string, status: SessionGoal['status'], turn_id: string): SessionGoal => ({
      ...STORY_GOAL, id, objective: `Objective ${id}`, status,
      history: [{ status: 'active', changed_at: 1000, actor: 'user', reason: 'goal_set', turn_id }],
    });
    const goals = vi.fn(() => Promise.resolve([past('one', 'complete', 't1'), past('two', 'cleared', 't2'), STORY_GOAL]));
    const jumpToGoalTurn = vi.fn();
    render(<SessionHeader model={{ ...model, goal: STORY_GOAL }} commands={{ toggleArtifacts: vi.fn(), goals, jumpToGoalTurn }} />);
    expect(goals).not.toHaveBeenCalled();
    fireEvent.click(screen.getByTitle(/^Goal:/));
    const list = within(await screen.findByRole('region', { name: 'Earlier goals' }));
    const rows = list.getAllByRole('button', { expanded: false });
    expect(rows.map((row) => row.textContent)).toEqual(['Objective two', 'Objective one']);
    expect(list.getByLabelText('Goal cleared')).toBeInTheDocument();
    fireEvent.click(rows[1]);
    expect(rows[1]).toHaveTextContent('Goal achieved');
    expect(list.getByRole('button', { name: /^Go to message/ })).toBeInTheDocument();
    fireEvent.click(list.getByRole('button', { name: 'Go to goal · Objective one' }));
    expect(jumpToGoalTurn).toHaveBeenCalledWith('t1');
    expect(screen.queryByRole('dialog')).toBeNull();
  });
  it('says when it cannot read the earlier goals', async () => {
    const goals = () => Promise.reject(new Error('offline'));
    render(<SessionHeader model={{ ...model, goal: STORY_GOAL }} commands={{ toggleArtifacts: vi.fn(), goals }} />);
    fireEvent.click(screen.getByTitle(/^Goal:/));
    expect(await screen.findByText('Earlier goals unavailable')).toBeInTheDocument();
  });
  it('ticks active wall time, freezes inactive goals and cleans up the clock', () => {
    vi.useFakeTimers();
    vi.setSystemTime(STORY_GOAL.updated_at + 3_693_000);
    try {
      const { rerender, unmount } = render(
        <SessionHeader
          model={{ ...model, goal: STORY_GOAL }}
          commands={{ toggleArtifacts: vi.fn() }}
        />,
      );
      const goalText = () => screen.getByTitle(/^Goal:/).title;
      expect(goalText()).toMatch('Goal: Active - 1h 02m 05s');
      act(() => vi.advanceTimersByTime(2_000));
      expect(goalText()).toMatch('Goal: Active - 1h 02m 07s');
      for (const status of [
        'paused',
        'blocked',
        'budget_limited',
      ] as const) {
        rerender(
          <SessionHeader
            model={{ ...model, goal: { ...STORY_GOAL, status, time_used_ms: 3_727_000 } }}
            commands={{ toggleArtifacts: vi.fn() }}
          />,
        );
        act(() => vi.advanceTimersByTime(5_000));
        expect(goalText()).toMatch(/ - 1h 02m 07s$/);
      }
      rerender(
        <SessionHeader
          model={{
            ...model,
            goal: { ...STORY_GOAL, time_used_ms: 3_727_000, updated_at: Date.now() },
          }}
          commands={{ toggleArtifacts: vi.fn() }}
        />,
      );
      act(() => vi.advanceTimersByTime(1_000));
      expect(goalText()).toMatch('Goal: Active - 1h 02m 08s');
      rerender(
        <SessionHeader
          model={{
            ...model,
            goal: {
              ...STORY_GOAL,
              id: 'replacement',
              time_used_ms: 0,
              updated_at: Date.now() + 1_000,
            },
          }}
          commands={{ toggleArtifacts: vi.fn() }}
        />,
      );
      expect(goalText()).toMatch('Goal: Active - 0s');
      unmount();
      expect(vi.getTimerCount()).toBe(0);
    } finally {
      vi.useRealTimers();
    }
  });
});

describe('Spaces in the open session menu', () => {
  function mount(space_ids: string[] = [], show?: () => void) {
    const session = sessionRow({ id: model.sessionId, root: '/work', project_id: 'p', space_ids, favorite_rank: 1, server_time_ms: 1 });
    const space = spaceRow({ id: 'notes', name: 'Notes', color: 'blue' });
    const client = {
      base: 'https://local.test',
      session: vi.fn(async () => session),
      listSpaces: vi.fn(async () => ({
        total: 2, limit: null, offset: 0, has_more: false, session_total: 1,
        spaces: [space, { ...space, id: 'old', name: 'Old' }],
      })),
      setSessionInSpace: vi.fn(async (_id: string, gid: string, isMember: boolean) => ({
        ...session,
        space_ids: isMember ? [...space_ids, gid] : space_ids.filter((id) => id !== gid),
      })),
    };
    const update = vi.fn();
    const commands = { toggleArtifacts: vi.fn(), pin: { isPinned: true, toggle: vi.fn() }, spaces: { client, session, update, show } };
    const view = render(<SessionHeader model={model} commands={commands} />);
    fireEvent.click(screen.getByRole('button', { name: /^Session actions/ }));
    return { client, update, session, view };
  }

  it('adds a session to a second Space and keeps the first', async () => {
    const { client, update, session } = mount(['old']);
    expect(client.listSpaces).not.toHaveBeenCalled();
    fireEvent.click(screen.getByText('Spaces…'));
    const choice = await screen.findByRole('menuitemcheckbox', { name: /Notes/ });
    expect(choice.getAttribute('aria-checked')).toBe('false');
    expect(screen.getByRole('menuitemcheckbox', { name: /Old/ }).getAttribute('aria-checked')).toBe('true');
    fireEvent.click(choice);
    await waitFor(() => expect(update).toHaveBeenCalledWith({ ...session, space_ids: ['old', 'notes'] }));
    expect(client.setSessionInSpace).toHaveBeenCalledExactlyOnceWith(session.id, 'notes', true);
  });

  it('takes a session out of one Space and keeps the others', async () => {
    const { client, session, update } = mount(['old', 'notes']);
    fireEvent.click(screen.getByText('Spaces…'));
    fireEvent.click(await screen.findByRole('menuitemcheckbox', { name: /Old/ }));
    await waitFor(() => expect(update).toHaveBeenCalledWith({ ...session, space_ids: ['notes'] }));
    expect(client.setSessionInSpace).toHaveBeenCalledExactlyOnceWith(session.id, 'old', false);
  });

  it('offers a way from a linked session to its Space', () => {
    const show = vi.fn();
    mount(['old'], show);
    fireEvent.click(screen.getByText('Show in Spaces'));
    expect(show).toHaveBeenCalledOnce();
    expect(screen.queryByText('Show in Spaces')).toBeNull();
  });

  it('offers no Space shortcut to an unlinked session', () => {
    mount([], vi.fn());
    expect(screen.queryByText('Show in Spaces')).toBeNull();
  });

  it('tells the list but not a closed session about a late answer', async () => {
    const { client, session, update, view } = mount(['old']);
    let finish!: (row: typeof session) => void;
    client.setSessionInSpace.mockReturnValueOnce(new Promise(resolve => { finish = resolve; }));
    const receive = vi.fn();
    const unsubscribe = onSpaceChange(receive);
    try {
      fireEvent.click(screen.getByText('Spaces…'));
      fireEvent.click(await screen.findByRole('menuitemcheckbox', { name: /Old/ }));
      await waitFor(() => expect(client.setSessionInSpace).toHaveBeenCalled());
      view.unmount();
      const row = { ...session, space_ids: [] };
      await act(async () => { finish(row); });
      expect(receive).toHaveBeenCalledExactlyOnceWith(client.base, row);
      expect(update).not.toHaveBeenCalled();
    } finally {
      unsubscribe();
    }
  });
});
