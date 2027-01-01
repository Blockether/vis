// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { RecentSpaces, SpaceShortcut, type SpaceEntry } from './RecentSpaces';

afterEach(cleanup);

const report: SpaceEntry = { id: 'report', name: 'Report', kind: 'Shared', unread: true, activeAt: 20 };
const notes: SpaceEntry = { id: 'notes', name: 'Notes', kind: 'Private', unread: false, activeAt: 10 };
const team: SpaceEntry = { id: 'team', name: 'Team', kind: 'Shared', unread: false, activeAt: 30 };

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

it('leaves solo navigation unchanged when there are no spaces', () => {
  const { container } = render(<RecentSpaces spaces={[]} onOpen={vi.fn()} />);
  expect(container.childElementCount).toBe(0);
});

it('shows a private space alone and lets the user collapse and reopen the list', () => {
  const open = vi.fn();
  render(<RecentSpaces spaces={[notes]} onOpen={open} />);
  const trigger = screen.getByRole('button', { name: 'Spaces', expanded: true });
  expect(trigger).toHaveAttribute('data-slot', 'collapsible-trigger');
  expect(trigger.lastElementChild?.tagName).toBe('svg');
  expect(document.getElementById(trigger.getAttribute('aria-controls')!)).toHaveAttribute('data-slot', 'collapsible-content');
  expect(screen.queryByRole('button', { name: 'Show all' })).toBeNull();
  click('Spaces');
  expect(screen.getByRole('button', { name: 'Spaces', expanded: false })).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Private Space Notes' })).toBeNull();
  click('Spaces');
  click('Private Space Notes');
  expect(open).toHaveBeenCalledWith('notes');
});

it('orders both kinds by activity, shows all on demand and updates unread state', () => {
  const spaces = [notes, report, team];
  const open = vi.fn();
  const view = render(<RecentSpaces spaces={spaces} onOpen={open} />);
  const names = () => screen.getAllByRole('button', { name: / Space / }).map(button => button.getAttribute('aria-label'));
  expect(names()).toEqual(['Shared Space Team', 'Shared Space Report']);
  expect(spaces).toEqual([notes, report, team]);
  expect(screen.getByRole('button', { name: 'Shared Space Report', description: 'Unread' })).toBeTruthy();
  click('Show all');
  expect(names()).toEqual(['Shared Space Team', 'Shared Space Report', 'Private Space Notes']);
  click('Show less');
  view.rerender(<RecentSpaces spaces={[{ ...notes, activeAt: 40 }, { ...report, unread: false }, team]} onOpen={open} />);
  expect(names()).toEqual(['Private Space Notes', 'Shared Space Team']);
  click('Show all');
  expect(screen.queryByText('Unread')).toBeNull();
  view.rerender(<RecentSpaces spaces={[notes]} onOpen={open} />);
  expect(names()).toEqual(['Private Space Notes']);
  expect(screen.queryByRole('button', { name: 'Show less' })).toBeNull();
  view.rerender(<RecentSpaces spaces={[]} onOpen={open} />);
  expect(screen.queryByRole('button')).toBeNull();
});

it('opens the same space from the list and the participating session', () => {
  const open = vi.fn();
  render(<>
    <RecentSpaces spaces={[report]} onOpen={open} />
    <SpaceShortcut space={report} onOpen={open} />
  </>);
  expect(open).not.toHaveBeenCalled();
  click('Shared Space Report');
  click('Open Report from session');
  expect(open.mock.calls).toEqual([['report'], ['report']]);
});
