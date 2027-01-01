// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { RemoveMember } from './RemoveMember';

afterEach(cleanup);

function access() {
  return {
    person: 'Bob', human: 'ab'.repeat(32), role: 'Member' as const, surface: 'Browser' as const,
    remove: vi.fn<(human: string) => Promise<boolean>>().mockResolvedValue(true),
  };
}

const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));

it('explains removal before confirmation and lets the owner cancel', async () => {
  const host = access();
  render(<RemoveMember access={host} />);
  expect(screen.getByRole('region', { name: 'Gateway members' })).toBeTruthy();
  expect(screen.queryByText('Confirm removal')).toBeNull();
  click('Remove access');
  expect(screen.getByRole('list', { name: 'Gateway members' })).toContainElement(screen.getByRole('listitem'));
  expect(screen.getByRole('listitem')).toHaveTextContent('Member · Browser');
  expect(screen.getByText('Technical details')).toBeVisible();
  expect(screen.getByText(host.human)).toBeVisible();
  expect(screen.getByText(/immediately on all devices/)).toHaveTextContent('Projects and files will be kept.');
  click('Cancel');
  expect(host.remove).not.toHaveBeenCalled();
  expect(screen.queryByText('Confirm removal')).toBeNull();
  click('Remove access');
  click('Confirm removal');
  await screen.findByText('Bob removed');
  expect(host.remove).toHaveBeenCalledExactlyOnceWith(host.human);
  expect(screen.queryByRole('listitem')).toBeNull();
  expect(screen.queryByRole('button')).toBeNull();
});

it('hides private errors and requires confirmation for a retry', async () => {
  const host = access();
  host.remove.mockRejectedValueOnce(new Error('/private/path'));
  render(<RemoveMember access={host} />);
  click('Remove access');
  click('Confirm removal');
  await screen.findByText('Could not remove Bob');
  expect(screen.queryByText(/private/)).toBeNull();
  expect(screen.queryByText('Bob removed')).toBeNull();
  click('Remove access');
  expect(screen.queryByText('Could not remove Bob')).toBeNull();
  expect(host.remove).toHaveBeenCalledTimes(1);
  click('Confirm removal');
  await screen.findByText('Bob removed');
  expect(host.remove).toHaveBeenCalledTimes(2);
});

it('resets consent on login changes and ignores duplicate clicks and late results', async () => {
  const first = access();
  const second = access();
  let finish!: (value: boolean) => void;
  second.remove.mockImplementation(() => new Promise<boolean>(resolve => { finish = resolve; }));
  const view = render(<RemoveMember access={first} />);
  click('Remove access');
  view.rerender(<RemoveMember access={second} />);
  expect(screen.queryByText('Confirm removal')).toBeNull();
  expect(first.remove).not.toHaveBeenCalled();
  click('Remove access');
  click('Confirm removal');
  click('Confirm removal');
  expect(button('Cancel').hasAttribute('disabled')).toBe(true);
  expect(second.remove).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('Bob removed')).toBeNull();
  view.rerender(<RemoveMember access={access()} />);
  await act(async () => finish(true));
  expect(screen.queryByText('Bob removed')).toBeNull();
  expect(button('Remove access')).toBeTruthy();
});

it('uses the person ID when there is no display name', async () => {
  const host = { ...access(), person: null };
  render(<RemoveMember access={host} />);
  expect(screen.getByText(host.human)).toBeVisible();
  click('Remove access');
  click('Confirm removal');
  await screen.findByText('Member removed');
  expect(host.remove).toHaveBeenCalledExactlyOnceWith(host.human);
});

it.each([
  { human: 'ff' }, { human: 'a'.repeat(64) + '\n' },
  { role: 'Owner' }, { person: '  ' }, { person: 'Bob\u202e' },
])('offers no removal for invalid access %#', patch => {
  const host = Object.assign(access(), patch);
  render(<RemoveMember access={host} />);
  expect(screen.queryByRole('button')).toBeNull();
  expect(screen.queryByRole('listitem')).toBeNull();
});

it('does not trust an updated ID with the same name or an unconfirmed response', async () => {
  const host = access();
  host.remove.mockResolvedValue(false);
  const view = render(<RemoveMember access={host} />);
  click('Remove access');
  host.human = '23'.repeat(32);
  view.rerender(<RemoveMember access={host} />);
  expect(screen.queryByText('Confirm removal')).toBeNull();
  click('Remove access');
  click('Confirm removal');
  await screen.findByText('Could not remove Bob');
  expect(host.remove).toHaveBeenCalledExactlyOnceWith(host.human);
  expect(screen.queryByText('Bob removed')).toBeNull();
});

// React Compiler 0.164 cached the copy of the shown person, so the second change rendered without end.
it('follows an access that changes in place more than once', () => {
  const host = access();
  const view = render(<RemoveMember access={host} />);
  for (const person of ['Carl', 'Dora']) {
    host.person = person;
    view.rerender(<RemoveMember access={host} />);
    expect(screen.getByText(person)).toBeVisible();
  }
});

it('rechecks the identity before dispatch even without a render', () => {
  const host = access();
  render(<RemoveMember access={host} />);
  click('Remove access');
  host.human = '00'.repeat(32);
  click('Confirm removal');
  expect(host.remove).not.toHaveBeenCalled();
});

it('keeps a pending removal in view until its result is known', async () => {
  const host = access();
  let finish!: (value: boolean) => void;
  host.remove.mockImplementation(() => new Promise<boolean>(resolve => { finish = resolve; }));
  render(<RemoveMember access={host} collapsible />);
  click('People');
  click('Remove access');
  click('Confirm removal');
  expect(button('People')).toBeDisabled();
  await act(async () => finish(false));
  expect(screen.getByText('Could not remove Bob')).toBeVisible();
  expect(button('People')).toBeEnabled();
});

it('uses trailing disclosure chevrons and resets the confirmation when People folds', () => {
  const host = access();
  render(<RemoveMember access={host} collapsible />);
  const people = button('People');
  expect(people).toHaveAttribute('data-slot', 'collapsible-trigger');
  expect(people.lastElementChild?.tagName).toBe('svg');
  expect(people).toHaveAttribute('aria-expanded', 'false');
  click('People');
  const panel = document.getElementById(people.getAttribute('aria-controls')!)!;
  expect(panel).toHaveAttribute('data-slot', 'collapsible-content');
  const details = button('Technical details');
  expect(details).toHaveAttribute('data-slot', 'collapsible-trigger');
  expect(details.lastElementChild?.tagName).toBe('svg');
  expect(details).toHaveAttribute('aria-expanded', 'false');
  click('Technical details');
  expect(document.getElementById(details.getAttribute('aria-controls')!)).toContainElement(screen.getByText(host.human));
  click('Technical details');
  expect(details).toHaveAttribute('aria-expanded', 'false');
  click('Remove access');
  expect(details).toHaveAttribute('aria-expanded', 'true');
  const confirmation = button('Confirm removal');
  const measured: boolean[] = [];
  panel.firstElementChild!.getBoundingClientRect = () => {
    measured.push(panel.contains(confirmation));
    return new DOMRect(0, 0, 320, 280);
  };
  click('People');
  expect(measured).toEqual([true]);
  click('People');
  expect(screen.queryByRole('button', { name: 'Confirm removal' })).toBeNull();
  expect(button('Technical details')).toHaveAttribute('aria-expanded', 'false');
  expect(host.remove).not.toHaveBeenCalled();
});
