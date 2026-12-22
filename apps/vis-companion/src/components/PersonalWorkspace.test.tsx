// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { personalWorkspace } from '../lib/personal-workspace';
import { PersonalWorkspace } from './PersonalWorkspace';

afterEach(cleanup);

const base = { name: 'Personal', id: '11111111-2222-4333-8444-555555555555', sessions: ['one', 'two'], count: 2 };
const member = { person: 'Bob', role: 'Member', surface: 'Browser', human: Array(32).fill(17) };
const management = { person: 'Bob', project: 'Analytics', createManaged: true };

function login(data: unknown, owner = false, exchange = vi.fn(), signal = new AbortController().signal) {
  return personalWorkspace(data, { owner, signal, exchange });
}

it('uses granted actions independently of how many sessions are open', () => {
  const view = render(<PersonalWorkspace workspace={login({ ...base, recipient: 'Alice' })} />);
  expect(screen.getByText('Check shared projects')).toBeTruthy();
  expect(screen.queryByText('New private project')).toBeNull();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, management }, true)} />);
  expect(screen.getByText('New private project')).toBeTruthy();
  expect(screen.queryByText('Check shared projects')).toBeNull();
});

it.each([
  { management }, { member }, { recipient: 'Alice', member }, { sessions: ['one', 'one'] },
  { count: 1 }, { id: '' }, { name: 'Analytics' }, { path: '/private' },
])('rejects invalid member pages and unexpected authority %j', extra => {
  expect(() => login({ ...base, ...extra })).toThrow();
});

it('confirms only the reviewed identity and aborts on disconnect', async () => {
  const controller = new AbortController();
  const exchange = vi.fn().mockResolvedValue(true);
  const target = { ...member, human: [...member.human] };
  const page = login({ ...base, member: target }, true, exchange, controller.signal);
  target.human[0] = 18;
  render(<PersonalWorkspace workspace={page} />);
  fireEvent.click(screen.getByText('Remove access'));
  fireEvent.click(screen.getByText('Confirm removal'));
  await screen.findByText('Bob removed');
  expect(exchange.mock.calls).toEqual([[{ remove: member.human }]]);
  act(() => controller.abort());
  expect(screen.queryByText('Bob removed')).toBeNull();
  expect(screen.queryByText('Personal')).toBeNull();
});

it('does not apply an update from another project or a closed login', async () => {
  const controller = new AbortController();
  const exchange = vi.fn().mockResolvedValueOnce({ ...base, id: '22222222-3333-4444-8555-666666666666' });
  const page = login(base, false, exchange, controller.signal);
  await expect(page.create!()).rejects.toThrow();
  controller.abort();
  await expect(page.create!()).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(1);
});

it.each([[], [255], Array(32).fill(-1), Array(32).fill(256), Array(32).fill('1')].map(human => ({ human })))('rejects malformed identities', ({ human }) => {
  expect(() => login({ ...base, member: { ...member, human } }, true)).toThrow();
});

it('drops a pending session update when the user changes', async () => {
  let finish!: (value: unknown) => void;
  const exchange = vi.fn(() => new Promise(resolve => { finish = resolve; }));
  const onChange = vi.fn();
  const view = render(<PersonalWorkspace workspace={login(base, false, exchange)} onChange={onChange} />);
  const button = screen.getByRole('button', { name: 'New session on Personal' });
  fireEvent.click(button);
  fireEvent.click(button);
  expect(exchange).toHaveBeenCalledTimes(1);
  view.rerender(<PersonalWorkspace workspace={login({ ...base, management }, true)} onChange={onChange} />);
  await act(async () => finish({ ...base, recipient: 'Alice' }));
  expect(onChange).not.toHaveBeenCalled();
  expect(screen.getByText('New private project')).toBeTruthy();
});
