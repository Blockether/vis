// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { RemoveMember } from './RemoveMember';

afterEach(cleanup);

function access() {
  return { person: 'Bob', remove: vi.fn<() => Promise<void>>().mockResolvedValue(undefined) };
}

const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));

it('explains removal before confirmation and lets the owner cancel', async () => {
  const host = access();
  render(<RemoveMember access={host} />);
  expect(screen.getByRole('region', { name: 'Gateway members' })).toBeTruthy();
  expect(screen.queryByText('Confirm removal')).toBeNull();
  click('Remove Bob');
  expect(screen.getByText(/Bob will lose access to this gateway on all devices/).textContent)
    .toContain('No data will be deleted.');
  click('Cancel');
  expect(host.remove).not.toHaveBeenCalled();
  expect(screen.queryByText('Confirm removal')).toBeNull();
  click('Remove Bob');
  click('Confirm removal');
  await screen.findByText('Bob removed');
  expect(host.remove).toHaveBeenCalledTimes(1);
  expect(screen.queryByRole('button')).toBeNull();
});

it('hides private errors and requires confirmation for a retry', async () => {
  const host = access();
  host.remove.mockRejectedValueOnce(new Error('/private/path'));
  render(<RemoveMember access={host} />);
  click('Remove Bob');
  click('Confirm removal');
  await screen.findByText('Could not remove Bob');
  expect(screen.queryByText(/private/)).toBeNull();
  expect(screen.queryByText('Bob removed')).toBeNull();
  click('Remove Bob');
  expect(screen.queryByText('Could not remove Bob')).toBeNull();
  expect(host.remove).toHaveBeenCalledTimes(1);
  click('Confirm removal');
  await screen.findByText('Bob removed');
  expect(host.remove).toHaveBeenCalledTimes(2);
});

it('resets consent on login changes and ignores duplicate clicks and late results', async () => {
  const first = access();
  const second = access();
  let finish!: () => void;
  second.remove.mockImplementation(() => new Promise<void>(resolve => { finish = resolve; }));
  const view = render(<RemoveMember access={first} />);
  click('Remove Bob');
  view.rerender(<RemoveMember access={second} />);
  expect(screen.queryByText('Confirm removal')).toBeNull();
  expect(first.remove).not.toHaveBeenCalled();
  click('Remove Bob');
  click('Confirm removal');
  click('Confirm removal');
  expect(button('Cancel').hasAttribute('disabled')).toBe(true);
  expect(second.remove).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('Bob removed')).toBeNull();
  view.rerender(<RemoveMember access={access()} />);
  await act(async () => finish());
  expect(screen.queryByText('Bob removed')).toBeNull();
  expect(button('Remove Bob')).toBeTruthy();
});
