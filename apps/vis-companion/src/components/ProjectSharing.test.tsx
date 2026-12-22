// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { ProjectSharing } from './ProjectSharing';

afterEach(cleanup);

function access() {
  return {
    project: 'Analytics',
    person: 'Bob',
    accept: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
    share: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
    withdraw: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
  };
}

const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));

it('requires separate actions to manage, grant read access and confirm removal', async () => {
  const host = access();
  render(<ProjectSharing access={host} />);
  expect(host.accept).not.toHaveBeenCalled();
  expect(screen.queryByText('Share read-only with Bob')).toBeNull();
  click('Manage Analytics');
  await screen.findByText('Share read-only with Bob');
  expect(host.accept).toHaveBeenCalledTimes(1);
  expect(host.share).not.toHaveBeenCalled();
  expect(screen.getByText(/Bob can read files in Analytics/).textContent)
    .toContain('No write access, execution, history or sharing.');
  click('Share read-only with Bob');
  await screen.findByText('Shared read-only with Bob');
  expect(host.share).toHaveBeenCalledTimes(1);
  click('Stop sharing with Bob');
  click('Cancel');
  expect(host.withdraw).not.toHaveBeenCalled();
  expect(screen.queryByText('Confirm stop sharing')).toBeNull();
  click('Stop sharing with Bob');
  click('Confirm stop sharing');
  await screen.findByText('Stopped sharing with Bob');
  expect(host.withdraw).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('Shared read-only with Bob')).toBeNull();
});

it('hides private errors and never reports an unconfirmed change', async () => {
  const host = access();
  const refused = new Error('/private/path');
  host.accept.mockRejectedValueOnce(refused);
  host.share.mockRejectedValueOnce(refused);
  host.withdraw.mockRejectedValueOnce(refused);
  render(<ProjectSharing access={host} />);
  click('Manage Analytics');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Share read-only with Bob')).toBeNull();
  click('Manage Analytics');
  await screen.findByText('Share read-only with Bob');
  click('Share read-only with Bob');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Stop sharing with Bob')).toBeNull();
  click('Share read-only with Bob');
  await screen.findByText('Shared read-only with Bob');
  click('Stop sharing with Bob');
  click('Confirm stop sharing');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Stopped sharing with Bob')).toBeNull();
  expect(screen.queryByText('/private/path')).toBeNull();
  click('Cancel');
  expect(screen.queryByText('Sharing unavailable')).toBeNull();
});

it('blocks duplicate submissions and discards late results after a new login', async () => {
  const host = access();
  let finish!: () => void;
  host.share.mockImplementation(() => new Promise<void>(resolve => { finish = resolve; }));
  const view = render(<ProjectSharing access={host} />);
  click('Manage Analytics');
  const share = await screen.findByRole('button', { name: 'Share read-only with Bob' });
  fireEvent.click(share);
  fireEvent.click(share);
  expect(host.share).toHaveBeenCalledTimes(1);
  view.rerender(<ProjectSharing access={access()} />);
  await act(async () => finish());
  expect(screen.queryByText('Shared read-only with Bob')).toBeNull();
  expect(screen.queryByText('Stop sharing with Bob')).toBeNull();
  expect(button('Manage Analytics')).toBeTruthy();
});
