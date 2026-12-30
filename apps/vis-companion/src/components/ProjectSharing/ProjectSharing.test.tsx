// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { ProjectSharing } from './ProjectSharing';

afterEach(cleanup);

it('grants files separately until restart and stops them without closing history', async () => {
  const host = { ...access(), shared: true, files: false, setFiles: vi.fn().mockResolvedValue(undefined) };
  render(<ProjectSharing access={host} />);
  click('Share files…');
  expect(host.setFiles).not.toHaveBeenCalled();
  expect(screen.getByText(/Bob can read and download/).textContent).toContain('until the gateway restarts');
  click('Share files with Bob');
  await screen.findByText('Stop sharing files');
  expect(host.setFiles).toHaveBeenCalledWith(true);
  click('Stop sharing files');
  await screen.findByText('Share files…');
  expect(host.setFiles).toHaveBeenLastCalledWith(false);
  expect(host.withdraw).not.toHaveBeenCalled();
});

function access() {
  return {
    project: 'Analytics',
    person: 'Bob',
    shared: false,
    files: false,
    setFiles: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
    share: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
    withdraw: vi.fn<() => Promise<void>>().mockResolvedValue(undefined),
  };
}

const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));

function action(name: string) {
  click('Actions for Analytics');
  fireEvent.click(screen.getByRole('menuitem', { name }));
}

it('requires separate actions to manage, grant read access and confirm removal', async () => {
  const host = access();
  render(<ProjectSharing access={host} />);
  expect(screen.queryByText('Share read-only with Bob')).toBeNull();
  action('Manage sharing');
  await screen.findByText('Share read-only with Bob');
  expect(host.share).not.toHaveBeenCalled();
  expect(screen.getByText(/Bob can read the sessions and their history in Analytics/).textContent)
    .toContain('No files, write access, execution or sharing.');
  click('Share read-only with Bob');
  await screen.findByText('Shared read-only with Bob');
  expect(host.share).toHaveBeenCalledTimes(1);
  action('Stop sharing with Bob');
  click('Cancel');
  expect(host.withdraw).not.toHaveBeenCalled();
  expect(screen.queryByText('Confirm stop sharing')).toBeNull();
  action('Stop sharing with Bob');
  click('Confirm stop sharing');
  await screen.findByText('Stopped sharing with Bob');
  expect(host.withdraw).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('Shared read-only with Bob')).toBeNull();
});

it('hides private errors and never reports an unconfirmed change', async () => {
  const host = access();
  const refused = new Error('/private/path');
  host.share.mockRejectedValueOnce(refused);
  host.withdraw.mockRejectedValueOnce(refused);
  render(<ProjectSharing access={host} />);
  action('Manage sharing');
  await screen.findByText('Share read-only with Bob');
  click('Share read-only with Bob');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Stop sharing with Bob')).toBeNull();
  click('Share read-only with Bob');
  await screen.findByText('Shared read-only with Bob');
  action('Stop sharing with Bob');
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
  action('Manage sharing');
  const share = await screen.findByRole('button', { name: 'Share read-only with Bob' });
  fireEvent.click(share);
  fireEvent.click(share);
  expect(host.share).toHaveBeenCalledTimes(1);
  view.rerender(<ProjectSharing access={access()} />);
  await act(async () => finish());
  expect(screen.queryByText('Shared read-only with Bob')).toBeNull();
  expect(screen.queryByText('Stop sharing with Bob')).toBeNull();
  expect(button('Actions for Analytics')).toBeTruthy();
});

it('closes the sharing review and reopens it without sharing', async () => {
  const host = access();
  render(<ProjectSharing access={host} />);
  action('Manage sharing');
  await screen.findByText('Share read-only with Bob');
  click('Cancel');
  expect(screen.queryByText('Share read-only with Bob')).toBeNull();
  action('Manage sharing');
  expect(button('Share read-only with Bob')).toBeEnabled();
  expect(host.share).not.toHaveBeenCalled();
});

it('can stop a session share without granting file access', async () => {
  const host = { ...access(), shared: true };
  render(<ProjectSharing access={host} />);
  expect(screen.getByText('Analytics · Read-only')).toBeVisible();
  expect(screen.getByText('Sessions and history only')).toBeVisible();
  action('Stop sharing with Bob');
  click('Confirm stop sharing');
  await screen.findByText('Stopped sharing with Bob');
  expect(host.withdraw).toHaveBeenCalledOnce();
  expect(host.share).not.toHaveBeenCalled();
});
