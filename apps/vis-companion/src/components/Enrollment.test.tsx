// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { StrictMode } from 'react';
import { afterEach, expect, it, vi } from 'vitest';

import type { EnrollmentPrompt } from '../lib/enrollment';
import { Enrollment } from './Enrollment';

const code = `vis://applicant#${'ab'.repeat(32)}`;

function invitation() {
  const prompt = {
    mode: 'person', inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 1000,
    join: vi.fn<EnrollmentPrompt['join']>().mockResolvedValue(true),
    dismiss: vi.fn(), pendingQr: vi.fn(() => code),
  } satisfies EnrollmentPrompt;
  return { prompt, onClose: vi.fn() };
}

afterEach(() => {
  cleanup();
  vi.useRealTimers();
});

const button = (name: string) => screen.getByRole('button', { name });

it('lets an older browser finish its first invitation without replacing keys', async () => {
  const props = invitation();
  render(<Enrollment {...props} prompt={{ ...props.prompt, existingIdentity: true, uncertainJoin: true }} />);
  expect(screen.queryByRole('checkbox')).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
  fireEvent.click(button('First time joining?'));
  fireEvent.change(screen.getByRole('textbox'), { target: { value: 'Bob' } });
  await act(async () => { fireEvent.click(button('Join')); });
  expect(props.prompt.join).toHaveBeenCalledExactlyOnceWith({ enroll: true, storeLocally: false, displayName: 'Bob' });
});

it('allows a first name on retry without creating another identity', () => {
  const props = invitation();
  render(<Enrollment {...props} prompt={{ ...props.prompt, existingIdentity: true, displayName: '' }} />);
  expect(screen.queryByRole('checkbox')).toBeNull();
  expect(screen.getByRole('textbox')).toBeVisible();
});

it('joins with the existing identity without asking to create or rename it', async () => {
  const props = invitation();
  render(<Enrollment {...props} prompt={{ ...props.prompt, existingIdentity: true }} />);
  expect(screen.queryByRole('checkbox')).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.getByText(/existing identity/i)).toBeVisible();
  expect(props.prompt.join).not.toHaveBeenCalled();
  await act(async () => { fireEvent.click(button('Join')); });
  expect(props.prompt.join).toHaveBeenCalledExactlyOnceWith({ enroll: true, storeLocally: false });
});

it('separates device pairing and resets local storage consent on replacement', async () => {
  const first = invitation();
  const next = invitation();
  const view = render(<Enrollment {...first} />);
  expect(screen.getByText('Alice')).toBeTruthy();
  expect(screen.getByText('Studio')).toBeTruthy();
  fireEvent.click(button('Join'));
  expect(first.prompt.join).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('checkbox'));
  view.rerender(<Enrollment {...next} />);
  await act(async () => {});
  expect(first.prompt.dismiss).toHaveBeenCalledOnce();
  expect(button('Join').hasAttribute('disabled')).toBe(true);
  fireEvent.click(button('Not now'));
  expect(next.prompt.join).not.toHaveBeenCalled();
  expect(next.prompt.dismiss).toHaveBeenCalledOnce();
  expect(next.onClose).toHaveBeenCalledOnce();
  view.rerender(<Enrollment {...first} prompt={{ ...first.prompt, mode: 'device' }} />);
  expect(screen.queryByRole('checkbox')).toBeNull();
});

it.each(['', '  New name  '])('allows clearing or changing the profile before consent %#', async name => {
  const props = invitation();
  render(<Enrollment {...props} prompt={{ ...props.prompt, displayName: 'Saved name' }} />);
  const field = screen.getByLabelText('Display name (optional)');
  expect(field).toHaveValue('Saved name');
  fireEvent.change(field, { target: { value: 'Bob\u202e' } });
  fireEvent.click(screen.getByRole('checkbox'));
  expect(button('Join')).toBeDisabled();
  fireEvent.change(field, { target: { value: name } });
  expect(props.prompt.join).not.toHaveBeenCalled();
  await act(async () => { fireEvent.click(button('Join')); });
  expect(props.prompt.join).toHaveBeenCalledExactlyOnceWith({
    enroll: true, storeLocally: true, displayName: name.trim() || null,
  });
});

it('keeps keyboard focus and the live region through submission and expiry', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const user = userEvent.setup();
  const props = invitation();
  render(<Enrollment {...props} />);
  const status = screen.queryByRole('status');
  await user.tab();
  await user.keyboard(' ');
  await user.tab();
  expect(document.activeElement).toBe(button('Join'));
  await user.keyboard('{Enter}');
  expect(document.activeElement).toBe(screen.getByRole('heading'));
  expect(screen.getByRole('status')).toBe(status);
  expect(status?.textContent).toContain('Alice');
  expect(screen.getByText(/does not withdraw/)).toBeTruthy();
  await user.tab();
  expect(document.activeElement).toBe(button('Copy return code'));
  await user.keyboard('{Enter}');
  await screen.findByText('Copied');
  expect(await navigator.clipboard.readText()).toBe(code);
  await user.tab();
  expect(document.activeElement).toBe(button('Close'));
  vi.setSystemTime(props.prompt.expiresAt);
  await screen.findByText(/Invitation expired/);
  expect(document.activeElement).toBe(button('Close'));
  expect(screen.getByRole('status')).toBe(status);
  expect(status?.textContent).toContain('expired');
  await user.keyboard('{Enter}');
  expect(props.onClose).toHaveBeenCalledOnce();
});

it('shows only the pending code after consent and removes it at expiry', async () => {
  vi.useFakeTimers();
  const props = invitation();
  render(<StrictMode><Enrollment {...props} /></StrictMode>);
  fireEvent.click(screen.getByRole('checkbox'));
  expect(props.prompt.join).not.toHaveBeenCalled();
  await act(async () => { fireEvent.click(button('Join')); });
  expect(props.prompt.join).toHaveBeenCalledWith({ enroll: true, storeLocally: true });
  expect(screen.getByRole('status').textContent).toContain('Waiting for approval');
  expect(screen.getByRole('img', { name: 'Approval QR code' }).querySelector('path')).toBeTruthy();
  expect(screen.queryByText('Sessions')).toBeNull();
  expect(document.body.innerHTML).not.toContain(code);
  act(() => vi.advanceTimersByTime(1000));
  expect(screen.queryByRole('img')).toBeNull();
  expect(screen.getByRole('status').textContent).toContain('expired');
  expect(props.prompt.dismiss).toHaveBeenCalledOnce();
});

it('ignores a late response after closing the pending request', async () => {
  vi.useFakeTimers();
  let finish!: (ok: boolean) => void;
  const props = invitation();
  props.prompt.join.mockReturnValue(new Promise(resolve => { finish = resolve; }));
  render(<Enrollment {...props} />);
  fireEvent.click(screen.getByRole('checkbox'));
  fireEvent.click(button('Join'));
  expect(screen.getByRole('status').textContent).toContain('Sending');
  fireEvent.click(button('Close'));
  await act(async () => finish(true));
  act(() => vi.advanceTimersByTime(1000));
  expect(screen.queryByRole('img')).toBeNull();
  expect(screen.queryByRole('status')).toBeNull();
});

it('never submits the containing form when accepting or declining', async () => {
  const submit = vi.fn();
  const wrap = (props: ReturnType<typeof invitation>) => (
    <form onSubmit={event => { event.preventDefault(); submit(); }}>
      <Enrollment {...props} />
    </form>
  );
  const view = render(wrap(invitation()));
  fireEvent.click(button('Not now'));
  view.rerender(wrap(invitation()));
  fireEvent.click(screen.getByRole('checkbox'));
  await act(async () => { fireEvent.click(button('Join')); });
  fireEvent.click(button('Close'));
  expect(submit).not.toHaveBeenCalled();
});

it('does not render a code or allow reuse on failure', async () => {
  const props = invitation();
  props.prompt.join.mockResolvedValue(false);
  render(<Enrollment {...props} />);
  fireEvent.click(screen.getByRole('checkbox'));
  await act(async () => { fireEvent.click(button('Join')); });
  expect(screen.getByRole('alert')).toBeTruthy();
  expect(screen.queryByRole('img')).toBeNull();
  expect(screen.queryByRole('button', { name: 'Join' })).toBeNull();
});

it.each(['checkbox', 'Join', 'outside', 'Not now'])('preserves keyboard focus at expiry from %s', target => {
  vi.useFakeTimers();
  render(<><button type="button">outside</button><Enrollment {...invitation()} /></>);
  const consent = screen.getByRole('checkbox');
  if (target === 'Join') fireEvent.click(consent);
  const control = target === 'checkbox' ? consent : button(target);
  control.focus();
  expect(document.activeElement).toBe(control);
  act(() => vi.advanceTimersByTime(1000));
  const removed = target === 'checkbox' || target === 'Join';
  expect(document.activeElement).toBe(removed ? screen.getByRole('heading') : control);
});

it('never renders a device link as an approval code', async () => {
  const props = invitation();
  props.prompt.pendingQr.mockReturnValue('vis://invite/device#invalid');
  render(<Enrollment {...props} />);
  fireEvent.click(screen.getByRole('checkbox'));
  await act(async () => { fireEvent.click(button('Join')); });
  expect(screen.getByRole('alert')).toBeTruthy();
  expect(screen.queryByRole('img')).toBeNull();
});
