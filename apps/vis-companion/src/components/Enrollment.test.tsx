// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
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

it('never renders a device link as an approval code', async () => {
  const props = invitation();
  props.prompt.pendingQr.mockReturnValue('vis://invite/device#invalid');
  render(<Enrollment {...props} />);
  fireEvent.click(screen.getByRole('checkbox'));
  await act(async () => { fireEvent.click(button('Join')); });
  expect(screen.getByRole('alert')).toBeTruthy();
  expect(screen.queryByRole('img')).toBeNull();
});
