// @vitest-environment jsdom
import { act, cleanup, render, renderHook, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { useSaveStatus } from '@/lib/ui/use-save-status';

afterEach(() => {
  cleanup();
  vi.useRealTimers();
});

it('keeps the input name stable while announcing its save status', () => {
  render(<FormLabel label="Endpoint" status="dirty"><input /></FormLabel>);
  expect(screen.getByRole('textbox', { name: 'Endpoint' })).toBeVisible();
  expect(screen.getByRole('status', { name: 'Endpoint: Unsaved' })).toBeVisible();
});

it('clears only confirmed saves and never clears a newer change', () => {
  vi.useFakeTimers();
  const { result } = renderHook(useSaveStatus);
  const set = result.current.setStatus;
  expect(result.current.status).toBe('idle');
  act(() => set('saving'));
  act(() => vi.advanceTimersByTime(3000));
  expect(result.current.status).toBe('saving');
  act(() => set('saved'));
  act(() => vi.advanceTimersByTime(1999));
  expect(result.current.status).toBe('saved');
  act(() => set('error'));
  act(() => vi.advanceTimersByTime(3000));
  expect(result.current.status).toBe('error');
  act(() => set('saved'));
  act(() => vi.advanceTimersByTime(2000));
  expect(result.current.status).toBe('idle');
});

it('marks optional fields and unsaved edits without exposing the glyphs as names', () => {
  render(<FormLabel label="Alias" optional status="dirty"><input /></FormLabel>);
  expect(screen.getByRole('textbox', { name: 'Alias (optional)' })).toBeVisible();
  expect(screen.getByTitle('Optional').tagName).toBe('SUP');
  expect(screen.getByTitle('Optional')).toHaveAttribute('aria-hidden', 'true');
  expect(screen.getByRole('status', { name: 'Alias: Unsaved' }).querySelector('.lucide-pencil')).toBeVisible();
});

it('shows a check for two seconds after a confirmed save', () => {
  vi.useFakeTimers();
  const { result } = renderHook(useSaveStatus);
  act(() => result.current.setStatus('saved'));
  const field = () => <FormLabel label="Alias" status={result.current.status}><input /></FormLabel>;
  const view = render(field());
  expect(screen.getByRole('status', { name: 'Alias: Saved' }).querySelector('.lucide-check')).toBeVisible();
  act(() => vi.advanceTimersByTime(2000));
  view.rerender(field());
  expect(screen.queryByRole('status')).toBeNull();
});
