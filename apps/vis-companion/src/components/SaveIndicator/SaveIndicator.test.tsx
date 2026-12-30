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
