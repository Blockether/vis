import { afterEach, expect, it, vi } from 'vitest';
import { referenceSource } from './design-server.ts';

afterEach(() => vi.useRealTimers());

it('shares a cold build and publishes only the latest complete save', async () => {
  vi.useFakeTimers();
  const next = Promise.withResolvers();
  const build = vi.fn().mockResolvedValueOnce('initial').mockReturnValueOnce(next.promise).mockResolvedValue('latest');
  const notify = vi.fn();
  const source = referenceSource(build, notify, error => { throw error; });
  source.change();
  await vi.runAllTimersAsync();
  expect(build).not.toHaveBeenCalled();
  expect(await Promise.all([source.read(), source.read()])).toEqual(['initial', 'initial']);
  expect(build).toHaveBeenCalledTimes(1);
  source.change();
  source.change();
  await vi.runAllTimersAsync();
  expect(build).toHaveBeenCalledTimes(2);
  expect(await source.read()).toBe('initial');
  source.change();
  next.resolve('stale');
  await vi.runAllTimersAsync();
  expect(await source.read()).toBe('latest');
  expect(notify).toHaveBeenCalledTimes(1);
});

it('keeps the previous page after a failed edit and recovers on save', async () => {
  vi.useFakeTimers();
  const build = vi.fn().mockResolvedValueOnce('first').mockRejectedValueOnce(Error('partial edit')).mockResolvedValue('fixed');
  const notify = vi.fn();
  const report = vi.fn();
  const source = referenceSource(build, notify, report);
  expect(await source.read()).toBe('first');
  source.change();
  await vi.runAllTimersAsync();
  expect(report).toHaveBeenCalledOnce();
  expect(notify).not.toHaveBeenCalled();
  expect(await source.read()).toBe('first');
  source.change();
  await vi.runAllTimersAsync();
  expect(notify).toHaveBeenCalledOnce();
  expect(await source.read()).toBe('fixed');
});
