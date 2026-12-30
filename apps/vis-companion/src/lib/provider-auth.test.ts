import { describe, expect, it } from 'vitest';
import type { RouterProvider } from '@/lib/wire.generated';
import { routerProvider } from '@/test-wire';
import { unscopedMessage } from './provider-auth';

const provider = (id: string): RouterProvider =>
  routerProvider({ id, label: id.toUpperCase(), models: ['m1'] });

describe('unscopedMessage', () => {
  const rows = [provider('anthropic'), provider('zai-coding-plan')];

  it('keeps a fleet-wide message at the panel level', () => {
    const message = { text: 'Gateway unreachable.', providerId: null };
    expect(unscopedMessage(message, rows)).toBe(message);
  });

  it('hands a provider message to that provider instead', () => {
    expect(unscopedMessage({ text: 'Signed out.', providerId: 'anthropic' }, rows)).toBeNull();
  });

  it('never swallows a message whose provider is not on screen', () => {
    const message = { text: 'Removed OLLAMA.', providerId: 'ollama' };
    expect(unscopedMessage(message, rows)).toBe(message);
    expect(unscopedMessage(message, null)).toBe(message);
  });
});
