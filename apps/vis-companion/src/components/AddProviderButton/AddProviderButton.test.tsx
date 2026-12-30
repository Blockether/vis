import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import type { ProviderPreset } from '@/lib/wire.generated';
import { AddProviderButton } from '@/components/AddProviderButton/AddProviderButton';
import { type ProviderAuth } from '@/lib/provider-auth';

/**
 * Only the fields the band reads: what the gateway said is addable, what is in
 * flight, and the calls a pick makes. A static render of it runs no effect and no
 * handler, which is exactly what the first two cases ask — what the FIRST paint
 * of this panel puts on screen for a machine with nothing left to add.
 */
const auth = (presets: ProviderPreset[] | null): ProviderAuth =>
  ({
    presets,
    pending: null,
    loadPresets: async () => {},
    addProvider: async () => {},
  }) as unknown as ProviderAuth;

describe('AddProviderButton', () => {
  it('keeps custom providers available after all presets are configured', () => {
    expect(
      renderToStaticMarkup(<AddProviderButton auth={auth([])} isOpen={false} onToggle={() => {}} />),
    ).toContain('More providers');
  });
});
