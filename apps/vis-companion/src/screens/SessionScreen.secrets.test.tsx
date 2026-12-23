// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { act, screen } from '@testing-library/react';

import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import type { SecretInfo } from '../lib/wire.generated';

const secret = (overrides: Partial<SecretInfo> = {}): SecretInfo => ({
  name: 'GITHUB_TOKEN',
  kind: 'github-pat',
  source: 'detected',
  scope: 'session',
  hosts: null,
  created_at: 1_700_000_000_000,
  ...overrides,
});

describe('kept secrets', () => {
  it.each(['request', 'tool'] as const)('keeps %s masking out of the composer', async (origin) => {
    const hub = subscriptionHub();
    renderSessionScreen({ session: sessionFixture(), subscriptions: hub });

    await act(async () =>
      hub.emit({
        type: 'secrets.stored',
        origin,
        secrets: [secret(), secret({ name: 'FROM_CONFIG', source: 'config' })],
      }),
    );

    expect(screen.queryByText(/Secret kept:|GITHUB_TOKEN|FROM_CONFIG/)).toBeNull();
    expect(screen.queryByRole('button', { name: 'Undo' })).toBeNull();
  });
});
