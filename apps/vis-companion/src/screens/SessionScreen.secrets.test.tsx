// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';

import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import type { SecretInfo } from '../lib/types';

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
  it('says what masking took and forgets it again on Undo', async () => {
    const hub = subscriptionHub();
    const deleted: string[] = [];
    renderSessionScreen({
      session: sessionFixture(),
      subscriptions: hub,
      client: {
        deleteSessionSecret: async (_sid: string, name: string) => {
          deleted.push(name);
          return true;
        },
      },
    });

    act(() =>
      hub.emit({
        type: 'secrets.stored',
        origin: 'request',
        secrets: [secret(), secret({ name: 'FROM_CONFIG', source: 'config' })],
      }),
    );

    // The notice names what the model now reads as a marker, never the value.
    await screen.findByText('Secret kept: GITHUB_TOKEN (github-pat), FROM_CONFIG (github-pat)');
    fireEvent.click(screen.getByRole('button', { name: 'Undo' }));
    await waitFor(() => expect(deleted).toEqual(['GITHUB_TOKEN']));
    await waitFor(() => expect(screen.queryByText(/Secret kept:/)).toBeNull());
  });
});
