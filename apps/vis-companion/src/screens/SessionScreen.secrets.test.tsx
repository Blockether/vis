// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';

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
        sessionSecrets: async () => [secret()],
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

  it('lists the secrets of the session from the menu, and deletes only the ones it may', async () => {
    const hub = subscriptionHub();
    const deleted: string[] = [];
    renderSessionScreen({
      session: sessionFixture(),
      subscriptions: hub,
      client: {
        sessionSecrets: async () => [
          secret({ name: 'GITHUB_TOKEN', hosts: ['github.com'] }),
          secret({ name: 'DB_PASSWORD', kind: 'password', scope: 'global' }),
          secret({ name: 'FROM_CONFIG', source: 'config' }),
        ],
        deleteSessionSecret: async (_sid: string, name: string) => {
          deleted.push(name);
          return true;
        },
      },
    });

    fireEvent.click(screen.getByRole('button', { name: /^Session actions/ }));
    fireEvent.click(
      within(screen.getByRole('dialog', { name: 'Session actions' })).getByText('Show secrets'),
    );

    const panel = await screen.findByRole('region', { name: 'Secrets this session can use' });
    await within(panel).findByText('GITHUB_TOKEN');
    expect(within(panel).getByText('github-pat · this session · github.com')).toBeInTheDocument();
    expect(within(panel).getByText('password · every session · any host')).toBeInTheDocument();
    // Configuration owns its name: the row has no delete, and the panel keeps saying so.
    expect(within(panel).queryByRole('button', { name: 'Delete secret FROM_CONFIG' })).toBeNull();

    fireEvent.click(within(panel).getByRole('button', { name: 'Delete secret DB_PASSWORD' }));
    await waitFor(() => expect(deleted).toEqual(['DB_PASSWORD']));
    await waitFor(() => expect(within(panel).queryByText('DB_PASSWORD')).toBeNull());
  });
});
