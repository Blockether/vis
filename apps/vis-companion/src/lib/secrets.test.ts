import { describe, expect, it } from 'vitest';

import {
  deletable,
  hostsLabel,
  keptNotice,
  mergeSecrets,
  removedNotice,
  secretFacts,
  secretRow,
  secretRows,
  storedSecrets,
  undoNames,
} from './secrets';
import type { SecretInfo, SseEvent } from './types';

const row = (overrides: Partial<SecretInfo> = {}): SecretInfo => ({
  name: 'GITHUB_TOKEN',
  kind: 'github-pat',
  source: 'detected',
  scope: 'session',
  hosts: null,
  created_at: 1_700_000_000_000,
  ...overrides,
});

describe('secret rows', () => {
  it('reads the fields the app shows and never a value', () => {
    const parsed = secretRow({
      name: 'GITHUB_TOKEN',
      kind: 'github-pat',
      source: 'detected',
      scope: 'global',
      hosts: ['github.com'],
      created_at: 5,
      value: 'ghp_secret',
    });
    expect(parsed).toEqual(row({ scope: 'global', hosts: ['github.com'], created_at: 5 }));
    expect(JSON.stringify(parsed)).not.toContain('ghp_secret');
  });

  it('drops a row it cannot name or place', () => {
    expect(secretRow(null)).toBeNull();
    expect(secretRow({ name: '', source: 'user' })).toBeNull();
    expect(secretRow({ name: 'TOKEN', source: 'elsewhere' })).toBeNull();
    expect(secretRows([{ name: 'A', source: 'user' }, { name: 'B' }])).toHaveLength(1);
  });

  it('carries the rows of a secrets.stored frame and ignores any other frame', () => {
    const event: SseEvent = {
      type: 'secrets.stored',
      origin: 'request',
      secrets: [
        { name: 'GITHUB_TOKEN', kind: 'github-pat', source: 'detected', scope: 'session', hosts: null, created_at: 1 },
      ],
    };
    expect(storedSecrets(event).map((held) => held.name)).toEqual(['GITHUB_TOKEN']);
    expect(storedSecrets({ type: 'turn.started' })).toEqual([]);
  });
});

describe('the kept notice', () => {
  it('names what masking took, with its class', () => {
    expect(keptNotice([row()])).toBe('Secret kept: GITHUB_TOKEN (github-pat)');
    expect(keptNotice([row(), row({ name: 'NPM_TOKEN', kind: 'token' })])).toBe(
      'Secret kept: GITHUB_TOKEN (github-pat), NPM_TOKEN (token)',
    );
    expect(keptNotice([])).toBeNull();
  });

  it('offers an Undo for what the person wrote, and never for configuration', () => {
    const rows = [
      row(),
      row({ name: 'PASTED', source: 'user' }),
      row({ name: 'FROM_CONFIG', source: 'config' }),
      row({ name: 'FROM_EXTENSION', source: 'extension' }),
    ];
    expect(undoNames(rows)).toEqual(['GITHUB_TOKEN', 'PASTED']);
    expect(undoNames([row({ source: 'config' })])).toEqual([]);
  });
});

describe('the panel', () => {
  it('says the class, the scope and the hosts of one row', () => {
    expect(secretFacts(row())).toBe('github-pat · this session · any host');
    expect(secretFacts(row({ scope: 'global', hosts: ['github.com', 'api.github.com'] }))).toBe(
      'github-pat · every session · github.com, api.github.com',
    );
    expect(hostsLabel([])).toBe('no host');
  });

  it('keeps one row per name, the newest first by name', () => {
    const merged = mergeSecrets(
      [row({ name: 'B' }), row({ name: 'A', kind: 'token' })],
      [row({ name: 'A', kind: 'password' }), row({ name: 'C' })],
    );
    expect(merged.map((held) => held.name)).toEqual(['A', 'B', 'C']);
    expect(merged[0].kind).toBe('password');
  });

  it('deletes every stored secret but leaves the configured one', () => {
    expect(deletable('user')).toBe(true);
    expect(deletable('detected')).toBe(true);
    expect(deletable('extension')).toBe(true);
    expect(deletable('config')).toBe(false);
  });

  it('reports a delete, and a name that held nothing', () => {
    expect(removedNotice('GITHUB_TOKEN', true)).toBe('Secret removed: GITHUB_TOKEN');
    expect(removedNotice('GITHUB_TOKEN', false)).toBe('No secret named GITHUB_TOKEN.');
  });
});
