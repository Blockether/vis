import { describe, expect, it } from 'vitest';

import { secretRow, secretRows } from './secrets';
import type { SecretInfo } from './wire.generated';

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
});
