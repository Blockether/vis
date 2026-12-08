import { describe, expect, it } from 'vitest';

import { parsePairing } from './pairing';

describe('parsePairing', () => {
  it.each([
    [
      'a QR pairing link',
      'vis://gateway?url=http%3A%2F%2F100.64.0.10%3A7890&alt=http%3A%2F%2F10.0.0.5%3A7890&token=abc',
    ],
    [
      'a pairing link with spaces and a line break',
      'vis: //gateway?url=http%3A%2F%2F100.64.0.10%3A7890&alt=http%3A%2F%2F10.0.0.5%3A7890&tok\nen=abc',
    ],
  ])('reads %s', (_name, input) => {
    expect(parsePairing(input)).toEqual({
      url: 'http://100.64.0.10:7890',
      token: 'abc',
      label: '100.64.0.10:7890',
      alts: ['http://10.0.0.5:7890'],
    });
  });

  it('accepts a bare gateway URL', () => {
    expect(parsePairing('  http://10.0.0.5:7890  ')).toEqual({
      url: 'http://10.0.0.5:7890',
      label: '10.0.0.5:7890',
    });
  });

  it.each([
    '{"type":"vis-gateway-pairing","url":"http://10.0.0.5:7890"}',
    'not a gateway',
  ])('rejects %j', (input) => {
    expect(parsePairing(input)).toBeNull();
  });
});
