import { describe, expect, it } from 'vitest';

import { bestAddress, isUpgrade, mergeAddresses, normalizeGatewayUrl } from './endpoints';

describe('normalizeGatewayUrl', () => {
  // Regression: the connection form rejected a hostname without a scheme.
  it.each([
    ['gateway.example.com', 'https://gateway.example.com'],
    ['  gateway.example.com/  ', 'https://gateway.example.com'],
    ['10.0.0.5:7890', 'http://10.0.0.5:7890'],
    ['127.0.0.1:7890', 'http://127.0.0.1:7890'],
    ['localhost:7890', 'http://localhost:7890'],
    ['my-mac.local:7890', 'http://my-mac.local:7890'],
    ['my-mac.local', 'http://my-mac.local'],
    ['[::1]:7890', 'http://[::1]:7890'],
    ['gateway.example.com:7890', 'http://gateway.example.com:7890'],
    ['http://gateway.example.com', 'http://gateway.example.com'],
    ['https://10.0.0.5:7890', 'https://10.0.0.5:7890'],
    ['https://gateway.example.com/base', 'https://gateway.example.com/base'],
  ])('normalizes %j to %s', (input, expected) => {
    expect(normalizeGatewayUrl(input)).toBe(expected);
  });

  it.each([
    '',
    '   ',
    'two words',
    'vis://gateway?url=http%3A%2F%2F10.0.0.5%3A7890',
    'ftp://10.0.0.5',
  ])('rejects %j', (input) => {
    expect(normalizeGatewayUrl(input)).toBeNull();
  });
});

// Regression: opening a domain-based pairing link switched to an advertised IP.
describe('gateway address preference', () => {
  const domain = 'https://gateway.example.com';
  const tailnet = 'http://100.64.0.10:7890';
  const lan = 'http://10.0.0.5:7890';
  const loopback = 'http://127.0.0.1:7890';

  it('prefers a public hostname over physical addresses during pairing', () => {
    expect(bestAddress([tailnet, lan, domain])).toBe(domain);
    expect(isUpgrade(tailnet, domain)).toBe(false);
    expect(isUpgrade(lan, domain)).toBe(false);
    expect(isUpgrade(domain, tailnet)).toBe(true);
  });

  it('still prefers the tailnet over LAN and never moves off working loopback', () => {
    expect(bestAddress([lan, tailnet, loopback])).toBe(tailnet);
    expect(isUpgrade(tailnet, lan)).toBe(true);
    expect(isUpgrade(domain, loopback)).toBe(false);
    expect(isUpgrade(tailnet, loopback)).toBe(false);
  });

  // Regression, Blockether/vis#277: the desktop app running on the gateway's own
  // Mac took that Mac's LAN address — where the firewall refused the native
  // binary — while 127.0.0.1 answered the whole time.
  it('puts loopback first for an app on the gateway machine', () => {
    const here = { sameMachine: true };
    expect(bestAddress([lan, tailnet, loopback], here)).toBe(loopback);
    expect(isUpgrade(loopback, lan, here)).toBe(true);
    expect(isUpgrade(loopback, domain, here)).toBe(true);
    expect(isUpgrade(lan, loopback, here)).toBe(false);
  });

  it('leaves loopback last for every other device, and in what is stored', () => {
    expect(bestAddress([lan, loopback])).toBe(lan);
    expect(isUpgrade(loopback, lan)).toBe(false);
    expect(mergeAddresses([loopback, lan])).toEqual([lan, loopback]);
  });
});
