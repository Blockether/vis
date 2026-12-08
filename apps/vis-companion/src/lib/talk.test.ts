import { describe, expect, it } from 'vitest';
import { parseTalkLink, talkConnection } from './talk';
import type { GatewayConn } from './types';

describe('parseTalkLink', () => {
  it('reads the machine, the session and the nonce', () => {
    expect(
      parseTalkLink('vis://talk?machine=http%3A%2F%2F10.0.0.5%3A7890&session=s1&at=1500'),
    ).toEqual({ machine: 'http://10.0.0.5:7890', session: 's1', nonce: '1500' });
  });

  it('opens a new session when the link names none', () => {
    expect(parseTalkLink('vis:///talk?at=7')).toEqual({ session: 'new', nonce: '7' });
    expect(parseTalkLink('vis://talk')?.session).toBe('new');
  });

  it.each([
    'vis://share?text=hi',
    'vis://talking?session=s1',
    'https://gateway.example.com/talk',
    '',
  ])('does not claim %j', (input) => {
    expect(parseTalkLink(input)).toBeNull();
  });
});

describe('talkConnection', () => {
  const desk: GatewayConn = { url: 'http://10.0.0.5:7890', token: 't', id: 'gw-desk' };
  const laptop: GatewayConn = {
    url: 'http://127.0.0.1:7890',
    token: 't',
    alts: ['https://gateway.example.com'],
  };

  const conns = [desk, laptop];
  const turn = { session: 'new', nonce: '1' };

  it.each([
    ['http://10.0.0.5:7890/', laptop, desk],
    ['https://gateway.example.com', desk, laptop],
    ['gw-desk', laptop, desk],
    ['http://10.0.0.9:1', laptop, laptop],
  ])('resolves machine %s', (machine, fallback, expected) => {
    expect(talkConnection({ ...turn, machine }, conns, fallback)).toBe(expected);
  });

  it.each([
    [conns, desk],
    [[], null],
  ])('uses the first available connection from %j when the link names no machine', (available, expected) => {
    expect(talkConnection(turn, available, null)).toBe(expected);
  });
});
