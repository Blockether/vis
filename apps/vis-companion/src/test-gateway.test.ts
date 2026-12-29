import { expect, it } from 'vitest';
import gatewaySchema from '../../../contract/schema/gateway.json';
import { mockGateway, reply, ROUTES } from './test-gateway';

it('names contract routes and keeps private identity routes out of the public contract', () => {
  const served = new Set(gatewaySchema['x-vis-routes'].flatMap(({ path, operations }) =>
    Object.keys(operations).map((method) => `${method.toUpperCase()} ${path}`)));
  const { identityChat, identityCouncil, identityInvite, identityInviteDecide, identityInviteScan, identityPeople, identityPersonal, identityProjects, identityProjectSessions, identitySession, identitySigner, ...published } = ROUTES;
  expect(Object.values(published).filter((route) => !served.has(route))).toEqual([]);
  for (const route of [identityCouncil, identityInvite, identityInviteDecide, identityInviteScan, identityPeople, identityPersonal, identityProjects, identityProjectSessions, identitySession, identitySigner]) {
    expect(served.has(route)).toBe(false);
  }
  expect([...served].some(route => route.startsWith(identityChat.replace(':action', '')))).toBe(false);
});

it('answers by route name and tells what was asked', async () => {
  const gateway = mockGateway({ providerStatus: ({ params }) => params, router: reply(503) });
  const status = await fetch('http://a.example.com/v1/providers/lm%20studio%2F1/status?probe=1');
  expect(await status.json()).toEqual({ 'provider-id': 'lm studio/1' });
  expect(gateway.to('providerStatus')).toMatchObject([{ origin: 'http://a.example.com', query: { probe: '1' } }]);
  expect((await fetch('http://a.example.com/v1/router')).status).toBe(503);
  expect((await fetch('http://a.example.com/v1/settings')).status).toBe(404);
});
