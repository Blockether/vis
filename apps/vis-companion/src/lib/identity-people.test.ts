import { expect, it, vi } from 'vitest';
import { captureGatewayTime } from './identity-client-clock';
import type { Call } from './identity-client';

import {
  invitations, people, personal, personalHistory, projectHistory, projects,
  projectSessions, projectShare, removePerson, setPeopleModels,
} from './identity-people';

const bob = 'b'.repeat(64);
const answers = (...replies: unknown[]) => {
  const call = vi.fn(async (_operation: string, _body: unknown): Promise<unknown> => replies.shift());
  return call;
};

it('lists and removes people', async () => {
  const call = answers({ people: [{ human: bob, name: 'Bob', role: 'Member' }] }, { removed: true }, {});
  expect(await people(call)).toEqual([{ human: bob, name: 'Bob', role: 'Member' }]);
  expect(await removePerson(call, bob)).toBe(true);
  expect(call).toHaveBeenLastCalledWith('people/remove', { human: bob });
  expect(await removePerson(call, bob)).toBe(false);
});

it('reads model access only from an eligible member and writes it for the same admission', async () => {
  const admission = 'a'.repeat(64);
  const member = { human: bob, name: 'Bob', role: 'Member' };
  const eligible = { ...member, admission, allow_models: false };
  const call = answers({ people: [eligible, { ...member, admission }, { ...member, allow_models: true },
    { ...member, admission: 'short', allow_models: true }, { ...eligible, role: 'Admin' }] },
  { allowed: true }, { allowed: false }, { allowed: 'false' });
  expect(await people(call)).toEqual([eligible, member, member, member, { ...member, role: 'Admin' }]);
  expect(await setPeopleModels(call, bob, admission, true)).toBe(true);
  expect(call).toHaveBeenLastCalledWith('people/models', { human: bob, admission, allow: true });
  expect(await setPeopleModels(call, bob, admission, false)).toBe(false);
  expect(call).toHaveBeenLastCalledWith('people/models', { human: bob, admission, allow: false });
  await expect(setPeopleModels(call, bob, admission, true)).rejects.toThrow('Invalid reply');
});

it('issues, scans and decides one invitation', async () => {
  const review = { name: 'Bob', human: bob, client: 'c'.repeat(64), request: 'd'.repeat(64), role: 'Member', surface: 'Browser' };
  vi.stubGlobal('location', { origin: 'https://vis.example.com' });
  const page = { address: 'https://vis.example.com', link: 'https://vis.example.com/#/identity', modules: [true, false] };
  const plain = { address: 'http://10.0.0.2:7890', link: null, modules: null };
  const now = Date.now();
  const answer: Call = async (operation, _body, receiveTime) => {
    if (operation === 'invite') {
      receiveTime?.(captureGatewayTime()(String(now)));
      return { pages: [page, plain], expires_at: now + 60_000 };
    }
    return operation === 'invite/scan' ? review : { decided: true };
  };
  const call = vi.fn(answer);
  const access = invitations(call, 'studio');
  const offer = await access.issue();
  expect(offer.pages).toEqual([page, { ...plain, modules: [] }]);
  expect(offer.remainingMs()).toBeGreaterThan(0);
  expect(call).toHaveBeenCalledWith('invite', { page: 'https://vis.example.com' }, expect.any(Function));
  vi.unstubAllGlobals();
  expect(await access.scan('vis://applicant#1')).toEqual(review);
  expect(await access.decide(review.request, false)).toBe(true);
  expect(call).toHaveBeenLastCalledWith('invite/decide', { request: review.request, allow: false });
});

it.each([null, -1, 0, 60_001])('refuses an invitation with a missing or invalid lifetime (%s)', async duration => {
  const now = Date.now();
  vi.stubGlobal('location', { origin: 'https://vis.example.com' });
  try {
    const call: Call = async (_operation, _body, receiveTime) => {
      if (duration !== null) receiveTime?.(captureGatewayTime()(String(now)));
      return { pages: [], expires_at: now + (duration ?? 60_000) };
    };
    await expect(invitations(call, 'gateway').issue()).rejects.toThrow('Invalid reply');
  } finally {
    vi.unstubAllGlobals();
  }
});

it('changes file access independently and checks the reply', async () => {
  const call = answers({ files: true }, { files: false }, {});
  const access = projectShare(call, bob, 'p');
  await access.setFiles(true);
  expect(call).toHaveBeenLastCalledWith('projects/allow-files', { human: bob, project: 'p' });
  await access.setFiles(false);
  expect(call).toHaveBeenLastCalledWith('projects/deny-files', { human: bob, project: 'p' });
  await expect(access.setFiles(false)).rejects.toThrow('Invalid reply');
});

it('shares a project and reads it as a member', async () => {
  const call = answers(
    { projects: [{ id: 'p', name: 'Growth' }], shares: [{ human: bob, project: 'p' }] },
    { projects: [{ id: 'p', name: 'Growth' }] }, { shared: true }, { withdrawn: true }, {},
    { sessions: [{ id: 's', title: null }] }, { messages: [{ turn_id: 't', question: 'Q', answer: null }] },
  );
  expect((await projects(call)).shares).toEqual([{ human: bob, project: 'p', files: false }]);
  expect((await projects(call)).shares).toEqual([]);
  const access = projectShare(call, bob, 'p');
  await access.share();
  expect(call).toHaveBeenLastCalledWith('projects/share', { human: bob, project: 'p' });
  await access.withdraw();
  await expect(access.share()).rejects.toThrow('Invalid reply');
  expect(await projectSessions(call, 'p')).toEqual([{ id: 's', title: null }]);
  expect(await projectHistory(call, 'p', 's')).toEqual([{ turn_id: 't', question: 'Q', answer: null }]);
});

it('reads every page of Personal and refuses a list that changed', async () => {
  const page = (id: string, ...ids: string[]) => ({ id, total: 3, sessions: ids.map(s => ({ id: s, title: s })) });
  const call = answers(page('p', 'a', 'b'), page('p', 'c'));
  expect((await personal(call)).sessions.map(row => row.id)).toEqual(['a', 'b', 'c']);
  expect(call.mock.calls).toEqual([['personal', { offset: 0 }], ['personal', { offset: 2 }]]);
  for (const second of [page('p', 'b'), page('p'), page('other', 'c'), page('p', 'c', 'd')]) {
    await expect(personal(answers(page('p', 'a', 'b'), second))).rejects.toThrow('Invalid reply');
  }
});

it('opens a Personal session', async () => {
  const call = answers({ title: 'Report review', messages: [] });
  expect(await personalHistory(call, 'p', 's')).toEqual({ title: 'Report review', messages: [] });
  expect(call).toHaveBeenLastCalledWith('personal/history', { project: 'p', session: 's' });
});

it('refuses malformed replies', async () => {
  await expect(people(answers({ people: [{ human: 'short', name: 'Bob', role: 'Member' }] }))).rejects.toThrow();
  await expect(people(answers(null))).rejects.toThrow();
  vi.stubGlobal('location', { origin: 'https://vis.example.com' });
  const broken = { address: 'https://vis.example.com', link: 'https://vis.example.com/', modules: ['yes'] };
  await expect(invitations(answers({ pages: [broken], expires_at: 1 }), 'm').issue()).rejects.toThrow('Invalid reply');
  vi.unstubAllGlobals();
  await expect(projects(answers({ projects: [{ id: 'p' }] }))).rejects.toThrow();
});
