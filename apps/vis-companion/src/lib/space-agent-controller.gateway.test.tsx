// @vitest-environment jsdom
import { cleanup, render, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import { SpaceConversation } from '../components/SharedSpaceChat';
import { spaceHistory, writeSpaceMessage } from './identity-chat';
import { SpaceAgents, spaceAgentDirectory } from './space-agent-directory';
import { binary, gateway } from './space-agent-fixture';

// Only the surrounding human chat is simulated. Agent traffic uses two Rust logins.
vi.mock('./identity-chat', async importOriginal => ({
  ...await importOriginal<typeof import('./identity-chat')>(),
  spaceHistory: vi.fn(), writeSpaceMessage: vi.fn(),
}));

it.skipIf(!binary)('attaches, addresses and detaches a session with two logins over HTTP', async () => {
  if (!binary) throw new Error('Missing test binary');
  const io = gateway(binary, 'controller');
  const user = userEvent.setup();
  const lifetime = new AbortController();
  async function frame(name: string) {
    const value = await io.next(name);
    if (typeof value !== 'string' || !value) throw new Error(`Missing ${name}`);
    return value;
  }
  try {
    await io.connect();
    const member = await frame('login');
    const owner = await frame('owner-login');
    const space = await frame('space');
    const audience = await frame('audience');
    const human = await frame('human');
    const room = { id: space, name: 'Team', publish: true };
    const session = 'local-session';
    const title = 'Private notes';
    const transcript = (mine: boolean) => ({ messages: [], more: false, audience, people: [
      { id: human, name: 'Bob', mine }, { id: 'alice', name: 'Alice', mine: !mine },
    ] });
    vi.mocked(spaceHistory).mockResolvedValue(transcript(true));
    const host = { space, audience, subscribe: () => () => {} };
    const directory = await spaceAgentDirectory({ ...host, login: () => owner,
      own: new Map([[session, io.post]]), peers: [] }, lifetime.signal);
    const bob = render(<SpaceAgents.Provider value={directory}>
      <SpaceConversation space={room} shortcuts={{ load: async () => [{ id: session, title }], open: vi.fn() }} />
    </SpaceAgents.Provider>);
    const own = within(bob.container);
    await user.click(await own.findByRole('button', { name: 'My sessions' }));
    await user.click(await own.findByRole('button', { name: `Attach ${title}` }));
    const detach = await own.findByRole('button', { name: `Detach ${title}` });
    const address = own.getByText(/^@Bob\//).textContent;
    if (address !== '@Bob/Planner') throw new Error('Unexpected public agent alias');
    vi.mocked(spaceHistory).mockResolvedValue(transcript(false));
    const peers = await spaceAgentDirectory({ ...host, login: () => member,
      own: new Map(), peers: [io.post] }, lifetime.signal);
    const alice = render(<SpaceAgents.Provider value={peers}><SpaceConversation space={room} /></SpaceAgents.Provider>);
    const chat = within(alice.container);
    await user.type(await chat.findByRole('textbox', { name: 'Message' }), '@Bob/');
    expect(chat.queryByText(title)).toBeNull();
    await user.click(chat.getByRole('option', { name: `${address.slice(1)} · Agent` }));
    await user.type(chat.getByRole('textbox', { name: `Question for ${address}` }), 'Plan it');
    await user.click(chat.getByRole('button', { name: 'Send question' }));
    await chat.findByText('Question accepted.');
    await user.click(detach);
    await own.findByRole('button', { name: `Attach ${title}` });
    const denied = await io.post('discover', { method: 'POST', body: '{}', headers: {
      Authorization: member, 'Content-Type': 'application/json',
    } });
    expect(denied.status).toBe(403);
    expect(writeSpaceMessage).not.toHaveBeenCalled();
    io.disconnect();
    await io.finish();
  } finally {
    cleanup();
    lifetime.abort();
    await io.stop();
  }
}, 60_000);
