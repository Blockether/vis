// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import gatewaySchema from '../../../../../contract/schema/gateway.json';
import { GatewayClient } from '@/lib/gateway';
import { signedTab } from '@/test-identity';
import { PIN, READER, ROLE } from '@/lib/identity-transport';
import { SessionSubscriptionHub } from '@/lib/subscriptions';
import type { ModelsCatalog, ModelPref, ProviderModel, SessionModel } from '@/lib/wire.generated';
import { mockGateway, reply } from '@/test-gateway';
import { providerReport, sessionRow } from '@/test-wire';
import { SessionScreen } from './SessionScreen';

// The shared mock has no entry for the catalog. Resolve its GET from the contract.
const catalogPath = gatewaySchema['x-vis-routes'].find(
  ({ operations }) => operations.get?.response_schema === 'models_catalog',
)!.path;
const sid = 'bobs-session';
const modelButton = 'Change provider and model';
const qwen = { provider: 'lmstudio', model: 'qwen' };
const gemma = { provider: 'ollama', model: 'gemma' };

function modelRow({ provider, model }: ModelPref): ProviderModel {
  return {
    provider, name: model, label: model, pricing: null, billing: 'local',
    is_reasoning_supported: true, reasoning_options: ['low', 'high'],
    is_tools_supported: true, is_vision_supported: false,
    modalities: { input: ['text'], output: ['text'] }, is_available: true, is_default: false,
    limits: providerReport({}, { provider_id: provider }),
  };
}

const catalog: ModelsCatalog = { models: [modelRow(qwen), modelRow(gemma)], providers: [] };
let close = () => {};
afterEach(() => {
  close();
  vi.unstubAllGlobals();
  for (const key of [PIN, READER, ROLE]) localStorage.removeItem(key);
});

function open(catalogAnswer: () => Response | Promise<Response>, sessionId = sid) {
  const session = {
    ...sessionRow({ id: sessionId, title: "Bob's session" }), model_pref: qwen,
    attach: { epoch: 'test-epoch', cursor: 0 }, queued_turns: [], queue_paused: null,
    transcript: { turns: [], offset: 0, total: 0, has_more: false },
  };
  const saved: SessionModel = { model: { ...gemma, account: 'private-account' }, default: null };
  const gateway = mockGateway({ ...signedTab(), session, setSessionModel: saved });
  const network = globalThis.fetch;
  const read = vi.fn(catalogAnswer);
  vi.stubGlobal('fetch', (input: RequestInfo | URL, init?: RequestInit) => {
    const url = new URL(input instanceof Request ? input.url : String(input), location.origin);
    if (url.pathname === catalogPath && init?.method === 'GET') {
      expect(url.search).toBe('');
      return read();
    }
    return network(input, init);
  });
  localStorage.setItem(PIN, 'a'.repeat(64));
  localStorage.setItem(READER, 'b'.repeat(32));
  localStorage.setItem(ROLE, 'member');
  const client = new GatewayClient({ url: location.origin, label: 'Test gateway' });
  expect(client.isMember).toBe(true);
  const subscriptions = new SessionSubscriptionHub(client);
  const manage = vi.fn();
  const view = render(<SessionScreen client={client} subscriptions={subscriptions} sid={sessionId}
    onBack={() => {}} onOpenSession={() => {}} onManageProviders={manage} />);
  close = () => { view.unmount(); subscriptions.dispose(); };
  return { gateway, manage, read };
}

it('lets a member pick from every provider for this session without using accounts or settings', async () => {
  const { gateway, manage } = open(() => Response.json(catalog));
  await waitFor(() => expect(screen.getByRole('button', { name: modelButton })).toHaveTextContent(/qwen/i));
  fireEvent.click(await screen.findByRole('button', { name: modelButton }));
  const picker = within(await screen.findByRole('dialog', { name: 'Model' }));
  expect(picker.getByRole('button', { name: /qwen.*lmstudio/i })).toBeVisible();
  expect(picker.queryByRole('button', { name: /add provider|settings|account/i })).not.toBeInTheDocument();
  expect(picker.queryByRole('slider')).not.toBeInTheDocument();
  fireEvent.change(picker.getByRole('searchbox', { name: 'Search models' }), { target: { value: 'ollama' } });
  expect(picker.queryByRole('button', { name: /qwen/i })).not.toBeInTheDocument();
  fireEvent.click(picker.getByRole('button', { name: /gemma.*ollama/i }));
  await waitFor(() => expect(screen.queryByRole('dialog', { name: 'Model' })).not.toBeInTheDocument());
  expect(screen.getByRole('button', { name: modelButton })).toHaveTextContent(/gemma/i);
  expect(screen.getByRole('button', { name: modelButton }).title).not.toContain('private-account');
  expect(gateway.to('setSessionModel').map(({ params, body }) => ({ params, body }))).toEqual([
    { params: { sid }, body: gemma },
  ]);
  expect(gateway.to('router')).toEqual([]);
  expect(gateway.to('settings')).toEqual([]);
  expect(gateway.to('setSetting')).toEqual([]);
  expect(manage).not.toHaveBeenCalled();
});

it('keeps the picker hidden until the catalog permits it and when the catalog returns 403', async () => {
  let finish!: (response: Response) => void;
  const answer = new Promise<Response>((resolve) => { finish = resolve; });
  const { gateway, read } = open(() => answer, 'denied-catalog');
  await waitFor(() => expect(read).toHaveBeenCalled());
  expect(screen.queryByRole('button', { name: modelButton })).not.toBeInTheDocument();
  await act(async () => finish(reply(403, catalog)));
  expect(screen.queryByRole('button', { name: modelButton })).not.toBeInTheDocument();
  expect(screen.queryByRole('dialog', { name: 'Model' })).not.toBeInTheDocument();
  expect(gateway.to('router')).toEqual([]);
  expect(gateway.to('setSessionModel')).toEqual([]);
});

// Production picker with a network fixture. Please keep late provider startup covered.
it('finds models after reconnect and hides them after withdrawal', async () => {
  let response = () => Response.json({ providers: [], models: [] });
  const { read } = open(() => response(), 'late-model');
  await waitFor(() => expect(read).toHaveBeenCalled());
  response = () => Response.json(catalog);
  fireEvent(window, new Event('online'));
  expect(await screen.findByRole('button', { name: modelButton })).toBeVisible();
  response = () => new Response(null, { status: 403 });
  fireEvent(window, new Event('focus'));
  await waitFor(() => expect(screen.queryByRole('button', { name: modelButton })).toBeNull());
});

it('refreshes model choice in the foreground without getting focus again', async () => {
  vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] });
  const visibility = vi.spyOn(document, 'visibilityState', 'get').mockReturnValue('visible');
  try {
    let answer = Promise.resolve(reply(403));
    const { read } = open(() => answer, 'model-choice-changed');
    await waitFor(() => expect(read).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: modelButton })).toBeNull();
    let grant!: (response: Response) => void;
    answer = new Promise(resolve => { grant = resolve; });
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(read).toHaveBeenCalledTimes(2);
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(read).toHaveBeenCalledTimes(2);
    await act(async () => grant(Response.json(catalog)));
    fireEvent.click(await screen.findByRole('button', { name: modelButton }));
    expect(screen.getByRole('dialog', { name: 'Model' })).toBeVisible();
    answer = Promise.resolve(reply(403));
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(screen.queryByRole('dialog', { name: 'Model' })).toBeNull();
    expect(screen.queryByRole('button', { name: modelButton })).toBeNull();
    visibility.mockReturnValue('hidden');
    await act(async () => vi.advanceTimersByTimeAsync(60_000));
    expect(read).toHaveBeenCalledTimes(3);
    visibility.mockReturnValue('visible');
    await act(async () => document.dispatchEvent(new Event('visibilitychange')));
    expect(read).toHaveBeenCalledTimes(4);
    close();
    close = () => {};
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(read).toHaveBeenCalledTimes(4);
  } finally {
    visibility.mockRestore();
    vi.useRealTimers();
  }
});

it('does not mark a refused write as selected', async () => {
  const { gateway } = open(() => Response.json(catalog), 'refused-write');
  gateway.answer({ setSessionModel: reply(403) });
  fireEvent.click(await screen.findByRole('button', { name: modelButton }));
  const picker = within(await screen.findByRole('dialog', { name: 'Model' }));
  fireEvent.click(picker.getByRole('button', { name: /gemma.*ollama/i }));
  expect(await picker.findByRole('status')).toHaveTextContent('Could not change the model.');
  expect(picker.getByRole('button', { name: /gemma.*ollama/i })).toHaveAttribute('aria-pressed', 'false');
});
