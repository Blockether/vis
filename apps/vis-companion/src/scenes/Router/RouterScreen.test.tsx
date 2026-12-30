// @vitest-environment jsdom
// The picker opens in `Modal`, which PORTALS into the document — there is no document
// in the `node` environment. Each case renders the dialog and reads where it landed.
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';

import {
  STORY_FLEET_CLIENT,
  STORY_ROUTER_CLIENT,
  STORY_SESSION,
} from '@/test-data/gateway-data';
import { ProviderRouterDialog } from './RouterScreen';
import accountsFixture from '../../../../../contract/fixtures/provider-accounts.json';
import { GatewayClient } from '@/lib/gateway';
import type { GatewayConn } from '@/lib/types';
import type { ProviderAccount, ProviderReport, RouterProvider } from '@/lib/wire.generated';
import { limitRow, routerModel, routerProvider } from '@/test-wire';

const accounts = accountsFixture.row.accounts as ProviderAccount[];

const noop = () => {};

// THE PICK BELONGS TO ONE SESSION, SO ITS DIALOG STANDS IN THAT SESSION'S PANE.
// Regression, user report: on a wide window the picker was centred on the whole
// application, straddling the session list beside the transcript rather than opening
// in the session whose model it pins.
describe('the model picker stands in the session it pins', () => {
  const openPicker = () => {
    // One picker in the document at a time: a second mount would leave the first
    // dialog in the body these cases read.
    cleanup();
    render(
      <ProviderRouterDialog client={STORY_ROUTER_CLIENT} sid={STORY_SESSION.id} onClose={noop} />,
    );
    return screen.getByRole('dialog', { name: 'Model' });
  };

  it('mounts in the session pane, leaving the desk beside it uncovered', () => {
    const shell = document.createElement('div');
    shell.setAttribute('data-viewport-shell', '');
    const pane = document.createElement('div');
    pane.setAttribute('data-session-surface', '');
    document.body.append(shell, pane);
    try {
      const dialog = openPicker();
      expect(pane.contains(dialog)).toBe(true);
      expect(shell.contains(dialog)).toBe(false);
    } finally {
      shell.remove();
      pane.remove();
    }
  });
});

// Reported: the picker listed signed-out providers that have no model to pick.
describe('the picker lists only signed-in providers', () => {
  it('leaves a signed-out account and every rank out', () => {
    openFleet();
    expect(screen.queryByText('GitHub Copilot')).toBeNull();
    expect(screen.queryByText('(default)')).toBeNull();
    expect(screen.queryByText('(fallback)')).toBeNull();
    expect(screen.getByText('Anthropic')).toBeTruthy();
  });
});

const openFleet = () => {
  cleanup();
  render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={noop} />);
};

// User report: the picker is for models. Quota belongs to the provider settings.
describe('the picker shows no limits', () => {
  it('has no quota mark and no meter, open or closed', () => {
    openFleet();
    const row = screen.getByRole('button', { name: /^OpenAI Codex/ });
    expect(row).not.toHaveTextContent('%');
    fireEvent.click(row);
    expect(screen.queryByRole('meter')).toBeNull();
    expect(screen.queryByText(/% left/)).toBeNull();
  });
});

// User request: a provider out of quota, with no other account, stands last in gray and
// opens the settings.
describe('a provider that cannot run a turn now', () => {
  const HOUR = 3_600_000;
  let gateways = 0;
  const report = (id: string, isExhausted: boolean, resetsIn = HOUR): ProviderReport => ({
    provider_id: id, status: 'ok', fetched_at: Date.now(), static: {},
    dynamic: { limits: [limitRow({
      id: 'w', window: { kind: 'rolling', resets_at: Date.now() + resetsIn },
      presentation: { rank: 0, label: '5h', value: '', summary_text: '', is_exhausted: isExhausted },
    })] },
  });
  const signedIn = { is_authenticated: true, auth_state: 'verified' as const };
  const spent = (over: Partial<RouterProvider> = {}) => routerProvider({
    id: 'anthropic', label: 'Anthropic', models: ['claude-opus-5'], is_default: true,
    status: signedIn, limits: report('anthropic', true), ...over,
  });
  const free = routerProvider({ id: 'zai', label: 'Z.ai', models: ['glm-6'], status: signedIn });
  const account = (name: string, isPrimary: boolean, isExhausted: boolean): ProviderAccount => ({
    account: name, label: name, provider_account: null, is_primary: isPrimary, status: signedIn,
    limits: report('anthropic', isExhausted),
  });

  async function openAnchored(rows: RouterProvider[]) {
    cleanup();
    // The router cache belongs to an address, so each case has its own.
    const client = new GatewayClient({ id: 'spent', url: `https://gw-${++gateways}.example`, token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue(rows);
    const set = vi.spyOn(client, 'setSessionModel').mockResolvedValue(null);
    const onManageProvider = vi.fn();
    const onClose = vi.fn();
    render(<ProviderRouterDialog client={client} sid="s1" pin={{ provider: 'anthropic', model: 'claude-opus-5' }}
      onClose={onClose} onManageProvider={onManageProvider} anchor={document.body} />);
    const rail = await screen.findByRole('navigation', { name: 'Providers' });
    const logos = () => within(rail).getAllByRole('button').filter((button) => button.title !== 'Add provider');
    await waitFor(() => expect(logos()).toHaveLength(rows.length));
    return { rail, set, onManageProvider, onClose, logos };
  }

  it('stands last in gray, and a press opens its settings', async () => {
    const { logos, onManageProvider, onClose } = await openAnchored([spent(), free]);
    expect(logos().map((logo) => logo.getAttribute('aria-label'))).toEqual(['Z.ai', 'Anthropic: Out of quota. Open settings']);
    expect(logos()[1]).toHaveClass('grayscale');
    expect(screen.getByRole('list', { name: 'Z.ai models' })).toBeTruthy();
    fireEvent.click(logos()[1]!);
    expect(onClose).toHaveBeenCalledOnce();
    expect(onManageProvider).toHaveBeenCalledExactlyOnceWith('anthropic');
  });

  it('opens the settings from a search match too, and never picks the model', async () => {
    const { set, onManageProvider } = await openAnchored([spent(), free]);
    fireEvent.change(screen.getByRole('searchbox', { name: 'Search models' }), { target: { value: 'opus' } });
    fireEvent.click(screen.getByRole('button', { name: /Claude Opus 5/ }));
    expect(set).not.toHaveBeenCalled();
    expect(onManageProvider).toHaveBeenCalledWith('anthropic');
  });

  it('stays usable while another account has quota, and grays only the spent account', async () => {
    const accounts = [account('work', true, true), account('home', false, false)];
    const { logos, set, onManageProvider } = await openAnchored([spent({ accounts }), free]);
    expect(logos()[0]).toHaveAccessibleName('Anthropic');
    const list = within(screen.getByRole('list', { name: 'Anthropic models' }));
    fireEvent.click(list.getByTitle('anthropic@home/claude-opus-5'));
    await waitFor(() => expect(set).toHaveBeenCalledWith('s1', 'anthropic', 'claude-opus-5', 'home'));
    fireEvent.click(list.getByTitle('anthropic@work/claude-opus-5: open settings'));
    expect(set).toHaveBeenCalledOnce();
    expect(onManageProvider).toHaveBeenCalledWith('anthropic');
  });

  // Reported: the model in use had no mark. The gateway names the account even when it is the only one.
  it('marks the model in use when its provider has one account', async () => {
    cleanup();
    const client = new GatewayClient({ id: 'one', url: `https://gw-${++gateways}.example`, token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([spent({ limits: undefined, accounts: [account('work', true, false)] })]);
    render(<ProviderRouterDialog client={client} sid="s1" pin={{ provider: 'anthropic', model: 'claude-opus-5', account: 'work' }}
      onClose={noop} anchor={document.body} />);
    const list = within(await screen.findByRole('list', { name: 'Anthropic models' }));
    const row = list.getByRole('button', { pressed: true });
    expect(row).toHaveTextContent('Claude Opus 5');
    // User request: the row itself shows the choice, with no tick beside the name.
    expect(row.querySelector('svg:not([role="img"] svg)')).toBeNull();
  });

  it('is gray when every account is spent, and back after the reset', async () => {
    const all = [account('work', true, true), account('home', false, true)];
    expect((await openAnchored([spent({ accounts: all }), free])).logos()[1]).toHaveClass('grayscale');
    const { logos } = await openAnchored([spent({ limits: report('anthropic', true, -60_000) }), free]);
    expect(logos()[0]).toHaveAccessibleName('Anthropic');
  });

  // User request: the providers were bare logos, and the open one was hard to see.
  it('names each provider with its models, and marks the open one until a search', async () => {
    const other = routerProvider({ id: 'codex', label: 'Codex', models: ['gpt-6', 'gpt-5'], status: signedIn });
    const { logos } = await openAnchored([free, other]);
    expect(logos().map((logo) => logo.textContent)).toEqual(['Z.ai1 model', 'Codex2 models']);
    fireEvent.click(logos()[1]!);
    expect(logos().map((logo) => logo.getAttribute('aria-pressed'))).toEqual(['false', 'true']);
    // The name on the row finds the model too, and the letters it found are marked.
    fireEvent.change(screen.getByRole('searchbox', { name: 'Search models' }), { target: { value: 'gpt-5' } });
    const matches = screen.getByRole('list', { name: 'Matching models' });
    expect([...matches.querySelectorAll('mark')].map((mark) => mark.textContent)).toEqual(['GPT', '5']);
    expect(logos().map((logo) => logo.getAttribute('aria-pressed'))).toEqual(['false', 'false']);
  });

  // Reported: the search covers every provider, but stood over the models of one.
  it('puts the search above the providers and the models', async () => {
    const { rail } = await openAnchored([spent(), free]);
    const search = screen.getByRole('searchbox', { name: 'Search models' });
    expect(search.compareDocumentPosition(rail) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(rail.parentElement).not.toContainElement(search);
  });

  // Reported: GLM 5.4 had no marks, because the catalog does not know it yet.
  it('marks a model without catalog data as one that reads text', async () => {
    await openAnchored([free]);
    const row = screen.getByRole('button', { name: /GLM 6/i });
    expect(within(row).getByRole('img', { name: 'Reads text' })).toBeTruthy();
  });

  // User request: a plus after the providers, as the way to set up one more.
  it('ends the providers with a plus that opens the provider settings', async () => {
    const { rail, onManageProvider, onClose } = await openAnchored([spent(), free]);
    const plus = within(rail).getByRole('button', { name: 'Add provider' });
    expect(within(rail).getAllByRole('button').at(-1)).toBe(plus);
    // Reported: it was as tall as a provider and scrolled away with them.
    expect(plus.parentElement).toBe(rail);
    expect(rail).toHaveClass('border-r', 'border-dialog-edge');
    expect(plus).not.toHaveClass('picker-provider');
    fireEvent.click(plus);
    expect(onClose).toHaveBeenCalledOnce();
    expect(onManageProvider).toHaveBeenCalledExactlyOnceWith(undefined);
  });

  it('has the plus in the dialog too, and none where the settings cannot open', () => {
    cleanup();
    const onManageProvider = vi.fn();
    render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={noop} onManageProvider={onManageProvider} />);
    fireEvent.click(screen.getByRole('button', { name: 'Add provider' }));
    expect(onManageProvider).toHaveBeenCalledExactlyOnceWith(undefined);
    openFleet();
    expect(screen.queryByRole('button', { name: 'Add provider' })).toBeNull();
  });

  // A model order in settings outlives today's quota.
  it('stays a choice in a models setting', async () => {
    cleanup();
    const client = new GatewayClient({ id: 'order', url: 'https://gw.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([spent()]);
    const onChoose = vi.fn(async () => true);
    render(<ProviderRouterDialog client={client} onClose={noop} onChoose={onChoose} />);
    fireEvent.click(await screen.findByText('Anthropic'));
    fireEvent.click(screen.getByText('Claude Opus 5'));
    await waitFor(() => expect(onChoose).toHaveBeenCalledWith({ provider: 'anthropic', model: 'claude-opus-5' }));
  });
});

// Reported: a degraded account said the same message in its row and again in its fold.
describe('a degraded account says what is wrong once', () => {
  it('shows the warning in the row and not again when it opens', () => {
    openFleet();
    fireEvent.click(screen.getByRole('button', { name: /^Google Antigravity/ }));
    expect(screen.getAllByText('Could not check the account limits.')).toHaveLength(1);
    expect(screen.getByRole('button', { name: /Gemini 4 Hydrogen/ })).toBeTruthy();
  });
});

// Reported: a model could be found only by opening each provider in turn.
describe('the model search crosses every signed-in provider', () => {
  it('lists each match with its provider and picks the first on Enter', async () => {
    cleanup();
    const onPicked = vi.fn();
    const onClose = vi.fn();
    render(
      <ProviderRouterDialog
        client={STORY_FLEET_CLIENT}
        sid={STORY_SESSION.id}
        onClose={onClose}
        onPicked={onPicked}
      />,
    );
    const search = screen.getByRole('searchbox', { name: 'Search models' });
    fireEvent.change(search, { target: { value: 'sol mini' } });
    const list = screen.getByRole('list', { name: 'Matching models' });
    expect(list.textContent).toBe('GPT-6.2 Sol MiniOpenAI Codex');
    fireEvent.keyDown(search, { key: 'Enter' });
    await vi.waitFor(() =>
      expect(onPicked).toHaveBeenCalledWith({ provider: 'openai-codex', model: 'gpt-6.2-sol-mini' }),
    );
  });

  // Reported: a pick closed the picker, so the levels had to be set before the model.
  it('stays open after a pick, marks it at once, and closes with its button', async () => {
    const other = routerProvider({ id: 'zai', label: 'Z.ai', models: ['glm-6', 'glm-5'], is_default: true,
      status: { is_authenticated: true, auth_state: 'verified' } });
    cleanup();
    const client = new GatewayClient({ id: 'stay', url: 'https://stay.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([other]);
    const answers: (() => void)[] = [];
    const set = vi.spyOn(client, 'setSessionModel').mockImplementation((_sid, provider, model) =>
      new Promise((resolve) => { answers.push(() => resolve({ provider, model })); }));
    const onClose = vi.fn();
    const onPicked = vi.fn();
    render(<ProviderRouterDialog client={client} sid="s1" pin={{ provider: 'zai', model: 'glm-6' }}
      onClose={onClose} onPicked={onPicked} anchor={document.body} />);
    const list = within(await screen.findByRole('list', { name: 'Z.ai models' }));
    const chosen = () => list.getByRole('button', { pressed: true }).textContent;
    fireEvent.click(list.getByTitle('glm-5'));
    expect(chosen()).toContain('5');
    // A second pick waits for the first, so the session ends on the last one.
    fireEvent.click(list.getByTitle('glm-6'));
    expect(chosen()).toContain('6');
    expect(set).toHaveBeenCalledOnce();
    answers[0]!();
    await waitFor(() => expect(set).toHaveBeenCalledTimes(2));
    answers[1]!();
    await waitFor(() => expect(onPicked).toHaveBeenLastCalledWith({ provider: 'zai', model: 'glm-6' }));
    expect(onClose).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Close model picker' }));
    expect(onClose).toHaveBeenCalledOnce();
  });

  it('stays open and shows the error of a refused pick', async () => {
    cleanup();
    const client = new GatewayClient({ id: 'refuse', url: 'https://refuse.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([routerProvider({ id: 'zai', label: 'Z.ai', models: ['glm-6', 'glm-5'],
      status: { is_authenticated: true, auth_state: 'verified' } })]);
    vi.spyOn(client, 'setSessionModel').mockRejectedValue(new Error('No such model'));
    render(<ProviderRouterDialog client={client} sid="s1" pin={{ provider: 'zai', model: 'glm-6' }} onClose={noop} anchor={document.body} />);
    const list = within(await screen.findByRole('list', { name: 'Z.ai models' }));
    fireEvent.click(list.getByTitle('glm-5'));
    expect(await screen.findByText('No such model')).toBeTruthy();
    expect(list.getByRole('button', { pressed: true })).toHaveTextContent('6');
  });

  it('clears the query on Escape and keeps the picker open', () => {
    cleanup();
    const onClose = vi.fn();
    render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={onClose} />);
    const search = screen.getByRole('searchbox', { name: 'Search models' }) as HTMLInputElement;
    fireEvent.change(search, { target: { value: 'opus' } });
    fireEvent.keyDown(search, { key: 'Escape' });
    expect(search.value).toBe('');
    expect(onClose).not.toHaveBeenCalled();
  });
});

it('uses the session pin supplied by the open transcript without another read', () => {
  const sessionModel = vi.fn(async () => null);
  const client = Object.assign(Object.create(STORY_FLEET_CLIENT) as typeof STORY_FLEET_CLIENT, { sessionModel });
  render(<ProviderRouterDialog client={client} sid={STORY_SESSION.id} onClose={noop} pin={null} />);
  expect(sessionModel).not.toHaveBeenCalled();
});

// A pin may name an account; the subtitle names it by its label as pin text.
describe('the subtitle shows the pin as pin text', () => {
  it('names the account of the pin by its label', async () => {
    cleanup();
    const client = new GatewayClient({ id: 'pin-text', url: 'https://gw.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([routerProvider({ id: accountsFixture.row.id, accounts })]);
    const pin = { provider: 'openai-codex', model: 'gpt-5', account: accountsFixture.row.accounts[0].account };
    render(<ProviderRouterDialog client={client} sid="s1" pin={pin} onClose={noop} />);
    expect(await screen.findByText('openai-codex@work/gpt-5')).toBeTruthy();
  });
});

// Opened from the model button, the picker is a panel standing on that button.
describe('the anchored model picker', () => {
  it('opens as a panel on its button, without Auto or ticks', async () => {
    cleanup();
    const button = document.createElement('button');
    document.body.append(button);
    button.getBoundingClientRect = () => ({ top: 800, bottom: 830, left: 40, right: 200, width: 160, height: 30, x: 40, y: 800, toJSON: () => ({}) });
    render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={noop} pin={null} anchor={button} />);
    const panel = await screen.findByRole('dialog', { name: 'Model' });
    expect(panel.getAttribute('data-slot')).toBe('popover-content');
    expect(screen.getByRole('navigation', { name: 'Providers' })).toBeTruthy();
    expect(screen.queryByText('Auto')).toBeNull();
    button.remove();
  });

  // User report: on an iPhone the picker opened while the keyboard closed, and it stayed
  // far above its button. A move of the button sends no event.
  it('follows its button when the button moves without an event', async () => {
    cleanup();
    const button = document.createElement('button');
    document.body.append(button);
    let top = 400;
    button.getBoundingClientRect = () => new DOMRect(40, top, 160, 30);
    render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={noop} pin={null} anchor={button} />);
    const panel = await screen.findByRole('dialog', { name: 'Model' });
    panel.parentElement!.getBoundingClientRect = () => new DOMRect(0, 0, 440, 900);
    top = 800;
    await waitFor(() => expect(panel.style.getPropertyValue('--menu-bottom')).toBe('106px'));
    button.remove();
  });

  // User report: after a refresh the open picker jumped to the corner of the window.
  // Its button had left the page, and a button outside the page has an empty box.
  it('keeps its place when its button leaves the page', async () => {
    cleanup();
    const button = document.createElement('button');
    document.body.append(button);
    const box = { top: 600, bottom: 630, left: 40, right: 200, width: 160, height: 30, x: 40, y: 600, toJSON: () => ({}) };
    const none = { top: 0, bottom: 0, left: 0, right: 0, width: 0, height: 0, x: 0, y: 0, toJSON: () => ({}) };
    button.getBoundingClientRect = () => (button.isConnected ? box : none);
    render(<ProviderRouterDialog client={STORY_FLEET_CLIENT} sid={STORY_SESSION.id} onClose={noop} pin={null} anchor={button} />);
    const panel = await screen.findByRole('dialog', { name: 'Model' });
    expect(panel.style.getPropertyValue('--menu-left')).toBe('40px');
    button.remove();
    fireEvent(window, new Event('resize'));
    expect(panel.style.getPropertyValue('--menu-left')).toBe('40px');
  });

  // User report: the strongest model was not first, and a row did not say what the model reads.
  it('keeps the gateway order and shows the inputs of each model', async () => {
    cleanup();
    const codex = routerProvider({
      id: 'openai-codex',
      label: 'Codex',
      models: ['gpt-6.3-astra', 'gpt-6-luna'],
      model_details: [
        routerModel({ name: 'gpt-6.3-astra', modalities: { input: ['audio', 'image', 'text'], output: ['text'] } }),
        routerModel({ name: 'gpt-6-luna', modalities: { input: ['image', 'text'], output: ['text'] } }),
      ],
      is_default: true,
      default_model: 'gpt-6-luna',
      status: { is_authenticated: true, auth_state: 'verified' },
    });
    const client = new GatewayClient({ id: 'model-rows', url: 'https://gw.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([codex]);
    const button = document.createElement('button');
    document.body.append(button);
    render(<ProviderRouterDialog client={client} sid="s1" pin={null} onClose={noop} anchor={button} />);
    const rows = within(await screen.findByRole('list', { name: 'Codex models' })).getAllByRole('button');
    expect(rows.map((row) => row.textContent)).toEqual(['GPT-6.3 Astra', 'GPT-6 Luna']);
    expect(within(rows[0]!).getByRole('img', { name: 'Reads text, image, audio' })).toBeTruthy();
    expect(within(rows[1]!).getByRole('img', { name: 'Reads text, image' })).toBeTruthy();
    button.remove();
  });
});

// A provider with several accounts lists one pin per signed-in account.
describe('the picker pins a model on a chosen account', () => {
  const codex = routerProvider({
    id: accountsFixture.row.id,
    label: 'Codex',
    models: ['gpt-5'],
    status: { is_authenticated: true, auth_state: 'verified' },
    accounts: accounts.map((a) => ({ ...a, status: { ...a.status, is_authenticated: true } })),
  });
  const [work, priv] = accountsFixture.row.accounts.map((a) => a.account);

  const openCodex = async (pin: { provider: string; model: string; account?: string } | null) => {
    cleanup();
    const client = new GatewayClient({ id: 'pin-accounts', url: 'https://gw.example', token: 't' } as GatewayConn);
    vi.spyOn(client, 'router').mockResolvedValue([codex]);
    const set = vi.spyOn(client, 'setSessionModel').mockImplementation(async (_s, provider, model, account) => ({ provider, model, account }));
    const onPicked = vi.fn();
    render(<ProviderRouterDialog client={client} sid="s1" pin={pin} onClose={noop} onPicked={onPicked} />);
    fireEvent.click(await screen.findByText('Codex'));
    return { set, onPicked };
  };

  it('sends the account of the row the person picked', async () => {
    const { set } = await openCodex(null);
    expect(screen.getByTitle('openai-codex@work/gpt-5')).toBeTruthy();
    fireEvent.click(screen.getByTitle('openai-codex@private/gpt-5'));
    expect(set).toHaveBeenCalledWith('s1', 'openai-codex', 'gpt-5', priv);
    fireEvent.click(screen.getByTitle('gpt-5'));
    await waitFor(() => expect(set).toHaveBeenLastCalledWith('s1', 'openai-codex', 'gpt-5', undefined));
  });

  it('marks the pinned account and offers no Auto', async () => {
    await openCodex({ provider: 'openai-codex', model: 'gpt-5', account: work });
    const list = within(screen.getByRole('list', { name: 'Codex models' }));
    const pressed = (text: string) => list.getByTitle(text).closest('[aria-pressed]')?.getAttribute('aria-pressed');
    expect(pressed('openai-codex@work/gpt-5')).toBe('true');
    expect(pressed('openai-codex@private/gpt-5')).toBe('false');
    expect(pressed('gpt-5')).toBe('false');
    expect(screen.queryByText('Auto')).toBeNull();
  });
});
