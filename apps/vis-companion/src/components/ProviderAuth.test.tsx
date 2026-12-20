// @vitest-environment jsdom
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter-color.svg';
import ollama from '@lobehub/icons-static-svg/icons/ollama.svg';
import mistralColor from '@lobehub/icons-static-svg/icons/mistral-color.svg';
import {
  act,
  cleanup,
  fireEvent,
  render,
  renderHook,
  screen,
  waitFor,
  within,
} from '@testing-library/react';
import { useState } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { AuthFlow, ProviderLimits, ProviderPreset, RouterProvider } from '../lib/types';
import { GatewayClient } from '../lib/gateway';
import {
  AddProviderButton,
  AddProviderPicker,
  ProviderNotice,
  ProviderLimitMeters,
  ProviderRows,
} from './ProviderAuth';
import {
  isProviderAuthed,
  providerLimitsLine,
  providerThinkingChoices,
  providerStatusMark,
  unscopedMessage,
  useProviderFleet,
  type ProviderAuth,
} from './provider-auth';
import { CircleAlertIcon, CircleCheckIcon, CircleDashedIcon, CircleXIcon } from './icons';

afterEach(cleanup);

const preset = (id: string): ProviderPreset => ({
  id,
  label: id.toUpperCase(),
  auth_kind: 'oauth',
  is_local: false,
  models: [],
});

const provider = (id: string): RouterProvider => ({
  id,
  is_managed: false,
  label: id.toUpperCase(),
  models: ['m1'],
  is_default: false,
  default_model: null,
  is_fallback: false,
  fallback_model: null,
});

/**
 * Only the fields the band reads: what the gateway said is addable, what is in
 * flight, and the calls a pick makes. A static render of it runs no effect and no
 * handler, which is exactly what the first two cases ask — what the FIRST paint
 * of this panel puts on screen for a machine with nothing left to add.
 */
const auth = (presets: ProviderPreset[] | null): ProviderAuth =>
  ({
    presets,
    pending: null,
    loadPresets: async () => {},
    addProvider: async () => {},
  }) as unknown as ProviderAuth;

/** The fields a notice reads: the two banners and the flow, nothing else. */
const state = (fields: Partial<ProviderAuth>): ProviderAuth =>
  ({
    err: null,
    note: null,
    flow: null,
    pending: null,
    apiKey: '',
    fieldValues: {},
    redirectUrl: '',
    setApiKey: () => {},
    setFieldValue: () => {},
    setRedirectUrl: () => {},
    finishApiKey: async () => {},
    finishPkce: async () => {},
    cancelFlow: async () => {},
    sameAccount: null,
    answerSameAccount: async () => {},
    openSignInPage: () => {},
    ...fields,
  }) as unknown as ProviderAuth;

const apiKeyFlow = (providerId: string): AuthFlow => ({
  flow_id: 'f1',
  provider_id: providerId,
  kind: 'api-key',
  instructions: ['Z.ai (Coding Plan) requires a static API key.'],
});

/**
 * The panel's own wiring, as the two pieces see it: the verb draws a mark and
 * nothing else, and the band it opens is mounted around it by the panel.
 */
function AddProviderBand({ state }: { state: ProviderAuth }) {
  const [isOpen, setIsOpen] = useState(false);
  return (
    <>
      <AddProviderButton auth={state} isOpen={isOpen} onToggle={() => setIsOpen((open) => !open)} />
      {isOpen && <AddProviderPicker auth={state} onClose={() => setIsOpen(false)} />}
    </>
  );
}

describe('AddProviderButton', () => {
  it('keeps custom providers available after all presets are configured', () => {
    expect(
      renderToStaticMarkup(<AddProviderButton auth={auth([])} isOpen={false} onToggle={() => {}} />),
    ).toContain('More providers');
  });

});

// Reported over a screenshot of the settings dialog: the picker was a sheet
// standing on the very dialog it had been opened from. It is a band of the
// Providers panel now — opened and closed by the one verb, with no dialog of its
// own, and a local runtime asks for its address in that same band.
describe('AddProviderPicker', () => {
  it('adds a preset on the spot and closes the band behind it', async () => {
    const added: string[] = [];
    const state = {
      ...auth([preset('mistral')]),
      addProvider: async (chosen: ProviderPreset) => {
        added.push(chosen.id);
      },
    } as unknown as ProviderAuth;
    render(<AddProviderBand state={state} />);
    fireEvent.click(screen.getByRole('button', { name: 'Add a provider' }));
    fireEvent.click(screen.getByText('MISTRAL'));

    await waitFor(() => expect(added).toEqual(['mistral']));
    await waitFor(() => expect(screen.queryByText('MISTRAL')).toBeNull());
  });
});

// Reported: the Providers screen painted "Z.ai (Coding Plan): signed out." and
// the whole "Finish sign-in" API-key form ABOVE the provider list, so a status
// and a key prompt belonging to one provider floated outside every provider.
describe('ProviderNotice', () => {
  it('paints the running sign-in inside the provider the flow belongs to', () => {
    const html = renderToStaticMarkup(
      <ProviderNotice
        auth={state({ flow: apiKeyFlow('zai-coding-plan') })}
        provider={provider('zai-coding-plan')}
      />,
    );
    expect(html).toContain('Finish sign-in');
    expect(html).toContain('API key');
  });

  it('asks for the extra fields of an api-key flow and keeps each value by id', () => {
    const typed: [string, string][] = [];
    render(
      <ProviderNotice
        auth={state({
          flow: {
            ...apiKeyFlow('alibaba-coding-plan'),
            instructions: ['Enter the API key.', 'Optional: an AccessKey pair reads the quota.'],
            fields: [
              { id: 'access_key_id', label: 'AccessKey ID', secret: false, optional: true },
              { id: 'access_key_secret', label: 'AccessKey Secret', secret: true, optional: true },
            ],
          },
          setFieldValue: (id: string, value: string) => typed.push([id, value]),
        })}
        provider={provider('alibaba-coding-plan')}
      />,
    );
    expect(screen.getByLabelText('AccessKey Secret (optional)').getAttribute('type')).toBe('password');
    expect(screen.getByText('Optional: an AccessKey pair reads the quota.')).toBeTruthy();
    fireEvent.change(screen.getByLabelText('AccessKey ID (optional)'), {
      target: { value: 'LTAI-test' },
    });
    expect(typed).toEqual([['access_key_id', 'LTAI-test']]);
  });

  it('says nothing in the other providers while one of them is signing in', () => {
    const html = renderToStaticMarkup(
      <ProviderNotice
        auth={state({ flow: apiKeyFlow('zai-coding-plan') })}
        provider={provider('anthropic')}
      />,
    );
    expect(html).toBe('');
  });
});

describe('unscopedMessage', () => {
  const rows = [provider('anthropic'), provider('zai-coding-plan')];

  it('keeps a fleet-wide message at the panel level', () => {
    const message = { text: 'Gateway unreachable.', providerId: null };
    expect(unscopedMessage(message, rows)).toBe(message);
  });

  it('hands a provider message to that provider instead', () => {
    expect(unscopedMessage({ text: 'Signed out.', providerId: 'anthropic' }, rows)).toBeNull();
  });

  it('never swallows a message whose provider is not on screen', () => {
    const message = { text: 'Removed OLLAMA.', providerId: 'ollama' };
    expect(unscopedMessage(message, rows)).toBe(message);
    expect(unscopedMessage(message, null)).toBe(message);
  });
});

describe('provider authentication verdict', () => {
  it('paints only a live-confirmed credential green', () => {
    const verified = provider('openrouter');
    verified.status = { is_authenticated: true, auth_state: 'verified', source: 'config' };
    verified.limits = { status: 'ok', dynamic: { limits: [] } };

    expect(isProviderAuthed(verified)).toBe(true);
    expect(providerStatusMark(verified)).toEqual({
      Mark: CircleCheckIcon,
      tone: 'text-ok',
      label: 'Authentication verified',
    });
  });

  it('paints a live credential rejection red instead of signed in', () => {
    const rejected = provider('zai-coding-plan');
    rejected.status = {
      is_authenticated: false,
      auth_state: 'rejected',
      source: 'config',
      error: 'Z.ai (Coding Plan) rejected the current API key.',
    };
    rejected.limits = {
      status: 'unauthenticated',
      dynamic: { limits: [], note: 'Z.ai (Coding Plan) rejected the current API key.' },
    };

    expect(isProviderAuthed(rejected)).toBe(false);
    expect(providerStatusMark(rejected)).toEqual({
      Mark: CircleXIcon,
      tone: 'text-err',
      label: 'Authentication rejected',
    });
  });

  it('paints a transient limits failure yellow while keeping the provider usable', () => {
    const degraded = provider('openrouter');
    degraded.status = {
      is_authenticated: true,
      auth_state: 'degraded',
      warning: 'Limits are temporarily unavailable.',
    };
    degraded.limits = {
      status: 'error',
      dynamic: { limits: [], note: 'Limits are temporarily unavailable.' },
    };

    expect(isProviderAuthed(degraded)).toBe(true);
    expect(providerStatusMark(degraded)).toEqual({
      Mark: CircleAlertIcon,
      tone: 'text-warn',
      label: 'Live check unavailable',
    });
  });

  it('paints a saved but unverified key as a neutral dashed ring', () => {
    const unverified = provider('openai');
    unverified.status = { is_authenticated: true, auth_state: 'unverified', source: 'config' };

    expect(isProviderAuthed(unverified)).toBe(true);
    expect(providerStatusMark(unverified)).toEqual({
      Mark: CircleDashedIcon,
      tone: 'text-dialog-hint',
      label: 'Saved, not verified',
    });
  });
});

describe('live provider authentication', () => {
  it('updates an open view when sign-in expires and when another device reconnects', async () => {
    const connected: RouterProvider = {
      ...provider('anthropic-coding-plan'),
      status: { is_authenticated: true, auth_state: 'verified' },
    };
    let receive: ((id: string, limits: ProviderLimits) => void) | undefined;
    const client = {
      cachedRouter: () => null,
      router: async () => [connected],
      onProviderLimits: (listener: typeof receive) => {
        receive = listener;
        return () => {
          receive = undefined;
        };
      },
    } as unknown as GatewayClient;
    const { result } = renderHook(() => useProviderFleet(client));
    await waitFor(() => expect(result.current.providers).toEqual([connected]));
    act(() => {
      receive?.(connected.id, {
        status: 'unauthenticated',
        dynamic: { limits: [], note: 'Select Connect to sign in again.' },
      });
    });
    expect(result.current.providers?.[0].status).toMatchObject({
      is_authenticated: false,
      auth_state: 'rejected',
      error: 'Select Connect to sign in again.',
    });
    act(() => receive?.(connected.id, { status: 'ok', dynamic: { limits: [] } }));
    expect(result.current.providers?.[0].status).toMatchObject({
      is_authenticated: true,
      auth_state: 'verified',
    });
    expect(result.current.providers?.[0].status?.error).toBeUndefined();
  });

  it('keeps newer Alibaba readings through a late response and a failed refresh', async () => {
    const row = provider('alibaba-token-plan');
    const good = { status: 'ok', fetched_at: 2000, dynamic: { limits: [{ id: '5h', used: 40 }] } };
    const router = vi.fn(async () => [{ ...row, limits: good }]);
    const client = { cachedRouter: () => null, router, onProviderLimits: () => () => {} } as unknown as GatewayClient;
    const { result } = renderHook(() => useProviderFleet(client));
    await waitFor(() => expect(result.current.providers?.[0].limits).toEqual(good));
    router.mockResolvedValueOnce([{ ...row, limits: { ...good, fetched_at: 1000 } }]);
    await act(() => result.current.reload());
    expect(result.current.providers?.[0].limits).toEqual(good);
    router.mockResolvedValueOnce([{ ...row, limits: { status: 'error', fetched_at: 3000, dynamic: { limits: [] } } }]);
    await act(() => result.current.reload());
    expect(result.current.providers?.[0].limits?.dynamic?.limits).toEqual(good.dynamic.limits);
    expect(result.current.providers?.[0].limits?.dynamic?.note).toMatch(/last known/);
  });

  // #393: a provider that an extension registers on reload shows in an open list
  // at once, from the one read the client makes after the reload.
  it('paints the fleet that the client read after an extension reload', async () => {
    const fleet = [provider('anthropic'), provider('token-provider')];
    vi.stubGlobal(
      'fetch',
      vi.fn(() =>
        Promise.resolve(
          new Response(JSON.stringify({ providers: fleet }), {
            headers: { 'Content-Type': 'application/json' },
          }),
        ),
      ),
    );
    const gateway = new GatewayClient({ url: 'http://gateway.example.com:7890' });
    const router = vi.fn(async () => [provider('anthropic')]);
    const client = {
      base: gateway.base,
      cachedRouter: () => null,
      router,
      onProviderLimits: () => () => {},
    } as unknown as GatewayClient;
    const { result, unmount } = renderHook(() => useProviderFleet(client));
    await waitFor(() => expect(result.current.providers?.map((row) => row.id)).toEqual(['anthropic']));

    act(() => gateway.extensionsReloaded());
    await waitFor(() =>
      expect(result.current.providers?.map((row) => row.id)).toEqual(['anthropic', 'token-provider']),
    );
    expect(router).toHaveBeenCalledTimes(1);
    unmount();
    vi.unstubAllGlobals();
  });
});

// A provider stays compact until its chevron disclosure is opened.
describe('ProviderRows', () => {
  const signedIn = (fields: Partial<RouterProvider> = {}): RouterProvider => ({
    ...provider('github-copilot'),
    status: { is_authenticated: true, auth_state: 'verified', label: 'signed-in session' },
    ...fields,
  });

  it('uses the brand mark for configured providers and available presets', () => {
    const rows = ['zai-coding-plan', 'openrouter'].map((id) => signedIn({ id, label: id }));
    const { container } = render(
      <>
        <ProviderRows auth={state({ providers: rows })} />
        <AddProviderPicker auth={auth([preset('zai'), preset('ollama'), preset('mistral')])} onClose={() => {}} />
      </>,
    );
    const marks = Array.from(container.querySelectorAll('img'));
    expect(marks.map((mark) => mark.getAttribute('src'))).toEqual([openrouter, mistralColor]);
    const masks = Array.from(container.querySelectorAll<HTMLElement>('.bg-current'), mark => mark.style.maskImage);
    expect(masks).toEqual([zai, zai, ollama].map(url => expect.stringContaining(url)));
    for (const mark of marks) {
      expect(mark.style.backgroundColor).toBe('');
      expect(mark.style.mask).toBe('');
    }
  });

  it.each([null, 'auth:complete'])(
    'can reconnect an OAuth account unless busy (%s)',
    (pending) => {
      const row = signedIn({ auth_kind: 'oauth' });
      const signIn = vi.fn(async () => {});
      render(<ProviderRows auth={state({ providers: [row], pending, signIn })} />);
      fireEvent.click(screen.getByRole('button', { name: 'Reconnect' }));
      if (pending) expect(signIn).not.toHaveBeenCalled();
      else expect(signIn).toHaveBeenCalledExactlyOnceWith(row);
    },
  );

  it.each([
    ['available', 'Connect the Alibaba Cloud account'],
    ['linked', 'Disconnect the Alibaba Cloud account'],
  ] as const)('offers the Alibaba Cloud sign-in of a %s console', (cloud, name) => {
    const row = signedIn({
      id: 'alibaba-coding-plan',
      auth_kind: 'api-key',
      status: { is_authenticated: true, auth_state: 'verified', console: cloud },
    });
    const signIn = vi.fn(async () => {});
    const disconnectConsole = vi.fn(async () => {});
    render(<ProviderRows auth={state({ providers: [row], signIn, disconnectConsole })} />);
    fireEvent.click(screen.getByRole('button', { name }));
    if (cloud === 'linked') {
      expect(disconnectConsole).toHaveBeenCalledExactlyOnceWith(row);
      expect(signIn).not.toHaveBeenCalled();
    } else {
      expect(signIn).toHaveBeenCalledExactlyOnceWith(row, 'console');
      expect(disconnectConsole).not.toHaveBeenCalled();
    }
  });

  it('offers no Alibaba Cloud sign-in without a console', () => {
    render(<ProviderRows auth={state({ providers: [signedIn({ auth_kind: 'api-key' })] })} />);
    expect(screen.queryByRole('button', { name: /Alibaba Cloud/ })).toBeNull();
  });

  it.each(['api-key', 'none', 'command'] as const)(
    'does not offer OAuth reconnection for %s credentials',
    (auth_kind) => {
      render(<ProviderRows auth={state({ providers: [signedIn({ auth_kind })] })} />);
      expect(screen.queryByRole('button', { name: 'Reconnect' })).toBeNull();
    },
  );

  it('does not offer a limits panel for unlimited credits alone', () => {
    const account = signedIn({ limits: {
      status: 'ok', dynamic: { limits: [{ id: 'credits', label: 'Credits', is_unlimited: true }] },
    } as ProviderLimits });
    render(<ProviderRows auth={state({ providers: [account] })} />);
    const row = screen.getByText(account.label).closest('[data-row-surface]');
    expect(row).not.toHaveAttribute('aria-expanded');
    fireEvent.click(screen.getByText(account.label));
    expect(screen.queryByText('Limits')).toBeNull();
  });

  it.each([null, 'status:github-copilot', 'auth:complete'])(
    'keeps row refresh read-only and ignores it while busy (%s)',
    (pending) => {
      const asked: string[] = [];
      render(
        <ProviderRows
          auth={state({
            providers: [signedIn()],
            pending,
            recheck: async (providerId) => {
              asked.push(providerId);
            },
          })}
        />,
      );
      fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
      expect(asked).toEqual(pending ? [] : ['github-copilot']);
      expect(
        screen.getByRole('button', { name: /^GITHUB-COPILOT/i, expanded: false }),
      ).toBeVisible();
    },
  );

  it('sets the default thinking level of a provider from its row menu', async () => {
    const saved: [string, string, string | null][] = [];
    render(
      <ProviderRows
        auth={state({
          providers: [signedIn({ reasoning_level: 'deep' })],
          simplifiedThinking: true,
          setThinking: async (row, setting, value) => {
            saved.push([row.id, setting, value]);
          },
        })}
      />,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Thinking level' }));
    const menu = within(await screen.findByRole('dialog', { name: 'Thinking on GITHUB-COPILOT' }));
    expect(menu.getByText('in use')).toBeVisible();
    fireEvent.click(menu.getByRole('button', { name: /quick/ }));
    expect(saved).toEqual([['github-copilot', 'reasoning_level', 'quick']]);
    fireEvent.click(screen.getByRole('button', { name: 'Thinking level' }));
    fireEvent.click(
      within(await screen.findByRole('dialog', { name: 'Thinking on GITHUB-COPILOT' })).getByRole(
        'button',
        { name: /Use the built-in level/ },
      ),
    );
    expect(saved[1]).toEqual(['github-copilot', 'reasoning_level', null]);
  });

  it('lists exact rungs as the thinking default only when simplified modes are off', () => {
    const row = signedIn({
      reasoning_effort: 'xhigh',
      model_details: [
        {
          name: 'gpt-5',
          is_reasoning_effort_configurable: true,
          verbosity_style: null,
          reasoning_effort_options: ['low', 'high', 'xhigh'],
        },
      ],
    });
    expect(providerThinkingChoices(row, false)).toEqual({
      setting: 'reasoning_effort',
      choices: ['low', 'high', 'xhigh'],
      current: 'xhigh',
    });
    expect(providerThinkingChoices(row, true)).toEqual({
      setting: 'reasoning_level',
      choices: ['quick', 'balanced', 'deep'],
      current: null,
    });
  });
  it('ranks no provider over another: a model priority decides routing', () => {
    const html = renderToStaticMarkup(
      <ProviderRows
        auth={state({
          providers: [signedIn({ is_default: true, default_model: 'gpt-5' })],
        })}
      />,
    );
    expect(html).not.toContain('Make default');
    expect(html).not.toContain('Make fallback');
    expect(html).not.toContain('(default)');
    expect(html).not.toContain('gpt-5');
  });

  it('offers the account verbs in order', async () => {
    render(<ProviderRows auth={state({ providers: [signedIn()] })} />);
    fireEvent.click(screen.getByRole('button', { name: 'Actions for GITHUB-COPILOT' }));
    const menu = within(await screen.findByRole('dialog', { name: 'GITHUB-COPILOT actions' }));
    expect(menu.getAllByRole('button').map((verb) => verb.textContent)).toEqual([
      'Refresh',
      'Thinking level',
      'Remove',
    ]);
  });

  it.each(['verified', 'unverified', 'rejected', 'degraded'] as const)(
    'hides removal for an extension-managed provider with %s authentication',
    (auth_state) => {
      const row = {
        ...provider('extension-owned'),
        is_managed: true,
        status: { is_authenticated: auth_state !== 'rejected', auth_state },
      };
      render(<ProviderRows auth={state({ providers: [row] })} />);
      expect(screen.queryByRole('button', { name: 'Remove' })).toBeNull();
      expect(screen.getByRole('button', { name: 'Thinking level' })).toBeVisible();
    },
  );

  it('drops an open removal confirmation when the provider becomes extension-managed', () => {
    const row = { ...provider('anthropic'), is_managed: false };
    const view = render(<ProviderRows auth={state({ providers: [row] })} />);
    fireEvent.click(screen.getByRole('button', { name: 'Remove' }));
    expect(screen.getByRole('group', { name: 'Remove ANTHROPIC?' })).toBeVisible();
    view.rerender(<ProviderRows auth={state({ providers: [{ ...row, is_managed: true }] })} />);
    expect(screen.queryByRole('group', { name: 'Remove ANTHROPIC?' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Remove' })).toBeNull();
  });

  it('keeps removal as the row’s last verb, and asks inside the row before it destroys', () => {
    const removed: RouterProvider[] = [];
    const row = { ...provider('anthropic'), is_managed: false };
    render(
      <ProviderRows
        auth={state({
          providers: [row],
          removeProvider: async (provider) => {
            removed.push(provider);
          },
        })}
      />,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Remove' }));
    expect(screen.getByRole('group', { name: 'Remove ANTHROPIC?' })).toBeVisible();
    expect(removed).toEqual([]);
    fireEvent.click(screen.getByRole('button', { name: 'Yes, remove' }));
    expect(removed).toEqual([row]);
  });
});

describe('providerLimitsLine', () => {
  // The gateway puts the metered quota before the unlimited quotas.
  const row = { scope: 'account', kind: 'requests', precision: 'exact', source: 'provider-api' };
  const copilot = (): RouterProvider => ({
    ...provider('github-copilot'),
    status: { is_authenticated: true, auth_state: 'verified', label: 'signed-in session' },
    limits: {
      status: 'ok',
      dynamic: {
        quota_mark: '20%',
        limits: [
          {
            ...row,
            id: 'premium_interactions',
            label: 'Premium interactions',
            is_unlimited: false,
            used: 150,
            limit: 1500,
            remaining: 1350,
            presentation: {
              rank: 0, label: 'Premium interactions', value: '20% left',
              summary_text: 'Premium interactions 80% used', percent_left: 20, is_exhausted: false,
            },
          },
          { ...row, id: 'chat', label: 'Chat', is_unlimited: true,
            presentation: { rank: 1, label: 'Chat', value: 'unlimited',
              summary_text: 'Chat unlimited', is_exhausted: false } },
          { ...row, id: 'completions', label: 'Completions', is_unlimited: true },
        ],
      },
    } as ProviderLimits,
  });

  it('shows the reported quota number even without gateway presentation', () => {
    const legacy = {
      ...copilot(),
      limits: { dynamic: { limits: [
        { id: 'codex-5h', label: 'Codex 5h quota (%)', kind: 'rate', limit: 100, remaining: 45 },
      ] } },
    };
    expect(providerLimitsLine(legacy)).toBe('Codex 5h quota (%) 45% left');
    const meters = render(<ProviderLimitMeters provider={legacy} now={0} />);
    expect(screen.getByText('45% left')).toBeVisible();
    expect(screen.queryByRole('meter')).not.toBeInTheDocument();
    meters.unmount();
    render(<ProviderRows auth={state({ providers: [legacy] })} />);
    expect(screen.getByText('45% left')).toBeVisible();
  });

  it('shows short legacy notes, including on rows that also report a number', () => {
    const legacy = {
      ...copilot(),
      limits: { dynamic: { limits: [
        { label: 'Weekly', remaining: 3, limit: 10, note: ' Ready after reset ' },
        { label: 'Daily', note: 'No cap' },
        { label: 'Other', note: 'The provider could not read this quota window.' },
      ] } },
    };
    expect(providerLimitsLine(legacy)).toBe('Weekly 3/10 left · Ready after reset · Daily No cap');
    render(<ProviderLimitMeters provider={legacy} now={0} />);
    expect(screen.getByText('3/10 left · Ready after reset')).toBeVisible();
    expect(screen.getByText('No cap')).toBeVisible();
    expect(screen.queryByText('The provider could not read this quota window.')).toBeNull();
    expect(screen.queryByRole('meter')).not.toBeInTheDocument();
  });

  it('prints the first two gateway cells without deriving text from raw counts', () => {
    expect(providerLimitsLine(copilot())).toBe('Premium interactions 80% used · Chat unlimited');
  });

  it('uses the gateway value for the meter even when the raw counts differ', () => {
    render(<ProviderLimitMeters provider={copilot()} now={0} />);
    expect(screen.getByText('20% left')).toBeVisible();
    expect(screen.getByRole('meter', { name: 'Premium interactions left' }))
      .toHaveAttribute('aria-valuenow', '20');
  });

  it('marks the collapsed row with what is left of a count quota', () => {
    render(<ProviderRows auth={state({ providers: [copilot()] })} />);
    expect(screen.getByText('20%')).toBeVisible();
  });
});

it('draws OpenCode Go with the theme ink and no outline', () => {
  const {container} = render(<AddProviderPicker auth={state({presets:[preset('opencode-go')]})} onClose={() => {}} />);
  expect(container.querySelector('.bg-current')?.getAttribute('style')).toContain('mask-image');
});

it('accepts custom models when no presets remain', async () => {
  const addProvider = vi.fn(async () => {});
  render(<AddProviderPicker auth={state({ presets: [], addProvider })} onClose={() => {}} />);
  fireEvent.click(screen.getByText('Custom provider'));
  const enter = (placeholder: string, value: string) =>
    fireEvent.change(screen.getByPlaceholderText(placeholder), { target: { value } });
  enter('my-provider', 'local-test');
  enter('org/model, another-model', 'org/model, alpha, alpha');
  enter('http://localhost:1234/v1', 'https://example.org/v1');
  fireEvent.click(screen.getByText('OpenAI Chat Completions'));
  fireEvent.click(await screen.findByText('Anthropic Messages'));
  fireEvent.click(screen.getByText('Add custom provider'));
  expect(addProvider).toHaveBeenCalledWith(expect.objectContaining({
    id: 'local-test', models: ['org/model', 'alpha'], api_style: 'anthropic',
  }), 'https://example.org/v1', {api_style: 'anthropic', models: ['org/model', 'alpha']});
});

it('outlines all four custom provider fields before entry and highlights focus', () => {
  render(<AddProviderPicker auth={state({ presets: [] })} onClose={() => {}} />);
  fireEvent.click(screen.getByText('Custom provider'));
  for (const label of ['Provider ID', 'API format', 'Model IDs, separated by commas', 'Base URL']) {
    expect(screen.getByLabelText(label)).toHaveClass('border', 'border-dialog-hint/65', 'focus:border-accent-ink');
  }
});

it('keeps the masked API key field visible before typing and on focus', () => {
  render(<ProviderNotice auth={state({ flow: apiKeyFlow('my-gateway') })} provider={provider('my-gateway')} />);
  const key = screen.getByLabelText('API key');
  expect(key).toHaveAttribute('type', 'password');
  expect(key).toHaveClass('border', 'border-dialog-hint/65', 'focus:border-accent-ink');
});

it('saves a long masked key only on confirmation', () => {
  const finishApiKey = vi.fn(async () => {});
  const apiKey = 'example-'.repeat(5);
  render(<ProviderNotice auth={state({ flow: apiKeyFlow('my-gateway'), apiKey, finishApiKey })} provider={provider('my-gateway')} />);
  const key = screen.getByLabelText('API key');
  expect(key).toHaveValue(apiKey);
  fireEvent.focus(key);
  fireEvent.blur(key);
  expect(finishApiKey).not.toHaveBeenCalled();
  const save = screen.getByRole('button', { name: 'Save key' });
  expect(save).not.toHaveClass('flex-1');
  fireEvent.click(save);
  expect(finishApiKey).toHaveBeenCalledOnce();
});

it('reveals only the current key and masks it again when focus leaves', () => {
  const finishApiKey = vi.fn(async () => {});
  render(<ProviderNotice auth={state({ flow: apiKeyFlow('my-gateway'), apiKey: 'example', finishApiKey })} provider={provider('my-gateway')} />);
  const key = screen.getByLabelText('API key');
  const eye = screen.getByRole('button', { name: 'Show value' });
  fireEvent.click(eye);
  expect(key).toHaveAttribute('type', 'text');
  expect(key).toHaveValue('example');
  fireEvent.click(screen.getByRole('button', { name: 'Hide value' }));
  expect(key).toHaveAttribute('type', 'password');
  fireEvent.click(eye);
  fireEvent.blur(eye, { relatedTarget: screen.getByText('Save key') });
  expect(key).toHaveAttribute('type', 'password');
  expect(finishApiKey).not.toHaveBeenCalled();
});
