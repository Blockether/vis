// @vitest-environment jsdom
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter.svg';
import ollama from '@lobehub/icons-static-svg/icons/ollama.svg';
import mistralColor from '@lobehub/icons-static-svg/icons/mistral-color.svg';
import { act, cleanup, fireEvent, render, renderHook, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { ProviderPreset, ProviderReport, RouterProvider } from '@/lib/wire.generated';
import { GatewayClient } from '@/lib/gateway';
import { limitRow, providerReport, routerModel, routerProvider } from '@/test-wire';
import { AddProviderPicker } from '@/components/AddProviderPicker/AddProviderPicker';
import { ProviderLimitMeters } from '@/components/ProviderLimitMeters/ProviderLimitMeters';
import { ProviderRows } from '@/components/ProviderRows/ProviderRows';
import { isProviderAuthed, providerLimitsLine, providerThinkingChoices, providerStatusMark, type ProviderAuth } from '@/lib/provider-auth';
import { useProviderFleet } from '@/hooks/useProviderAuth';
import { CircleAlertIcon, CircleCheckIcon, CircleDashedIcon, CircleXIcon } from '@/components/Icons/Icons';

afterEach(cleanup);

const preset = (id: string): ProviderPreset => ({
  id,
  label: id.toUpperCase(),
  auth_kind: 'oauth',
  is_local: false,
  models: [],
  base_url: 'https://example.com/v1',
});

const provider = (id: string): RouterProvider =>
  routerProvider({ id, label: id.toUpperCase(), models: ['m1'] });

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

describe('provider authentication verdict', () => {
  it('paints only a live-confirmed credential green', () => {
    const verified = provider('openrouter');
    verified.status = { is_authenticated: true, auth_state: 'verified' };
    verified.limits = providerReport();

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
      error: 'Z.ai (Coding Plan) rejected the current API key.',
    };
    rejected.limits = providerReport(
      { note: 'Z.ai (Coding Plan) rejected the current API key.' },
      { status: 'unauthenticated' },
    );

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
      error: 'Limits are temporarily unavailable.',
    };
    degraded.limits = providerReport({ note: 'Limits are temporarily unavailable.' }, { status: 'error' });

    expect(isProviderAuthed(degraded)).toBe(true);
    expect(providerStatusMark(degraded)).toEqual({
      Mark: CircleAlertIcon,
      tone: 'text-warn',
      label: 'Live check unavailable',
    });
  });

  it('paints a saved but unverified key as a neutral dashed ring', () => {
    const unverified = provider('openai');
    unverified.status = { is_authenticated: true, auth_state: 'unverified' };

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
    let receive: ((id: string, limits: ProviderReport) => void) | undefined;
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
      receive?.(connected.id, providerReport(
        { note: 'Select Connect to sign in again.' },
        { status: 'unauthenticated' },
      ));
    });
    expect(result.current.providers?.[0].status).toMatchObject({
      is_authenticated: false,
      auth_state: 'rejected',
      error: 'Select Connect to sign in again.',
    });
    act(() => receive?.(connected.id, providerReport()));
    expect(result.current.providers?.[0].status).toMatchObject({
      is_authenticated: true,
      auth_state: 'verified',
    });
    expect(result.current.providers?.[0].status?.error).toBeUndefined();
  });

  it('keeps newer Alibaba readings through a late response and a failed refresh', async () => {
    const row = { ...provider('alibaba-token-plan'), status: { is_authenticated: true, auth_state: 'verified' } };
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
    status: { is_authenticated: true, auth_state: 'verified' },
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
    expect(marks.map((mark) => mark.getAttribute('src'))).toEqual([mistralColor]);
    const masks = Array.from(container.querySelectorAll<HTMLElement>('.bg-current'), mark => mark.style.maskImage);
    expect(masks).toEqual([zai, openrouter, zai, ollama].map(url => expect.stringContaining(url)));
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

  it.each(['api-key', 'managed'] as const)(
    'does not offer OAuth reconnection for %s credentials',
    (auth_kind) => {
      render(<ProviderRows auth={state({ providers: [signedIn({ auth_kind })] })} />);
      expect(screen.queryByRole('button', { name: 'Reconnect' })).toBeNull();
    },
  );

  it('does not offer a limits panel for unlimited credits alone', () => {
    const account = signedIn({ limits: {
      status: 'ok', dynamic: { limits: [{ id: 'credits', label: 'Credits', is_unlimited: true }] },
    } as ProviderReport });
    render(<ProviderRows auth={state({ providers: [account] })} />);
    const row = screen.getByText(account.label).closest('[data-row-surface]');
    expect(row).not.toHaveAttribute('aria-expanded');
    fireEvent.click(screen.getByText(account.label));
    expect(screen.queryByText('Limits')).toBeNull();
  });

  it.each([null, 'status:github-copilot', ])(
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
    fireEvent.click(menu.getByRole('button', { name: /light/ }));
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
        routerModel({
          name: 'gpt-5',
          is_reasoning_effort_configurable: true,
          reasoning_effort_options: ['low', 'high', 'xhigh'],
        }),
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
  it('offers the account verbs in order', async () => {
    render(<ProviderRows auth={state({ providers: [signedIn()] })} />);
    fireEvent.click(screen.getByRole('button', { name: 'Actions for GITHUB-COPILOT' }));
    const menu = within(await screen.findByRole('dialog', { name: 'GITHUB-COPILOT actions' }));
    expect(menu.getAllByRole('button').map((verb) => verb.textContent)).toEqual([
      'Refresh',
      'Reconnect',
      'Thinking level',
      'Remove',
    ]);
  });

  it.each(['verified', 'rejected', ] as const)(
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
  const copilot = (): RouterProvider => ({
    ...provider('github-copilot'),
    status: { is_authenticated: true, auth_state: 'verified' },
    limits: providerReport({
        quota_mark: '20%',
        limits: [
          limitRow({
            id: 'premium_interactions',
            label: 'Premium interactions',
            used: 150,
            limit: 1500,
            remaining: 1350,
            presentation: {
              rank: 0, label: 'Premium interactions', value: '20% left',
              summary_text: 'Premium interactions 80% used', percent_left: 20, is_exhausted: false,
            },
          }),
          limitRow({ id: 'chat', label: 'Chat', is_unlimited: true,
            presentation: { rank: 1, label: 'Chat', value: 'unlimited',
              summary_text: 'Chat unlimited', is_exhausted: false } }),
          limitRow({ id: 'completions', label: 'Completions', is_unlimited: true }),
        ],
    }),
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
