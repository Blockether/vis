import { useCallback, useEffect, useRef, useState, type ReactNode } from 'react';
import { onRouterRefresh, type GatewayClient } from '../lib/gateway';
import type {
  AuthFlow,
  AuthPurpose,
  ProviderAuthState,
  ProviderLimitRow,
  ProviderPreset,
  ProviderResetOutcome,
  RouterProvider,
} from '../lib/types';
import { ProviderLimitReset } from './ProviderLimitReset';
import { humanMs, legacyQuotaValue, providerQuotaMark } from './provider-limits';
import { clientAuthFlow, watchAuth, type AuthWatch } from '../lib/oauth';
import { openExternalUrl } from '../lib/desktop';
import { useClock } from '../lib/clock';
import { Alert } from '@/components/ui/alert';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { ItemConfirm, Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import {
  AccountKeyIcon,
  ChevronIcon,
  CircleAlertIcon,
  CircleCheckIcon,
  CircleDashedIcon,
  CircleXIcon,
  MinusIcon,
  PlusIcon,
  RefreshIcon,
  SortIcon,
  StarIcon,
  ThinkingIcon,
  TrashIcon,
} from './icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { SwipeActions, type SwipeAction } from './SwipeActions';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';

/** The daemon classifies live evidence once; every surface only paints it. */
export function providerAuthState(provider: RouterProvider): ProviderAuthState {
  return provider.status?.auth_state ?? 'unverified';
}

export function isProviderAuthed(provider: RouterProvider): boolean {
  return provider.status?.is_authenticated === true && providerAuthState(provider) !== 'rejected';
}

/**
 * The verb that signs a signed-out provider in, from the auth kind the gateway reports.
 * OAuth and API keys need a person; a minted, managed or local credential has no such
 * step, so it gets null. An older gateway omits the kind and keeps the old Sign in.
 */
export function providerSignInVerb(provider: RouterProvider): string | null {
  switch (provider.auth_kind) {
    case undefined:
    case 'oauth':
      return 'Sign in';
    case 'api-key':
      return 'Enter API key';
    default:
      return null;
  }
}

/** Present the explicit router default first without mutating the gateway fleet. */
export function defaultFirstProviders(providers: RouterProvider[]): RouterProvider[] {
  return [
    ...providers.filter((provider) => provider.is_default),
    ...providers.filter((provider) => !provider.is_default),
  ];
}

/** Present a provider's explicit default model first, preserving every other model's order. */
export function preferredModelFirst(models: string[], preferred?: string | null): string[] {
  if (!preferred) return [...models];
  return [
    ...models.filter((model) => model === preferred),
    ...models.filter((model) => model !== preferred),
  ];
}

/**
 * THE VERDICT AS A SHAPE. Four states used to leave here as one dot in four inks
 * — and two of them were the SAME dot: verified and rejected differed by colour
 * alone, which is no difference at all for the twentieth of readers who cannot
 * separate them, and `text-ok` measures 3.0:1 on the light theme's paper. One
 * ring, four interiors: tick, cross, exclamation, dashed outline for a key that
 * has never been checked. The colour agrees with the shape; it no longer carries
 * the fact by itself.
 */
export function providerStatusMark(provider: RouterProvider) {
  switch (providerAuthState(provider)) {
    case 'verified':
      return { Mark: CircleCheckIcon, tone: 'text-ok', label: 'Authentication verified' };
    case 'rejected':
      return { Mark: CircleXIcon, tone: 'text-err', label: 'Authentication rejected' };
    case 'degraded':
      return { Mark: CircleAlertIcon, tone: 'text-warn', label: 'Live check unavailable' };
    case 'unverified':
      return {
        Mark: CircleDashedIcon,
        tone: 'text-dialog-hint',
        label: provider.status?.is_authenticated ? 'Saved, not verified' : 'Not signed in',
      };
  }
}

/**
 * The daemon reports WHERE a credential came from as a machine token
 * (`auth-file`, `env-var`, …); say it in words instead.
 */
const SOURCE_LABELS: Record<string, string> = {
  'auth-file': 'signed-in session',
  keychain: 'system keychain',
  'env-var': 'environment key',
  config: 'config key',
  'api-key': 'API key',
};

/**
 * One line describing where the credential came from and how long it is good
 * for. Token previews (`oauth_token_preview`, `api_key_preview`) are
 * deliberately never rendered — the daemon owns the secret and this device has
 * no reason to echo even a fragment of it.
 */
export function providerStatusLine(provider: RouterProvider): string {
  const status = provider.status;
  const authState = providerAuthState(provider);
  const limitsMessage = provider.limits?.dynamic?.note ?? provider.limits?.error?.message;
  if (authState === 'rejected') {
    return status?.error ?? limitsMessage ?? 'Provider credentials were rejected.';
  }
  if (authState === 'degraded') {
    return (
      status?.warning ?? status?.error ?? limitsMessage ?? 'Live check failed; the credential still works.'
    );
  }
  if (!status?.is_authenticated) return status?.detail ?? 'Not signed in';
  const source = status.source ? (SOURCE_LABELS[status.source] ?? status.source) : undefined;
  if (authState === 'unverified') {
    return source ? `${source} · not verified` : 'Saved, not verified';
  }
  const parts = [status.detail, source, status.account_type].filter(
    (part): part is string => !!part && part.length > 0,
  );
  if (typeof status.expires_in_ms === 'number' && status.expires_in_ms > 0) {
    parts.push(`expires in ${humanMs(status.expires_in_ms)}`);
  }
  return parts.length ? parts.join(' · ') : 'Signed in';
}

/** The first two quota cells in gateway order. */
export function providerLimitsLine(provider: RouterProvider): string | null {
  const report = provider.limits;
  if (report?.error?.message) return report.error.message;
  const rows = report?.dynamic?.limits;
  if (!rows?.length) return null;
  const text = rows.slice(0, 2)
    .map((row) => row.presentation?.summary_text ??
      (row.label ? [row.label, legacyQuotaValue(row)].filter(Boolean).join(' ') : null))
    .filter(Boolean)
    .join(' · ');
  return text || null;
}

/** Less than a fifth left is the err ink, less than half the warn ink. */
function meterFill(left: number): string {
  if (left < 20) return 'bg-err';
  if (left <= 50) return 'bg-warn';
  return 'bg-ok';
}

/**
 * THE LIMITS OF ONE ACCOUNT, one meter for each window. The words say the value,
 * so the fill ink only repeats it; a window without a number has no meter.
 * Settings and the model picker paint the same meters.
 */
export function ProviderLimitMeters({
  provider,
  now,
  className = '',
}: {
  provider: RouterProvider;
  now: number;
  className?: string;
}) {
  const rows = provider.limits?.dynamic?.limits ?? [];
  // An older gateway can also report a raw value, but only presentation gives a meter.
  const shown = rows
    .map((row) => ({ row, label: row.presentation?.label ?? row.label }))
    .filter((item): item is { row: ProviderLimitRow; label: string } => !!item.label);
  if (!shown.length) return null;
  return (
    <ul aria-label={`${provider.label} limits`} className={`space-y-2.5 ${className}`}>
      {shown.map(({ row, label }, index) => {
        const left = row.presentation?.percent_left;
        const resetAt = row.window?.resets_at_ms;
        const reset = typeof resetAt === 'number' && resetAt > now ? humanMs(resetAt - now) : null;
        return (
          <li key={row.id ?? `${label}-${index}`} className="min-w-0">
            <span className="flex min-w-0 items-baseline gap-3">
              <Text variant="meta" className="min-w-0 flex-1 truncate text-white">
                {label}
              </Text>
              <Text variant="meta" className="shrink-0 tabular-nums">
                {row.presentation?.value ?? legacyQuotaValue(row)}
                {reset && ` · resets in ${reset}`}
              </Text>
            </span>
            {left !== undefined && (
              <span
                role="meter"
                aria-label={`${label} left`}
                aria-valuemin={0}
                aria-valuemax={100}
                aria-valuenow={left}
                className="meter-track mt-1 block h-1.5 w-full bg-edge"
              >
                <span
                  className={`block h-full ${meterFill(left)}`}
                  style={{ width: `${left}%` }}
                />
              </span>
            )}
          </li>
        );
      })}
    </ul>
  );
}

/**
 * THE FACE OF ONE PROVIDER ROW: its name, its rank, one line of detail, the most
 * urgent quota and the fold mark. Settings and the model picker show the same
 * face, so a provider looks the same on both screens.
 */
export function ProviderSummary({
  provider,
  detail,
  isAlarm = false,
  mark,
  isOpen,
  isRankShown = true,
}: {
  provider: RouterProvider;
  detail: string;
  /** The model picker shows no rank: a pick there is for one session only. */
  isRankShown?: boolean;
  /** A rejected or degraded account: the detail wraps, in the ink of its state. */
  isAlarm?: boolean;
  mark?: string | null;
  /** Undefined draws no chevron: the row has nothing to fold. */
  isOpen?: boolean;
}) {
  const alarm = providerAuthState(provider) === 'rejected' ? 'text-err' : 'text-warn';
  return (
    <>
      <span className="min-w-0 flex-1">
        <span className="flex min-w-0 items-center gap-2">
          <Text variant="label" className="truncate">
            {provider.label}
          </Text>
          {isRankShown && provider.is_default && (
            <Text variant="meta" className="shrink-0">
              (default)
            </Text>
          )}
          {isRankShown && provider.is_fallback && (
            <Text variant="meta" className="shrink-0">
              (fallback)
            </Text>
          )}
        </span>
        <Text
          variant="meta"
          className={isAlarm ? `mt-0.5 block whitespace-normal ${alarm}` : 'mt-0.5 block truncate'}
        >
          {detail}
        </Text>
      </span>
      {mark && (
        <Text variant="meta" className="shrink-0 tabular-nums">
          {mark}
        </Text>
      )}
      {isOpen !== undefined && (
        <ChevronIcon open={isOpen} className="size-3 shrink-0 text-dialog-hint" aria-hidden />
      )}
    </>
  );
}

/** The two ranks the fleet has. A model wears one of them, or neither. */
export type ModelRole = 'default' | 'fallback';

/**
 * A provider row's second line: the model it runs when it holds a rank, and how
 * this machine is signed in to it.
 */
function providerRowLine(provider: RouterProvider): string {
  const model = provider.is_default
    ? provider.default_model
    : provider.is_fallback
      ? provider.fallback_model
      : null;
  const status = providerStatusLine(provider);
  return model ? `${model} · ${status}` : status;
}
/**
 * A banner and WHOSE it is.
 *
 * `providerId` names the provider whose card the message belongs INSIDE: the
 * status of a provider is part of that provider, never a line floating above
 * the list. `null` is fleet-wide — a reload that failed, presets that could not
 * be read, a provider that no longer exists.
 */
export interface ProviderMessage {
  text: string;
  providerId: string | null;
}

/**
 * The part of a message that has nowhere else to live: fleet-wide, or scoped to
 * a provider these rows do not contain (an add that failed, a provider that was
 * just removed). Everything else is painted by `ProviderNotice` inside its own
 * provider card, so nothing is ever silently swallowed.
 */
export function unscopedMessage(
  message: ProviderMessage | null,
  providers: RouterProvider[] | null,
): ProviderMessage | null {
  if (!message) return null;
  if (message.providerId === null) return message;
  return (providers ?? []).some((row) => row.id === message.providerId) ? null : message;
}

export interface ProviderFleet {
  providers: RouterProvider[] | null;
  /** Patch one row in place (a live status re-check) without a refetch. */
  setProviders: (update: (rows: RouterProvider[] | null) => RouterProvider[] | null) => void;
  err: ProviderMessage | null;
  note: ProviderMessage | null;
  /**
   * Surface a caller-side failure (a model pick, say) in the same banner.
   * `providerId` scopes it to that provider's own card; omitting it makes the
   * message the fleet's.
   */
  setErr: (text: string | null, providerId?: string | null) => void;
  setNote: (text: string | null, providerId?: string | null) => void;
  /**
   * `auth:<id>` · `remove:<id>` · `status:<id>` · `default:<id>` ·
   * `fallback:<id>` · `auth:complete` · `reload`.
   */
  pending: string | null;
  setPending: (value: string | null) => void;
  reload: (signal?: AbortSignal, opts?: { force?: boolean }) => Promise<void>;
  refresh: () => Promise<void>;
}

export interface ProviderAuth extends ProviderFleet {
  flow: AuthFlow | null;
  redirectUrl: string;
  setRedirectUrl: (value: string) => void;
  apiKey: string;
  setApiKey: (value: string) => void;
  /** Values of the flow's extra `fields`, by field id. */
  fieldValues: Record<string, string>;
  setFieldValue: (id: string, value: string) => void;
  /** `purpose` `console` starts the Alibaba Cloud sign-in that reads a plan quota. */
  signIn: (provider: RouterProvider, purpose?: AuthPurpose) => Promise<void>;
  /** End the Alibaba Cloud sign-in of an Alibaba plan. Its API key stays. */
  disconnectConsole: (provider: RouterProvider) => Promise<void>;
  recheck: (providerId: string) => Promise<void>;
  resetLimits: (providerId: string, accountId: string) => Promise<ProviderResetOutcome>;
  hasPendingReset: (providerId: string, accountId: string) => boolean;
  finishPkce: () => Promise<void>;
  finishApiKey: () => Promise<void>;
  cancelFlow: () => Promise<void>;
  openSignInPage: () => void;
  /**
   * Presets this machine can still add. `null` means nobody has asked the
   * gateway yet; an empty array is the daemon's answer that there is nothing
   * left to configure, and the picker must not exist at all.
   */
  presets: ProviderPreset[] | null;
  loadPresets: () => Promise<void>;
  addProvider: (preset: ProviderPreset, baseUrl?: string) => Promise<void>;
  removeProvider: (provider: RouterProvider) => Promise<void>;
  /**
   * Tag one of this provider's models with a rank. The rank belongs to a MODEL,
   * not to an account — the gateway routes to `<provider>/<model>` — so the verb
   * cannot be offered without one.
   */
  tagModel: (role: ModelRole, provider: RouterProvider, model: string) => Promise<void>;
  /** Take the fallback rank back off: every turn then lives on the default. */
  clearFallback: (provider: RouterProvider) => Promise<void>;
  /**
   * Whether the gateway uses simplified thinking modes. It chooses the list of the
   * thinking-default menu. `null` means that the gateway has not answered yet.
   */
  simplifiedThinking: boolean | null;
  /**
   * Set the default thinking of sessions on this provider. A null `value` removes
   * it. The session footer changes only its own session.
   */
  setThinking: (provider: RouterProvider, setting: ThinkingSetting, value: string | null) => Promise<void>;
}

/**
 * The gateway's provider fleet, READ-only: every provider with its live auth
 * verdict, models, and quota report, plus the banners and the reload that keep
 * them honest. This is all a model picker needs — signing in is a different
 * job, and lives in `useProviderAuth` below.
 */
export function useProviderFleet(
  client: GatewayClient,
  contextSessionId?: string,
  /** Ask every provider live on mount; a background sweep warmed only changed ones. */
  live = false,
): ProviderFleet {
  // Paint whatever the shared router cache already holds (prefetched at
  // connect time) so a screen opens instantly; `reload` revalidates under it.
  // A session context reads the providers of that session's project (#410).
  const [providers, setProviders] = useState<RouterProvider[] | null>(() =>
    client.cachedRouter(contextSessionId),
  );
  const [err, setErrMessage] = useState<ProviderMessage | null>(null);
  const [note, setNoteMessage] = useState<ProviderMessage | null>(null);
  const [pending, setPending] = useState<string | null>(null);

  const setErr = useCallback(
    (text: string | null, providerId: string | null = null) =>
      setErrMessage(text === null ? null : { text, providerId }),
    [],
  );
  const setNote = useCallback(
    (text: string | null, providerId: string | null = null) =>
      setNoteMessage(text === null ? null : { text, providerId }),
    [],
  );

  const reload = useCallback(
    async (signal?: AbortSignal, opts?: { force?: boolean; live?: boolean }) => {
      const options = contextSessionId ? { ...opts, contextSessionId } : opts;
      try {
        const rows = await client.router(signal, options);
        if (signal) {
          if (signal.aborted) return;
        }
        setProviders(rows);
        setErr(null);
      } catch (e) {
        if (signal?.aborted) return;
        setErr((e as Error).message);
        setProviders([]);
      }
    },
    [client, contextSessionId, setErr, setProviders],
  );

  const refresh = useCallback(async () => {
    setPending('reload');
    setNote(null);
    await (async () => {
      await reload(undefined, { force: true });
    })().finally(() => {
      setPending(null);
    });
  }, [reload, setNote, setPending]);

  useEffect(
    () =>
      client.onProviderLimits((providerId, limits) => {
        setProviders(
          (rows) => rows?.map((row) => {
            if (row.id !== providerId) return row;
            // These are explicit gateway verdicts, not guesses from a quota value.
            if (limits.status === 'unauthenticated') {
              return {
                ...row,
                limits,
                status: {
                  ...row.status,
                  is_authenticated: false,
                  auth_state: 'rejected',
                  error: limits.dynamic?.note ?? limits.error?.message ?? 'Select Connect to sign in again.',
                },
              };
            }
            if (limits.status === 'ok') {
              return {
                ...row,
                limits,
                status: {
                  ...row.status,
                  is_authenticated: true,
                  auth_state: 'verified',
                  error: undefined,
                  warning: undefined,
                },
              };
            }
            return { ...row, limits };
          }) ?? rows,
        );
      }),
    [client],
  );

  useEffect(() => {
    const controller = new AbortController();
    void reload(controller.signal, live ? { live } : undefined);
    return () => controller.abort();
  }, [reload, live]);

  // An extension reload can add, change or remove a provider (#393). Paint the
  // fleet that the client read after it, without a second read here.
  useEffect(
    () =>
      onRouterRefresh(client.base, (rows, sid) => {
        if (sid && sid !== contextSessionId) return;
        // These are machine rows. A session context reads its own rows again.
        if (!sid && contextSessionId) {
          void reload();
          return;
        }
        setProviders(rows);
        setErr(null);
      }),
    [client, contextSessionId, reload, setErr],
  );

  return {
    providers,
    setProviders,
    err,
    note,
    setErr,
    setNote,
    pending,
    setPending,
    reload,
    refresh,
  };
}

/**
 * The whole headless OAuth exchange on top of the fleet, used by the ONE
 * surface that owns provider accounts: gateway settings.
 *
 * The daemon owns every exchange. Browser and device flows both finish by
 * polling. A reachable loopback receiver can deliver the browser result; other
 * clients retain manual URL entry. No token or PKCE verifier lands here.
 */
export function useProviderAuth(
  client: GatewayClient,
  contextSessionId?: string,
  machine?: string,
): ProviderAuth {
  // The accounts panel answers "is this signed in", so it asks live on open.
  const fleet = useProviderFleet(client, contextSessionId, true);
  const { setProviders, setErr, setNote, setPending, reload } = fleet;
  const [flow, setFlow] = useState<AuthFlow | null>(null);
  const [redirectUrl, setRedirectUrl] = useState('');
  const [apiKey, setApiKeyValue] = useState('');
  const [fieldValues, setFieldValues] = useState<Record<string, string>>({});
  const fieldValuesRef = useRef(fieldValues);
  // Clearing the key also clears the extra fields: both belong to one flow.
  const setApiKey = useCallback((value: string) => {
    setApiKeyValue(value);
    if (!value) {
      const cleared = {};
      fieldValuesRef.current = cleared;
      setFieldValues(cleared);
    }
  }, []);
  const setFieldValue = useCallback((id: string, value: string) => {
    const next = { ...fieldValuesRef.current, [id]: value };
    fieldValuesRef.current = next;
    setFieldValues(next);
  }, []);
  const [presets, setPresets] = useState<ProviderPreset[] | null>(null);
  const watchRef = useRef<AuthWatch | null>(null);
  const startGeneration = useRef(0);
  const stopPolling = useCallback(() => {
    watchRef.current?.stop();
    watchRef.current = null;
  }, []);

  // A flow belongs to a machine, not to one address. On resume the app can move a
  // machine to a better address; that closed the iOS sign-in. A new client of the
  // same `machine` keeps the flow. Another machine, or no `machine`, resets it.
  const scope = machine ?? client;
  const clientRef = useRef(client);
  useEffect(() => {
    clientRef.current = client;
  }, [client]);
  useEffect(() => {
    setFlow(null);
    setRedirectUrl('');
    setApiKey('');
    return () => {
      startGeneration.current += 1;
      stopPolling();
    };
  }, [scope, setFlow, stopPolling]);

  const watchFlow = useCallback(
    (started: AuthFlow) => {
      watchRef.current = watchAuth(
        started,
        {
          complete: (input) =>
            started.kind === 'api-key'
              ? clientRef.current.submitProviderKey(
                  started.provider_id,
                  started.flow_id,
                  input,
                  filledFields(fieldValuesRef.current),
                )
              : clientRef.current.completeProviderAuth(started.provider_id, started.flow_id, input),
          poll: async () => {
            const verdict = await clientRef.current.pollProviderAuth(
              started.provider_id,
              started.flow_id,
            );
            const lines = verdict.instructions;
            // A provider's own sign-in prints its lines while it runs; show the latest.
            if (verdict.status === 'pending' && lines?.length)
              setFlow((current) =>
                current?.flow_id === started.flow_id ? { ...current, instructions: lines } : current,
              );
            return verdict;
          },
          cancel: () => clientRef.current.cancelProviderAuth(started.provider_id, started.flow_id),
        },
        (verdict) => {
          setFlow(null);
          setErr(null);
          setRedirectUrl('');
          setApiKey('');
          if (verdict.status === 'ok') {
            setNote(
              started.purpose === 'console'
                ? 'Connected the Alibaba Cloud account.'
                : `Signed in to ${started.provider_id}.`,
              started.provider_id,
            );
            void reload(undefined, { force: true });
          } else setErr(verdict.message ?? 'Authorization failed.', started.provider_id);
        },
        (message) => setErr(message, started.provider_id),
      );
    },
    [reload, setErr, setFlow, setNote],
  );

  const signIn = useCallback(
    async (provider: RouterProvider, purpose?: AuthPurpose) => {
      const generation = ++startGeneration.current;
      stopPolling();
      setFlow(null);
      setPending(`auth:${provider.id}`);
      setErr(null);
      setNote(null);
      setRedirectUrl('');
      setApiKey('');
      await (async () => {
        try {
          const started = await client.startProviderAuth(provider.id, contextSessionId, purpose);
          if (generation !== startGeneration.current) {
            void client.cancelProviderAuth(started.provider_id, started.flow_id).catch(() => {});
            return;
          }
          let url = started.url;
          if (url == null) url = started.verification_uri;
          const presented = clientAuthFlow({ ...started, url }, client.base);
          setFlow(presented);
          watchFlow(presented);
        } catch (e) {
          if (generation === startGeneration.current) setErr((e as Error).message, provider.id);
        }
      })().finally(() => {
        if (generation === startGeneration.current) setPending(null);
      });
    },
    [client, contextSessionId, setErr, setFlow, setNote, setPending, stopPolling, watchFlow],
  );

  /**
   * Re-probe ONE provider's auth verdict and quota, live and SILENTLY.
   *
   * A card runs this the moment it opens, so what the panel shows is what the
   * provider says NOW rather than whatever the cached fleet answer carried.
   * Nothing here was asked for by a tap, so it takes an id (a row identity that
   * survives every reload) and posts no note — only a failure is worth saying.
   */
  const recheck = useCallback(
    async (providerId: string) => {
      setPending(`status:${providerId}`);
      try {
        const [status, limits] = await Promise.all([
          client.providerStatus(providerId, undefined, contextSessionId),
          client.providerLimits(providerId, undefined, contextSessionId).catch(() => null),
        ]);
        setProviders(
          (rows) =>
            rows?.map((row) =>
              row.id === providerId ? { ...row, status, ...(limits ? { limits } : {}) } : row,
            ) ?? rows,
        );
      } catch (e) {
        setErr((e as Error).message, providerId);
      }
      setPending(null);
    },
    [client, contextSessionId, setErr, setPending, setProviders],
  );

  const disconnectConsole = useCallback(
    async (provider: RouterProvider) => {
      setPending(`auth:${provider.id}`);
      setErr(null);
      setNote(null);
      try {
        await client.disconnectProviderConsole(provider.id);
        setNote('Disconnected the Alibaba Cloud account.', provider.id);
      } catch (e) {
        setErr((e as Error).message, provider.id);
      }
      setPending(null);
      await recheck(provider.id);
    },
    [client, recheck, setErr, setNote, setPending],
  );

  const resetLimits = useCallback(
    async (providerId: string, accountId: string) => {
      return (async () => {
        return await client.consumeProviderResetCredit(providerId, accountId);
      })().finally(async () => {
        // Do not keep an old allowance actionable if the following live read fails.
        setProviders(
          (rows) =>
            rows?.map((row) =>
              row.id === providerId
                ? {
                    ...row,
                    limits: {
                      ...row.limits,
                      dynamic: {
                        ...row.limits?.dynamic,
                        reset_credits: {
                          status: 'error' as const,
                          account_id: accountId,
                          message: 'Refresh to check available resets.',
                        },
                      },
                    },
                  }
                : row,
            ) ?? rows,
        );
        await recheck(providerId);
      });
    },
    [client, recheck, setProviders],
  );

  const hasPendingReset = useCallback(
    (providerId: string, accountId: string) =>
      client.hasPendingProviderReset(providerId, accountId),
    [client],
  );

  const finishInput = useCallback(
    async (input: string) => {
      if (!flow || !input.trim() || !watchRef.current) return;
      const generation = startGeneration.current;
      setPending('auth:complete');
      try {
        await watchRef.current.complete(input.trim());
      } catch (e) {
        if (generation === startGeneration.current) setErr((e as Error).message, flow.provider_id);
      }
      if (generation === startGeneration.current) setPending(null);
    },
    [flow, setErr, setPending],
  );

  const finishPkce = useCallback(() => finishInput(redirectUrl), [finishInput, redirectUrl]);
  const finishApiKey = useCallback(() => finishInput(apiKey), [finishInput, apiKey]);

  const cancelFlow = useCallback(async () => {
    startGeneration.current += 1;
    stopPolling();
    setFlow(null);
    setPending(null);
    setRedirectUrl('');
    setApiKey('');
  }, [setFlow, setPending, stopPolling]);

  /**
   * What this machine can still add. Read on demand: the daemon answers with
   * the presets it does NOT already carry,
   * so the picker can never offer a duplicate.
   */
  const loadPresets = useCallback(async () => {
    setPending('presets');
    setErr(null);
    try {
      setPresets(await client.providerPresets());
    } catch (e) {
      setErr((e as Error).message);
      setPresets([]);
    }
    setPending(null);
  }, [client, setErr, setPending]);

  /**
   * Put a preset into THIS machine's fleet and walk straight into its sign-in.
   *
   * The daemon owns config, so the phone only names the preset (and, for a
   * local runtime, where it listens) and repaints from the fleet the gateway
   * answers with. A provider without a credential is useless, so the OAuth /
   * API-key flow starts in the same tap; a local runtime is done the moment it
   * exists.
   */
  const addProvider = useCallback(
    async (preset: ProviderPreset, baseUrl?: string) => {
      setPending(`add:${preset.id}`);
      setErr(null);
      setNote(null);
      try {
        const rows = await client.addProvider(preset.id, baseUrl);
        setProviders(() => rows);
        setPresets((current) => current?.filter((row) => row.id !== preset.id) ?? null);
        setNote(`Added ${preset.label}.`, preset.id);
        const added = rows.find((row) => row.id === preset.id);
        if (added) {
          if (preset.auth_kind !== 'none') await signIn(added);
        }
      } catch (e) {
        setErr((e as Error).message, preset.id);
      }
      setPending(null);
    },
    [client, setErr, setNote, setPending, setProviders, signIn],
  );

  /**
   * Remove a provider from this machine. The daemon drops the config entry AND
   * runs the provider's logout, so nothing is left behind; the preset becomes
   * addable again, which is why the picker is dropped rather than patched.
   */
  const removeProvider = useCallback(
    async (provider: RouterProvider) => {
      if (provider.is_managed) return;
      setPending(`remove:${provider.id}`);
      setErr(null);
      setNote(null);
      try {
        const rows = await client.removeProvider(provider.id);
        setProviders(() => rows);
        setPresets(null);
        setNote(`Removed ${provider.label}.`, provider.id);
      } catch (e) {
        setErr((e as Error).message, provider.id);
      }
      setPending(null);
    },
    [client, setErr, setNote, setPending, setProviders],
  );

  /**
   * Tag one of this provider's models with a rank.
   *
   * The tag lands on the DAEMON, so the fleet is re-read with `force` instead of
   * patched here: a rank arrives at one provider by leaving another, and only
   * the gateway knows which one that was.
   */
  const tagModel = useCallback(
    async (role: ModelRole, provider: RouterProvider, model: string) => {
      if (!model) return;
      setPending(`${role}:${provider.id}`);
      setErr(null);
      setNote(null);
      const label = role === 'fallback' ? 'Fallback' : 'Default';
      try {
        if (role === 'fallback') await client.setFallbackModel(provider.id, model);
        else await client.setDefaultModel(provider.id, model);
        await reload(undefined, { force: true });
        setNote(
          `${label} set to ${provider.label} / ${model}.`,
          provider.id,
        );
      } catch (e) {
        setErr((e as Error).message, provider.id);
      }
      setPending(null);
    },
    [client, reload, setErr, setNote, setPending],
  );

  const clearFallback = useCallback(
    async (provider: RouterProvider) => {
      setPending(`fallback:${provider.id}`);
      setErr(null);
      setNote(null);
      try {
        await client.clearFallbackModel();
        await reload(undefined, { force: true });
        setNote('Fallback cleared.', provider.id);
      } catch (e) {
        setErr((e as Error).message, provider.id);
      }
      setPending(null);
    },
    [client, reload, setErr, setNote, setPending],
  );

  const [simplifiedThinking, setSimplifiedThinking] = useState<boolean | null>(null);
  useEffect(() => {
    const controller = new AbortController();
    client
      .setting('simplified_thinking_modes', controller.signal)
      .then((row) => setSimplifiedThinking(row.type === 'boolean' ? (row.enabled ?? null) : null))
      .catch(() => setSimplifiedThinking(null));
    return () => controller.abort();
  }, [client]);

  /**
   * Save the default thinking of sessions on `provider`. The daemon owns the
   * value, so the fleet is read again with `force`.
   */
  const setThinking = useCallback(
    async (provider: RouterProvider, setting: ThinkingSetting, value: string | null) => {
      setPending(`thinking:${provider.id}`);
      setErr(null);
      setNote(null);
      const note = value
        ? `Sessions on ${provider.label} think at ${value} unless they choose another level.`
        : `Sessions on ${provider.label} use the built-in thinking level.`;
      try {
        await client.setProviderThinking(provider.id, setting, value);
        await reload(undefined, { force: true });
        setNote(note, provider.id);
      } catch (e) {
        setErr((e as Error).message, provider.id);
      }
      setPending(null);
    },
    [client, reload, setErr, setNote, setPending],
  );
  return {
    ...fleet,
    flow,
    redirectUrl,
    setRedirectUrl,
    apiKey,
    setApiKey,
    fieldValues,
    setFieldValue,
    signIn,
    disconnectConsole,
    recheck,
    resetLimits,
    hasPendingReset,
    finishPkce,
    finishApiKey,
    cancelFlow,
    openSignInPage: () => watchRef.current?.open(),
    presets,
    loadPresets,
    addProvider,
    removeProvider,
    tagModel,
    clearFallback,
    simplifiedThinking,
    setThinking,
  };
}

/**
 * For an API-key flow, the ONE instruction line worth painting here: where the
 * key comes from. The daemon tells the terminal everything — the boilerplate
 * ("X requires a static API key.", which this card itself is the answer to) and
 * the shell steps (`export …`, `vis-agent providers auth …`) have no business
 * over a field that already asks for the API key, exactly the call
 * the TUI channel makes with `api-key-hint`. Device and PKCE instructions are
 * genuinely multi-step browser guidance and stay listed whole.
 */
function apiKeyHintLine(instructions: readonly string[] | null | undefined): string | null {
  const lines = (instructions ?? []).map((line) => line.trim()).filter(Boolean);
  return lines.find((line) => line.includes('http')) ?? null;
}

/** One instruction line, with each URL in it as a link that opens outside the app. */
function InstructionLine({ line }: { line: string }) {
  return (
    <Text variant="description" className="break-words">
      {line.split(/(https?:\/\/\S+)/).map((part, i) =>
        i % 2 === 1 ? (
          <a
            key={i}
            href={part}
            target="_blank"
            rel="noopener noreferrer"
            className="break-all text-accent-ink underline"
            onClick={(event) => {
              event.preventDefault();
              openExternalUrl(part);
            }}
          >
            {part}
          </a>
        ) : (
          part
        ),
      )}
    </Text>
  );
}

/**
 * The live sign-in step: browser return, device consent, or an API key.
 * Manual redirect input remains available as a fallback. Only rendered by
 * `ProviderNotice`, INSIDE the card of the provider the flow belongs to.
 */
/** The extra field values that are not blank, as `auth/complete` takes them. */
function filledFields(values: Record<string, string>): Record<string, string> {
  return Object.fromEntries(
    Object.entries(values)
      .map(([id, value]) => [id, value.trim()] as const)
      .filter(([, value]) => value !== ''),
  );
}

function ProviderFlowPanel({ auth }: { auth: ProviderAuth }) {
  const [manual, setManual] = useState(false);
  const { flow } = auth;
  if (!flow) return null;
  const busy = auth.pending === 'auth:complete';
  const showManual = manual || !flow.callback_mode || flow.callback_mode === 'manual';
  // Only an api-key flow gets its daemon guidance pruned to the navigable line;
  // null means "nothing of it belongs here" rather than "no instructions".
  const apiKeyHint = flow.kind === 'api-key' ? apiKeyHintLine(flow.instructions) : null;

  return (
    <div className="space-y-3 border border-edge-strong bg-panel-2 p-3">
      <Text as="p" variant="label">
        {flow.kind === 'api-key' || (flow.kind === 'pkce' && showManual)
          ? 'Finish sign-in'
          : 'Waiting for authorization…'}
      </Text>

      {flow.user_code && (
        <p className="select-all break-all border border-field-edge bg-input px-3 py-2 text-center font-mono text-display font-bold tracking-[0.2em] text-accent-ink">
          {flow.user_code}
        </p>
      )}

      {apiKeyHint !== null ? (
        <Text as="p" variant="description" className="break-words">
          {apiKeyHint}
        </Text>
      ) : flow.kind !== 'api-key' && flow.instructions?.length ? (
        <ol className="list-inside list-decimal space-y-1">
          {flow.instructions.map((line) => (
            <li key={line}>
              <InstructionLine line={line} />
            </li>
          ))}
        </ol>
      ) : null}

      {(flow.url || (flow.kind === 'pkce' && !showManual)) && (
        <div className="flex flex-wrap gap-x-3 gap-y-2">
          {flow.url && (
            <Button variant="meta-picker" onClick={auth.openSignInPage}>
              Open sign-in page
            </Button>
          )}
          {flow.kind === 'pkce' && !showManual && (
            <Button variant="meta-picker" onClick={() => setManual(true)}>
              Enter redirect URL
            </Button>
          )}
        </div>
      )}
      {flow.kind === 'pkce' && showManual && (
        <div className="space-y-2">
          <label className="block" htmlFor="provider-redirect-url">
            <Text variant="label">Redirect URL</Text>
          </label>
          <Input
            id="provider-redirect-url"
            value={auth.redirectUrl}
            inputMode="url"
            autoCapitalize="off"
            autoCorrect="off"
            spellCheck={false}
            placeholder="https://…?code=…"
            onChange={(event) => auth.setRedirectUrl(event.target.value)}
          />
        </div>
      )}

      {flow.kind === 'api-key' && (
        <div className="space-y-2">
          <label className="block" htmlFor="provider-api-key">
            <Text variant="label">API key</Text>
          </label>
          <Input
            id="provider-api-key"
            type="password"
            value={auth.apiKey}
            autoCapitalize="off"
            autoCorrect="off"
            spellCheck={false}
            placeholder="sk-…"
            onChange={(event) => auth.setApiKey(event.target.value)}
          />
          {flow.fields?.map((field) => (
            <div key={field.id} className="space-y-2">
              <label className="block" htmlFor={`provider-field-${field.id}`}>
                <Text variant="label">
                  {field.optional ? `${field.label} (optional)` : field.label}
                </Text>
              </label>
              <Input
                id={`provider-field-${field.id}`}
                type={field.secret ? 'password' : 'text'}
                value={auth.fieldValues[field.id] ?? ''}
                autoCapitalize="off"
                autoCorrect="off"
                spellCheck={false}
                onChange={(event) => auth.setFieldValue(field.id, event.target.value)}
              />
            </div>
          ))}
          {flow.fields?.length && flow.instructions?.[1] ? (
            <Text as="p" variant="description" className="break-words">
              {flow.instructions[1]}
            </Text>
          ) : null}
        </div>
      )}

      <div className="flex flex-col gap-2 sm:flex-row">
        {flow.kind === 'pkce' && showManual && (
          <Button
            className="flex-1"
            disabled={!auth.redirectUrl.trim() || busy}
            onClick={() => void auth.finishPkce()}
          >
            {busy ? 'Finishing…' : 'Finish sign-in'}
          </Button>
        )}
        {flow.kind === 'api-key' && (
          <Button
            className="flex-1"
            disabled={!auth.apiKey.trim() || busy}
            onClick={() => void auth.finishApiKey()}
          >
            {busy ? 'Saving…' : 'Save key'}
          </Button>
        )}
        <Button variant="outline" className="flex-1" onClick={() => void auth.cancelFlow()}>
          Cancel
        </Button>
      </div>
    </div>
  );
}

/**
 * Everything the gateway has to SAY about one provider, painted inside that
 * provider's own card: its last verdict and the sign-in step it is in the
 * middle of.
 *
 * This is the whole point of scoping a `ProviderMessage`. A banner at the top
 * of the panel announced "Z.ai (Coding Plan): signed out." above a list where
 * that provider already carries its own red dot, and the API-key form for ONE
 * provider sat above EVERY provider's row — so the screen asked for a key
 * without saying whose. It sits outside the collapsible body on purpose: a
 * running sign-in must not be hideable, and a verdict must be readable without
 * expanding anything.
 */
export function ProviderNotice({
  auth,
  provider,
}: {
  auth: ProviderAuth;
  provider: RouterProvider;
}) {
  const err = auth.err?.providerId === provider.id ? auth.err : null;
  const note = auth.note?.providerId === provider.id ? auth.note : null;
  const isFlowing = auth.flow?.provider_id === provider.id;
  if (!err && !note && !isFlowing) return null;

  return (
    <div className="space-y-2 border-t border-edge-strong p-3">
      {err && <Alert variant="destructive">{err.text}</Alert>}
      {note && <Alert variant="success">{note.text}</Alert>}
      {isFlowing && <ProviderFlowPanel key={auth.flow?.flow_id} auth={auth} />}
    </div>
  );
}

/**
 * What adding this preset will ask for next, in the user's words.
 *
 * A local runtime says only what it is. The address it listens on is the very
 * question the next step asks, and carrying it here put a URL in the middle of
 * a list of plain sentences; the field that wants it still offers it as its
 * default.
 */
export function presetHint(preset: ProviderPreset): string {
  if (preset.is_local) return 'Local runtime';
  if (preset.auth_kind === 'oauth') return 'Sign in';
  if (preset.auth_kind === 'command') return 'Machine credential';
  return 'API key';
}

/**
 * Add a provider TO THE GATEWAY'S MACHINE, from the panel's own band.
 *
 * A provider is not a client setting: the daemon writes it into its own config
 * next to its own credentials, so this picker only offers what that machine
 * reported as missing, and the add is finished by the very same flow panel a
 * sign-in uses.
 *
 * THE VERB OPENS A BAND, NEVER A SECOND DIALOG. The list used to be a sheet over
 * the settings dialog — a dialog standing on the dialog it was opened from,
 * reported over its own screenshot — and before that a bordered panel standing
 * permanently open under the provider list, so the accounts the panel was opened
 * FOR ended below a form for an account that does not exist yet. A disclosure is
 * neither: nothing of it paints until this verb is pressed, what paints then is
 * one more band of the Providers panel, and the same verb closes it again.
 *
 * A machine with every provider already configured has no button at all — the
 * panel asks the gateway BEFORE it paints, and renders nothing until the answer
 * is a non-empty list.
 */
export function AddProviderButton({
  auth,
  isOpen,
  onToggle,
}: {
  auth: ProviderAuth;
  /** Whether the picker band is open; the panel holding both owns that state. */
  isOpen: boolean;
  onToggle: () => void;
}) {
  const { presets, loadPresets, pending } = auth;

  // Only the daemon knows what is still addable, so ask on mount — and again
  // whenever a removal puts a preset back in play (`presets` drops to `null`).
  // A failed probe answers `[]`, which is why this can never loop.
  useEffect(() => {
    if (presets === null && pending !== 'presets') void loadPresets();
  }, [presets, pending, loadPresets]);

  // Unasked, or every provider this machine knows is already configured.
  if (presets === null || presets.length === 0) return null;

  return (
    /* The + and − share the disclosure rail of the provider rows below. */
    <Button
      size="icon"
      variant="ghost"
      align="trailing"
      aria-label={isOpen ? 'Hide the providers this machine can add' : 'Add a provider'}
      title={isOpen ? 'Hide the providers this machine can add' : 'Add a provider to this machine'}
      aria-expanded={isOpen}
      onClick={onToggle}
    >
      {isOpen ? <MinusIcon className="size-4" /> : <PlusIcon className="size-4" />}
    </Button>
  );
}

/**
 * WHAT THIS MACHINE CAN STILL BE GIVEN, as a band of the Providers panel.
 *
 * The panel mounts this only while `AddProviderButton` holds it open, so every
 * opening starts at the list again. A local runtime is the one preset that asks
 * a question first — LM Studio and Ollama listen wherever that machine put them,
 * so the address is editable before the add, and resolved THERE, not on this
 * device.
 *
 * The rows are COMPACT and the band is one step of paper up from the panel:
 * these are offers standing above the accounts that already exist, not the
 * subject of the panel, and they read as work in progress between the verb that
 * opened them and the list they are about to join. It explains itself to nobody
 * — the column this panel stands in already names the machine whose config an
 * add is written into, so the offers open straight into the list.
 */
export function AddProviderPicker({ auth, onClose }: { auth: ProviderAuth; onClose: () => void }) {
  const { presets, pending } = auth;
  const [chosen, setChosen] = useState<ProviderPreset | null>(null);
  const [baseUrl, setBaseUrl] = useState('');

  // The verb and this band appear and vanish together.
  if (presets === null || presets.length === 0) return null;

  const busy = chosen !== null && pending === `add:${chosen.id}`;

  if (chosen)
    return (
      <AddProviderBand>
        <div className="space-y-3 px-3 pb-3 sm:px-4">
          <div className="space-y-2">
            <label className="block" htmlFor="add-provider-base-url">
              <Text variant="label">Where {chosen.label} listens on that machine</Text>
            </label>
            <Input
              id="add-provider-base-url"
              value={baseUrl}
              inputMode="url"
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              placeholder={chosen.base_url ?? 'http://localhost:1234/v1'}
              onChange={(event) => setBaseUrl(event.target.value)}
            />
            <Text as="p" variant="description" className="break-words">
              Leave it blank for {chosen.base_url ?? 'the default'}. The gateway resolves this
              address, not this device.
            </Text>
          </div>
          <div className="flex flex-col gap-2 sm:flex-row">
            <Button
              className="flex-1"
              disabled={busy}
              onClick={() => {
                void (async () => {
                  await auth.addProvider(chosen, baseUrl.trim() || undefined);
                  setBaseUrl('');
                  onClose();
                })();
              }}
            >
              {busy ? 'Adding…' : `Add ${chosen.label}`}
            </Button>
            <Button
              variant="outline"
              className="flex-1"
              disabled={busy}
              onClick={() => setChosen(null)}
            >
              Back
            </Button>
          </div>
        </div>
      </AddProviderBand>
    );

  return (
    <AddProviderBand>
      <div className="space-y-2 px-3 pb-3 sm:px-4">
        {presets.map((preset) => {
          const adding = pending === `add:${preset.id}`;
          return (
            <Item
              key={preset.id}
              variant="outline"
              size="sm"
              disabled={adding}
              onClick={() => {
                if (preset.is_local) {
                  setBaseUrl('');
                  setChosen(preset);
                  return;
                }
                void (async () => {
                  await auth.addProvider(preset);
                  onClose();
                })();
              }}
            >
              {/* The whole row is the press; a long provider name can wrap beside its hint. */}
              <span className="flex min-w-0 flex-1 items-baseline gap-3">
                <Text variant="label" className="min-w-0 flex-1 [overflow-wrap:anywhere]" title={preset.label}>
                  {preset.label}
                </Text>
                <Text variant="meta" className="shrink-0">
                  {adding ? 'Adding…' : presetHint(preset)}
                </Text>
              </span>
            </Item>
          );
        })}
      </div>
    </AddProviderBand>
  );
}

/**
 * THE OFFERS STAND IN THEIR OWN NAMED, TINTED BLOCK. `bg-panel-2` equals the panel
 * in the shipped themes, so the offers read as more accounts. Reported over a
 * phone screenshot: the plus's list must look apart from the active providers.
 */
function AddProviderBand({ children }: { children: ReactNode }) {
  return (
    <section className="bg-level-project">
      <Text as="h5" variant="group" className="block px-3 pb-2 pt-3 sm:px-4">
        Add a provider
      </Text>
      {children}
    </section>
  );
}

/**
 * WHICH MODEL a rank runs on, hung under the cell that asked for it.
 *
 * A rank belongs to a model, not to an account — the gateway routes to
 * `<provider>/<model>` — so the rank verb opens this list instead of committing
 * a guess, the same way the machines panel binds an address. The model already
 * holding the rank wears `in use`, and the fallback list carries the one verb
 * that takes a rank back off.
 */
function ProviderModelMenu({
  provider,
  role,
  at,
  onDismiss,
  onSelect,
  onClear,
}: {
  provider: RouterProvider;
  role: ModelRole;
  at: MenuPosition;
  onDismiss: () => void;
  onSelect: (model: string) => void;
  onClear: () => void;
}) {
  const isHeld = role === 'fallback' ? provider.is_fallback : provider.is_default;
  const held = role === 'fallback' ? provider.fallback_model : provider.default_model;
  const models = preferredModelFirst(
    provider.models,
    held ?? provider.default_model ?? provider.fallback_model,
  );
  return (
    <DropdownMenu open onOpenChange={onDismiss}><DropdownMenuContent label={`Models on ${provider.label}`} at={at}>
      <DropdownMenuLabel>
        {role === 'fallback'
          ? `Fall back to ${provider.label} on…`
          : `Run every turn on ${provider.label}…`}
      </DropdownMenuLabel>
      {models.map((model) => (
        <DropdownMenuItem
          key={model}
          title={model}
          badge={isHeld && model === held ? 'in use' : undefined}
          icon={
            role === 'fallback' ? <SortIcon className="size-4" /> : <StarIcon className="size-4" />
          }
          onSelect={() => onSelect(model)}
        />
      ))}
      {role === 'fallback' && provider.is_fallback && (
        <DropdownMenuItem
          title="Clear fallback"
          hint="Every turn stays on the default provider"
          variant="destructive"
          onSelect={onClear}
        />
      )}
    </DropdownMenuContent></DropdownMenu>
  );
}

/** The simplified thinking levels, lightest first. */
export const THINKING_LEVELS = ['quick', 'balanced', 'deep'] as const;

/** The session setting that a provider's thinking default fills. */
export type ThinkingSetting = 'reasoning_level' | 'reasoning_effort';

/**
 * What the thinking-default menu of `provider` lists, as the TUI does. Simplified
 * thinking modes list `reasoning_level`. With them off, a provider whose models
 * offer exact rungs lists those rungs through `reasoning_effort`.
 */
export function providerThinkingChoices(
  provider: RouterProvider,
  simplified: boolean | null | undefined,
): { setting: ThinkingSetting; choices: readonly string[]; current: string | null } {
  const rungs = [
    ...new Set((provider.model_details ?? []).flatMap((model) => model.reasoning_effort_options ?? [])),
  ];
  if (simplified === false && rungs.length > 0)
    return { setting: 'reasoning_effort', choices: rungs, current: provider.reasoning_effort ?? null };
  return { setting: 'reasoning_level', choices: THINKING_LEVELS, current: provider.reasoning_level ?? null };
}

/**
 * The DEFAULT THINKING LEVEL of sessions on one provider. The session footer
 * changes only its own session; this sets the level that every session on the
 * provider starts with.
 */
function ProviderThinkingMenu({
  provider,
  simplified,
  at,
  onDismiss,
  onSelect,
}: {
  provider: RouterProvider;
  simplified: boolean | null | undefined;
  at: MenuPosition;
  onDismiss: () => void;
  onSelect: (setting: ThinkingSetting, value: string | null) => void;
}) {
  const { setting, choices, current } = providerThinkingChoices(provider, simplified);
  return (
    <DropdownMenu open onOpenChange={onDismiss}><DropdownMenuContent label={`Thinking on ${provider.label}`} at={at}>
      <DropdownMenuLabel>{`Default thinking on ${provider.label}…`}</DropdownMenuLabel>
      {choices.map((choice) => (
        <DropdownMenuItem
          key={choice}
          title={choice}
          badge={choice === current ? 'in use' : undefined}
          icon={<ThinkingIcon className="size-4" />}
          onSelect={() => onSelect(setting, choice)}
        />
      ))}
      {current && (
        <DropdownMenuItem
          title="Use the built-in level"
          hint="Sessions on this provider use the gateway's built-in level"
          variant="destructive"
          onSelect={() => onSelect(setting, null)}
        />
      )}
    </DropdownMenuContent></DropdownMenu>
  );
}

/**
 * THE PROVIDER ACCOUNTS, one pressable disclosure each — the same slab a
 * machine gets, slid the same way.
 *
 * A provider has sign-in status and routing actions. Only user-owned providers
 * can be removed. Actions stay under the trailing edge; pressing a signed-in
 * row opens that account's limits.
 * The collapsed row keeps only the most urgent number so the fleet remains
 * scannable.
 *
 * Opening also asks the gateway for a fresh verdict and quota. A signed-out
 * row still goes straight to sign-in because it has no account report yet.
 *
 * `focusId` names the provider that a model picker Sign in button opened (#406).
 * Its row scrolls into view once, takes keyboard focus and stays marked selected.
 */
export function ProviderRows({ auth, focusId }: { auth: ProviderAuth; focusId?: string }) {
  const { providers, pending } = auth;
  // Reset hints are coarse: render once a minute.
  const now = useClock(true, 60_000);
  const [expanded, setExpanded] = useState<Set<string>>(() => new Set());
  const [removing, setRemoving] = useState<string | null>(null);
  /** The provider whose model list is open, the rank it will tag, and where it hangs. */
  const [tagging, setTagging] = useState<{ id: string; role: ModelRole; at: MenuPosition } | null>(
    null,
  );
  /** The provider whose thinking-default menu is open, and where it hangs. */
  const [thinkingAt, setThinkingAt] = useState<{ id: string; at: MenuPosition } | null>(null);
  // Escape unwinds THIS row's own surface first. Settings closes itself on an
  // Escape it hears on the window, so a menu opened inside it would leave with
  // the whole dialog on one keystroke; a capture listener always runs before
  // that one, whatever order the two mounted in.
  useEffect(() => {
    if (removing === null && tagging === null && thinkingAt === null) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setRemoving(null);
      setTagging(null);
      setThinkingAt(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [removing, tagging, thinkingAt]);

  /** Hang this provider's models under the cell the press came from. */
  function openModels(provider: RouterProvider, role: ModelRole, anchor: HTMLElement) {
    const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
    if (at) setTagging({ id: provider.id, role, at });
  }

  /** Hang this provider's thinking levels under the cell the press came from. */
  function openThinking(provider: RouterProvider, anchor: HTMLElement) {
    const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
    if (at) setThinkingAt({ id: provider.id, at });
  }

  const rows = defaultFirstProviders(providers ?? []);
  // The open provider, re-read from the live list: the row it was opened from is
  // replaced whenever a status answers or a rank moves.
  const tagged = tagging ? (rows.find((row) => row.id === tagging.id) ?? null) : null;
  const thinkingRow = thinkingAt ? (rows.find((row) => row.id === thinkingAt.id) ?? null) : null;
  const focusRef = useRef<HTMLButtonElement | null>(null);
  const hasFocused = useRef(false);
  const isFocusShown = rows.some((row) => row.id === focusId);
  // The fleet can paint after this panel mounts, so the row moves into view when it exists.
  useEffect(() => {
    if (!isFocusShown || hasFocused.current) return;
    hasFocused.current = true;
    focusRef.current?.scrollIntoView?.({ block: 'center' });
    focusRef.current?.focus({ preventScroll: true });
  }, [isFocusShown]);

  return (
    // No rows leave this div empty; hidden, it adds no second rule under its band's divider.
    <div className="divide-y divide-edge empty:hidden">
      {rows.map((provider) => {
        const authed = isProviderAuthed(provider);
        const rejected = providerAuthState(provider) === 'rejected';
        const isProbing = pending === `status:${provider.id}`;
        const mark = providerQuotaMark(provider);
        const isOpen = authed && expanded.has(provider.id);
        const panelId = `provider-limits-${provider.id}`;
        const hasLimits = (provider.limits?.dynamic?.limits ?? []).some(
          (row) => !!(row.presentation?.label ?? row.label),
        );

        if (removing === provider.id && !provider.is_managed)
          return (
            // Removing also signs out: the daemon runs the provider's logout and
            // drops its config entry, for every paired device.
            <ItemConfirm
              key={provider.id}
              question={`Remove ${provider.label}?`}
              confirmLabel="Yes, remove"
              isBusy={pending === `remove:${provider.id}`}
              onKeep={() => setRemoving(null)}
              onConfirm={() => {
                setRemoving(null);
                void auth.removeProvider(provider);
              }}
            />
          );

        // THE VERBS OF THIS ACCOUNT, waiting under its own row's trailing edge.
        // A rank verb needs a model to land on, so a provider that reports none
        // carries neither; the default provider cannot also hold the fallback,
        // which is the whole point of a fallback.
        const actions: SwipeAction[] = [];
        if (provider.models.length > 0)
          actions.push({
            key: 'default',
            label: 'Default',
            name: 'Make default',
            icon: <StarIcon className="size-4" />,
            // A RANK rather than an edit, so it wears the amber every rank mark
            // in this app wears — the same slab `Primary` has.
            tone: 'accent',
            onSelect: (anchor) => openModels(provider, 'default', anchor),
          });
        if (authed)
          actions.push({
            key: 'refresh',
            label: 'Refresh',
            icon: <RefreshIcon isBusy={isProbing} className="size-4" />,
            onSelect: () => {
              if (!pending) void auth.recheck(provider.id);
            },
          });
        if (authed && provider.auth_kind === 'oauth')
          actions.push({
            key: 'sign-in-again',
            label: 'Reconnect',
            icon: <AccountKeyIcon className="size-4" />,
            onSelect: () => {
              if (!pending) void auth.signIn(provider);
            },
          });
        // An Alibaba plan reads its quota through an Alibaba Cloud sign-in.
        const cloud = authed ? provider.status?.console : undefined;
        if (cloud)
          actions.push({
            key: 'console',
            label: cloud === 'linked' ? 'Disconnect cloud' : 'Connect cloud',
            name:
              cloud === 'linked'
                ? 'Disconnect the Alibaba Cloud account'
                : 'Connect the Alibaba Cloud account',
            icon: <AccountKeyIcon className="size-4" />,
            onSelect: () => {
              if (pending) return;
              if (cloud === 'linked') void auth.disconnectConsole(provider);
              else void auth.signIn(provider, 'console');
            },
          });
        if (provider.models.length > 0 && !provider.is_default)
          actions.push({
            key: 'fallback',
            label: 'Fallback',
            name: 'Make fallback',
            icon: <SortIcon className="size-4" />,
            onSelect: (anchor) => openModels(provider, 'fallback', anchor),
          });
        // The thinking level that sessions on this provider start with. The session
        // footer changes only its own session.
        if (provider.models.length > 0)
          actions.push({
            key: 'thinking',
            label: 'Thinking',
            name: 'Default thinking',
            icon: <ThinkingIcon className="size-4" />,
            onSelect: (anchor) => openThinking(provider, anchor),
          });
        if (!provider.is_managed)
          actions.push({
            key: 'remove',
            label: 'Remove',
            icon: <TrashIcon className="size-4" />,
            tone: 'danger',
            onSelect: () => setRemoving(provider.id),
          });

        return (
          <div key={provider.id}>
            <SwipeActions
              label={provider.label}
              actions={actions}
              alignMenuWithHeader
              // A signed-out account has one verb and nothing to fold, so the verb is a
              // real button and the row carries no chevron.
              trailing={
                !authed && (
                  <span className="flex items-center pe-3 sm:pe-4">
                    <Button
                      variant="meta"
                      size="sm"
                      aria-label={`${rejected ? 'Connect' : 'Sign in to'} ${provider.label}`}
                      onClick={() => void auth.signIn(provider)}
                    >
                      {rejected ? 'Connect' : 'Sign in'}
                    </Button>
                  </span>
                )
              }
            >
              <div className="min-w-0">
                <Item
                  ref={provider.id === focusId ? focusRef : undefined}
                  selected={provider.id === focusId}
                  aria-current={provider.id === focusId || undefined}
                  className="min-w-0 gap-3"
                  aria-expanded={authed ? isOpen : undefined}
                  aria-controls={authed && isOpen ? panelId : undefined}
                  onClick={() => {
                    if (!authed) {
                      void auth.signIn(provider);
                      return;
                    }
                    setExpanded((current) => {
                      const next = new Set(current);
                      if (isOpen) next.delete(provider.id);
                      else next.add(provider.id);
                      return next;
                    });
                    if (!isOpen) void auth.recheck(provider.id);
                  }}
                >
                  <ProviderSummary
                    provider={provider}
                    detail={providerRowLine(provider)}
                    isAlarm={rejected}
                    mark={authed ? (mark ?? '') : null}
                    isOpen={authed ? isOpen : undefined}
                  />
                </Item>
              </div>
            </SwipeActions>
            <CollapsibleContent open={isOpen} id={panelId}>
              <div
                role="region"
                aria-label={`${provider.label} limits`}
                className="space-y-2 border-t border-edge-strong bg-panel-2 p-3"
              >
                <Text as="p" variant="section">
                  Limits
                </Text>
                {hasLimits ? (
                  <ProviderLimitMeters provider={provider} now={now} />
                ) : !isProbing ? (
                  <Text as="p" variant="description">
                    {provider.limits?.dynamic?.note ?? 'No limits reported.'}
                  </Text>
                ) : null}
                {authed && provider.id === 'openai-codex' && (
                  <ProviderLimitReset
                    credits={provider.limits?.dynamic?.reset_credits}
                    isChecking={isProbing}
                    hasPending={
                      !!provider.limits?.dynamic?.reset_credits?.account_id &&
                      auth.hasPendingReset(
                        provider.id,
                        provider.limits.dynamic.reset_credits.account_id,
                      )
                    }
                    onConsume={(accountId) => auth.resetLimits(provider.id, accountId)}
                  />
                )}
              </div>
            </CollapsibleContent>
            <ProviderNotice auth={auth} provider={provider} />
          </div>
        );
      })}
      {tagged && tagging && (
        <ProviderModelMenu
          provider={tagged}
          role={tagging.role}
          at={tagging.at}
          onDismiss={() => setTagging(null)}
          onSelect={(model) => {
            setTagging(null);
            void auth.tagModel(tagging.role, tagged, model);
          }}
          onClear={() => {
            setTagging(null);
            void auth.clearFallback(tagged);
          }}
        />
      )}
      {thinkingRow && thinkingAt && (
        <ProviderThinkingMenu
          provider={thinkingRow}
          simplified={auth.simplifiedThinking}
          at={thinkingAt.at}
          onDismiss={() => setThinkingAt(null)}
          onSelect={(setting, value) => {
            setThinkingAt(null);
            void auth.setThinking(thinkingRow, setting, value);
          }}
        />
      )}
    </div>
  );
}
