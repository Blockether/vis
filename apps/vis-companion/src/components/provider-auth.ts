import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import { onRouterRefresh, type GatewayClient } from '../lib/gateway';
import type {
  AuthFlow,
  ProviderPreset,
  RouterProvider,
} from '../lib/types';
import type { ProviderAccount, ProviderAuthPurpose, ProviderReport, ProviderResetOutcome } from '../lib/wire.generated';
import { accountErrorText } from '../lib/provider-accounts';
import { humanMs, legacyQuotaValue } from './provider-limits';
import { clientAuthFlow, watchAuth, type AuthWatch } from '../lib/oauth';
import { CircleAlertIcon, CircleCheckIcon, CircleDashedIcon, CircleXIcon } from './icons';

/** The account argument of a sign-in call: none for the primary path. */
function accountArgs(account: string | undefined): [] | [string] {
  return account ? [account] : [];
}

/** The daemon classifies live evidence once; every surface only paints it. */
export function providerAuthState(provider: RouterProvider): ProviderAccount['status']['auth_state'] {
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
    case 'signed_out':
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
  /**
   * `purpose` `console` starts the Alibaba Cloud sign-in that reads a plan quota.
   * `account` signs in that account the person chose; without it, the primary.
   */
  signIn: (provider: RouterProvider, purpose?: ProviderAuthPurpose['purpose'], account?: ProviderAccount) => Promise<void>;
  /** Add an account with a label; it starts signed out. Throws what the gateway refused. */
  addAccount: (provider: RouterProvider, label: string) => Promise<void>;
  /** Sign one account out. Throws what the gateway refused. */
  signOutAccount: (provider: RouterProvider, account: ProviderAccount) => Promise<void>;
  /** The live limits of one account. */
  accountLimits: (provider: RouterProvider, account: ProviderAccount) => Promise<ProviderReport>;
  /** End the Alibaba Cloud sign-in of an Alibaba plan. Its API key stays. */
  disconnectConsole: (provider: RouterProvider) => Promise<void>;
  recheck: (providerId: string) => Promise<void>;
  resetLimits: (providerId: string, accountId: string) => Promise<ProviderResetOutcome['outcome']>;
  hasPendingReset: (providerId: string, accountId: string) => boolean;
  finishPkce: () => Promise<void>;
  finishApiKey: () => Promise<void>;
  cancelFlow: () => Promise<void>;
  /** A sign-in that waits for the person: same account as `label`, or a new one. */
  sameAccount: { flow: AuthFlow; label: string } | null;
  /** Send the person's answer; `null` forgets the sign-in. */
  answerSameAccount: (answer: 'same' | 'new' | null) => Promise<void>;
  openSignInPage: () => void;
  /**
   * Presets this machine can still add. `null` means nobody has asked the
   * gateway yet; an empty array is the daemon's answer that there is nothing
   * left to configure, and the picker must not exist at all.
   */
  presets: ProviderPreset[] | null;
  loadPresets: () => Promise<void>;
  addProvider: (preset: ProviderPreset, baseUrl?: string, custom?: Pick<ProviderPreset, 'api_style' | 'models'>) => Promise<void>;
  removeProvider: (provider: RouterProvider) => Promise<void>;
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

// A gateway restart can lose the last complete report while this view stays open.
function keepQuota(previous: RouterProvider | undefined, row: RouterProvider): RouterProvider {
  if (!previous || !['alibaba-token-plan', 'alibaba-coding-plan'].includes(row.id) ||
      previous.base_url !== row.base_url || previous.status?.console !== row.status?.console ||
      row.status?.is_authenticated === false) return row;
  const old = previous.limits;
  const next = row.limits;
  if (!old?.dynamic?.limits?.length || !next || !['ok', 'error'].includes(next.status ?? '')) return row;
  if (next.fetched_at && old.fetched_at && next.fetched_at < old.fetched_at) {
    return { ...row, limits: old };
  }
  if (next.status === 'ok' && old.dynamic.limits.every(prior => next.dynamic?.limits?.some(
    item => item.id === prior.id && (!prior.window?.resets_at || item.window?.resets_at),
  ))) return row;
  return { ...row, limits: { ...old, dynamic: {
    ...old.dynamic, note: 'Showing the last known usage; the refresh failed or was incomplete.',
  } } };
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
  enabled = true,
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

  const generation = useRef(0);
  const [scope, setScope] = useState({ client, contextSessionId });
  if (scope.client !== client || scope.contextSessionId !== contextSessionId) {
    setScope({ client, contextSessionId });
    setProviders(client.cachedRouter(contextSessionId));
    setErrMessage(null);
  }
  useEffect(() => () => { generation.current++; }, [client, contextSessionId]);
  const publish = useCallback((rows: RouterProvider[]) => {
    setProviders(previous => rows.map(row => keepQuota(previous?.find(p => p.id === row.id), row)));
    setErr(null);
  }, [setErr]);
  const reload = useCallback(
    async (signal?: AbortSignal, opts?: { force?: boolean; live?: boolean; probe?: 'all' }) => {
      const request = ++generation.current;
      const options = contextSessionId ? { ...opts, contextSessionId } : opts;
      await client.router(signal, options).then((rows) => {
        if (signal?.aborted || request !== generation.current) return;
        publish(rows);
      }).catch((e) => {
        if (signal?.aborted || request !== generation.current) return;
        setErr((e as Error).message);
        setProviders(previous => previous ?? []);
      });
    },
    [client, contextSessionId, setErr, publish],
  );

  const refresh = useCallback(async () => {
    setPending('reload');
    setNote(null);
    await (async () => {
      await reload(undefined, { probe: 'all' });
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
            const updated = keepQuota(row, { ...row, limits });
            if (updated.limits !== limits) return updated;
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
            return updated;
          }) ?? rows,
        );
      }, contextSessionId),
    [client, contextSessionId],
  );

  useEffect(() => {
    if (!enabled) return;
    const controller = new AbortController();
    void reload(controller.signal, live ? { live } : undefined);
    return () => controller.abort();
  }, [reload, live, enabled]);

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
        generation.current++;
        publish(rows);
      }),
    [client, contextSessionId, reload, publish],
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
  // A sign-in whose workspace id another account has waits for the person's answer.
  const [sameAccount, setSameAccount] = useState<{ flow: AuthFlow; label: string } | null>(null);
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
  const [activeScope, setActiveScope] = useState(scope);
  if (activeScope !== scope) {
    setActiveScope(scope);
    setFlow(null);
    setRedirectUrl('');
    setApiKeyValue('');
    setFieldValues({});
  }
  useLayoutEffect(() => {
    fieldValuesRef.current = fieldValues;
  }, [fieldValues]);
  useEffect(() => () => {
    startGeneration.current += 1;
    stopPolling();
  }, [scope, stopPolling]);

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
                  ...accountArgs(started.account),
                )
              : clientRef.current.completeProviderAuth(
                  started.provider_id,
                  started.flow_id,
                  input,
                  ...accountArgs(started.account),
                ),
          poll: async () => {
            const verdict = await clientRef.current.pollProviderAuth(
              started.provider_id,
              started.flow_id,
              ...accountArgs(started.account),
            );
            const lines = verdict.instructions;
            // A provider's own sign-in prints its lines while it runs; show the latest.
            if (verdict.status === 'pending' && lines?.length)
              setFlow((current) =>
                current?.flow_id === started.flow_id ? { ...current, instructions: lines } : current,
              );
            return verdict;
          },
          cancel: () =>
            clientRef.current.cancelProviderAuth(
              started.provider_id,
              started.flow_id,
              ...accountArgs(started.account),
            ),
        },
        (verdict) => {
          setFlow(null);
          setErr(null);
          setRedirectUrl('');
          setApiKey('');
          if (verdict.status === 'confirm-account') {
            setSameAccount({ flow: started, label: verdict.label ?? 'another account' });
            return;
          }
          if (verdict.status === 'ok') {
            setNote(
              started.purpose === 'console'
                ? 'Connected the Alibaba Cloud account.'
                : started.account_label
                  ? `Signed in to ${started.provider_id} as ${started.account_label}.`
                  : `Signed in to ${started.provider_id}.`,
              started.provider_id,
            );
            void reload(undefined, { force: true });
          } else setErr(verdict.message ?? 'Authorization failed.', started.provider_id);
        },
        (message) => setErr(message, started.provider_id),
      );
    },
    [reload, setApiKey, setErr, setFlow, setNote],
  );

  const signIn = useCallback(
    async (provider: RouterProvider, purpose?: ProviderAuthPurpose['purpose'], account?: ProviderAccount) => {
      const generation = ++startGeneration.current;
      stopPolling();
      setFlow(null);
      setPending(`auth:${provider.id}`);
      setErr(null);
      setNote(null);
      setRedirectUrl('');
      setApiKey('');
      await client.startProviderAuth(
        provider.id,
        contextSessionId,
        purpose,
        ...accountArgs(account?.account),
      ).then((started) => {
        if (generation !== startGeneration.current) {
          void client
            .cancelProviderAuth(started.provider_id, started.flow_id, ...accountArgs(account?.account))
            .catch(() => {});
          return;
        }
        let url = started.url;
        if (url == null) url = started.verification_uri;
        const presented = clientAuthFlow(
          account
            ? { ...started, url, account: account.account, account_label: account.label }
            : { ...started, url },
          client.base,
        );
        setFlow(presented);
        watchFlow(presented);
      }).catch((e) => {
        if (generation === startGeneration.current)
          setErr(account ? accountErrorText(e) : (e as Error).message, provider.id);
      }).finally(() => {
        if (generation === startGeneration.current) setPending(null);
      });
    },
    [client, contextSessionId, setApiKey, setErr, setFlow, setNote, setPending, stopPolling, watchFlow],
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
              row.id === providerId && row.limits
                ? {
                    ...row,
                    limits: {
                      ...row.limits,
                      dynamic: {
                        ...row.limits.dynamic,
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

  /** Add an account with a label. A failure reaches the caller, which shows it on the form. */
  const addAccount = useCallback(
    async (provider: RouterProvider, label: string) => {
      const added = await client.addProviderAccount(provider.id, label);
      setNote(`Added the account ${added.label ?? label}. Sign in to use it.`, provider.id);
      await reload(undefined, { force: true });
    },
    [client, reload, setNote],
  );

  /** Sign one account out. A failure reaches the caller, which shows it on that account. */
  const signOutAccount = useCallback(
    async (provider: RouterProvider, account: ProviderAccount) => {
      await client.logoutProviderAccount(provider.id, account.account);
      setNote(`Signed out of ${account.label}.`, provider.id);
      await reload(undefined, { force: true });
    },
    [client, reload, setNote],
  );

  const accountLimits = useCallback(
    (provider: RouterProvider, account: ProviderAccount) =>
      client.providerAccountLimits(provider.id, account.account),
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
  }, [setApiKey, setFlow, setPending, stopPolling]);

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
    async (preset: ProviderPreset, baseUrl?: string, custom?: Pick<ProviderPreset, 'api_style' | 'models'>) => {
      setPending(`add:${preset.id}`);
      setErr(null);
      setNote(null);
      try {
        const rows = await client.addProvider(preset.id, baseUrl, custom);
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
  /** Send the person's answer; `null` forgets the sign-in. The app never answers alone. */
  const answerSameAccount = useCallback(
    async (answer: 'same' | 'new' | null) => {
      const asked = sameAccount;
      if (!asked) return;
      setSameAccount(null);
      const { provider_id: id, flow_id: flowId, account } = asked.flow;
      try {
        if (answer === null) {
          await client.cancelProviderAuth(id, flowId, ...accountArgs(account));
          return;
        }
        const verdict = await client.confirmProviderAccount(
          id,
          flowId,
          answer,
          ...accountArgs(account),
        );
        if (verdict.status === 'ok') {
          setNote(`Signed in to ${id}.`, id);
          void reload(undefined, { force: true });
        } else {
          if (verdict.message == null) setErr('Authorization failed.', id);
          else setErr(verdict.message, id);
        }
      } catch (e) {
        setErr((e as Error).message, id);
      }
    },
    [client, reload, sameAccount, setErr, setNote],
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
    addAccount,
    signOutAccount,
    accountLimits,
    disconnectConsole,
    recheck,
    resetLimits,
    hasPendingReset,
    finishPkce,
    finishApiKey,
    cancelFlow,
    sameAccount,
    answerSameAccount,
    openSignInPage: () => watchRef.current?.open(),
    presets,
    loadPresets,
    addProvider,
    removeProvider,
    simplifiedThinking,
    setThinking,
  };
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
