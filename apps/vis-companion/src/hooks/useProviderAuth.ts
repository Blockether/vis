import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import type { ProviderAuth, ProviderFleet, ProviderMessage, ThinkingSetting } from '@/components/ProviderAuth/provider-auth';
import { onRouterRefresh, type GatewayClient } from '@/lib/gateway';
import { clientAuthFlow, watchAuth, type AuthWatch } from '@/lib/oauth';
import type { AuthFlow } from '@/lib/types';
import type { ProviderAccount, ProviderAdd, ProviderAuthPurpose, ProviderPreset, RouterProvider } from '@/lib/wire.generated';

/** The account argument of a sign-in call: none for the primary path. */
function accountArgs(account: string | undefined): [] | [string] {
  return account ? [account] : [];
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
          setErr((e as Error).message, provider.id);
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
    async (preset: Pick<ProviderPreset, 'id' | 'label' | 'auth_kind'>, baseUrl?: string, custom?: Pick<ProviderAdd, 'api_style' | 'models'>) => {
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
