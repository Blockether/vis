import { useCallback, useEffect, useState, type KeyboardEvent as ReactKeyboardEvent } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { ModelPref, RouterProvider } from '../lib/types';
import { Alert } from '@/components/ui/alert';
import { CloseButton } from '@/components/ui/button';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Input } from '@/components/ui/input';
import { Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import { CheckIcon, SearchIcon } from '../components/icons';
import {
  ProviderLimitMeters,
  ProviderSummary,
  defaultFirstProviders,
  isProviderAuthed,
  preferredModelFirst,
  providerAuthState,
  providerStatusLine,
  useProviderFleet,
} from '../components/ProviderAuth';
import { providerQuotaMark } from '../components/provider-limits';
import { useClock } from '../lib/clock';
import { formatPin, pinText, pinnableAccounts } from '../lib/provider-accounts';

interface Props {
  client: GatewayClient;
  /** Session whose model preference a pick writes. */
  sid?: string;
  onClose: () => void;
  /** A pick, or null for Auto. */
  onPicked?: (pref: ModelPref | null) => void;
  /**
   * Choose mode, for a models setting: a pick goes here instead of the session pin.
   * Resolves true when the choice is saved.
   */
  onChoose?: (pref: ModelPref) => Promise<boolean>;
  pin?: ModelPref | null;
}

/**
 * The one line under a provider name. A rejected or degraded account says why, once;
 * a healthy one says how many models it has.
 */
function pickerDetail(provider: RouterProvider): { text: string; isAlarm: boolean } {
  const state = providerAuthState(provider);
  if (state === 'rejected' || state === 'degraded') {
    return { text: providerStatusLine(provider), isAlarm: true };
  }
  const count = `${provider.models.length} ${provider.models.length === 1 ? 'model' : 'models'}`;
  const limitsError = provider.limits?.error?.message;
  return { text: limitsError ? `${count} · ${limitsError}` : count, isAlarm: false };
}

/** Every word of the query is in the model or the provider name. */
function matchesQuery(provider: RouterProvider, model: string, words: string[]): boolean {
  const hay = `${model} ${provider.label} ${provider.id}`.toLowerCase();
  return words.every((word) => hay.includes(word));
}


/**
 * Pick the model this session runs on. Nothing here signs in or out: provider
 * ACCOUNTS — OAuth, API keys, sign-out, re-check — live in one place, the
 * gateway's settings, so a credential is never managed from two screens.
 *
 * This dialog reads the same cached `/v1/router` fleet those settings write, so
 * a sign-in there is reflected here without a refetch.
 */
export function ProviderRouterDialog({
  client,
  sid,
  onClose,
  onPicked,
  onChoose,
  pin,
}: Props) {
  // The session's project decides the providers that only projects register (#410).
  const fleet = useProviderFleet(client, sid);
  const { providers, err, note } = fleet;
  const [pinned, setPref] = useState<ModelPref | null>(null);
  const pref = onChoose ? null : pin === undefined ? pinned : pin;
  const canPick = Boolean(sid || onChoose);
  const [expanded, setExpanded] = useState<string | null>(null);
  const [picking, setPicking] = useState<string | null>(null);
  const [query, setQuery] = useState('');
  // Reset hints are coarse: render once a minute.
  const now = useClock(true, 60_000);

  const loadPref = useCallback(
    async (signal?: AbortSignal) => {
      if (!sid) return;
      try {
        const current = await client.sessionModel(sid, signal);
        if (signal) {
          if (signal.aborted) return;
        }
        setPref(current);
      } catch {
        // The fleet is the point of this dialog: an unreadable pin paints as
        // "no model pinned" instead of blocking the picker.
      }
    },
    [client, sid],
  );

  useEffect(() => {
    if (pin !== undefined) return;
    const controller = new AbortController();
    void loadPref(controller.signal);
    return () => controller.abort();
  }, [loadPref, pin]);

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || event.defaultPrevented) return;
      event.preventDefault();
      onClose();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onClose]);

  async function choose(next: ModelPref, key: string) {
    setPicking(key);
    await (async () => {
      if (await onChoose!(next)) onClose();
    })().finally(() => {
      setPicking(null);
    });
  }

  // `account` only when the person picked one; the gateway router picks otherwise.
  // A refused pick shows its error; the picker never tries another account.
  async function pick(provider: RouterProvider, model: string, account?: string) {
    if (onChoose) return choose({ provider: provider.id, model }, `${provider.id}:${model}`);
    if (!sid) return;
    setPicking(rowKey(provider.id, model, account));
    try {
      const next = await client.setSessionModel(sid, provider.id, model, account);
      setPref(next);
      if (next) {
        if (onPicked) onPicked(next);
      }
      onClose();
    } catch (e) {
      fleet.setErr((e as Error).message);
    }
    setPicking(null);
  }

  async function pickAuto() {
    if (!sid) return;
    setPicking(AUTO);
    try {
      setPref(await client.clearSessionModel(sid));
      onPicked?.(null);
      onClose();
    } catch (e) {
      fleet.setErr((e as Error).message);
    }
    setPicking(null);
  }

  const isPinned = (provider: RouterProvider, model: string, account?: string) =>
    pref?.provider === provider.id && pref?.model === model && (pref?.account ?? undefined) === account;

  // A signed-out account has nothing to pick; machine settings signs it in.
  const rows = defaultFirstProviders(providers ?? []).filter(isProviderAuthed);
  const hasModels = canPick && rows.some((provider) => provider.models.length > 0);
  const words = query.trim().toLowerCase().split(/\s+/).filter(Boolean);
  const matches = rows.flatMap((provider) =>
    provider.models
      .filter((model) => matchesQuery(provider, model, words))
      .map((model) => ({ provider, model })),
  );

  // Escape clears a search before it closes the picker; Enter takes the first match.
  function onSearchKey(event: ReactKeyboardEvent<HTMLInputElement>) {
    if (event.key === 'Escape' && query) {
      event.preventDefault();
      event.stopPropagation();
      event.nativeEvent.stopImmediatePropagation();
      setQuery('');
    } else if (event.key === 'Enter' && words.length > 0 && matches[0]) {
      event.preventDefault();
      void pick(matches[0].provider, matches[0].model);
    }
  }

  return (
    // A model pick is a QUESTION — six provider rows, and the models under one of
    // them — so it opens in the sheet a question opens in: up from the bottom edge,
    // as tall as it needs and no taller. It used to hand-roll its own scrim around a
    // panel pinned at 92% of the glass, which put half a phone of empty paper between
    // the last provider and the two verbs welded to its foot.
    //
    // The pin it writes belongs to ONE session (`setSessionModel`), so the sheet stands
    // in THAT session's pane (`within="session"`). Reported on a wide window: centred on
    // the whole application it straddled the session list beside the transcript, dimming
    // and covering a list this pick has nothing to do with.
    // A model setting belongs to no session, so its picker stands over the settings.
    <Dialog variant="fit" within={onChoose ? 'app' : 'session'} onOpenChange={onClose}>
      <DialogContent
        title="Model"
        // The pin, and only the pin: `Current: ` said what standing under the title of a
        // model picker already says, in 54px this band does not have to give.
        subtitle={(pref && pinText(pref, providers)) ?? (onChoose ? 'Choose a model' : 'No model pinned')}
        closeLabel="Close model picker"
        onClose={onClose}
      >
        {hasModels && (
          <div className="sticky top-0 z-10 shrink-0 border-b border-edge-strong bg-panel-2 px-3 py-3 sm:px-4">
            <Input
              type="search"
              enterKeyHint="go"
              autoCorrect="off"
              autoCapitalize="none"
              spellCheck={false}
              icon={<SearchIcon className="size-4" />}
              action={query && <CloseButton aria-label="Clear model search" onClick={() => setQuery('')} />}
              aria-label="Search models"
              placeholder="Search models"
              value={query}
              onChange={(event) => setQuery(event.target.value)}
              onKeyDown={onSearchKey}
            />
          </div>
        )}

        {(err || note) && (
          <div className="space-y-2 p-3 sm:p-4">
            {err && <Alert variant="destructive">{err.text}</Alert>}
            {note && <Alert variant="success">{note.text}</Alert>}
          </div>
        )}

        {providers === null && (
          <p className="py-6 text-center">
            <Text variant="description">Loading models…</Text>
          </p>
        )}

        {providers !== null && rows.length === 0 && (
          <p className="py-6 text-center">
            <Text variant="description">No signed-in providers.</Text>
          </p>
        )}

        {words.length > 0 ? (
          matches.length > 0 ? (
            <ul aria-label="Matching models" className="divide-y divide-edge">
              {matches.map(({ provider, model }) => (
                <li key={`${provider.id}:${model}`}>
                  <ModelRow
                    model={model}
                    aside={provider.label}
                    isActive={isPinned(provider, model)}
                    isBusy={picking === rowKey(provider.id, model)}
                    onPick={() => void pick(provider, model)}
                  />
                </li>
              ))}
            </ul>
          ) : (
            <p className="py-6 text-center">
              <Text variant="description">No model matches “{query.trim()}”.</Text>
            </p>
          )
        ) : (
          <div className="divide-y divide-edge">
            {sid && !onChoose && hasModels && (
              <ModelRow
                model="Auto"
                aside="Router picks"
                isActive={!pref}
                isBusy={picking === AUTO}
                onPick={() => void pickAuto()}
              />
            )}
            {rows.map((provider) => {
              const open = expanded === provider.id;
              const detail = pickerDetail(provider);

              return (
                <div key={provider.id}>
                  <Item
                    className="min-w-0 gap-3"
                    onClick={() => setExpanded(open ? null : provider.id)}
                    aria-expanded={open}
                  >
                    <ProviderSummary
                      provider={provider}
                      detail={detail.text}
                      isAlarm={detail.isAlarm}
                      mark={providerQuotaMark(provider)}
                      isOpen={open}
                    />
                  </Item>

                  <CollapsibleContent open={open} className="border-t border-edge-strong bg-panel-2">
                    <ProviderLimitMeters
                      provider={provider}
                      now={now}
                      className="border-b border-edge px-3 py-3 last:border-b-0 sm:px-4"
                    />
                    {canPick && provider.models.length > 0 && (
                      <ul aria-label={`${provider.label} models`} className="divide-y divide-edge">
                        {preferredModelFirst(provider.models, provider.default_model).flatMap((model) => [
                          <li key={model}>
                            <ModelRow
                              model={model}
                              isActive={isPinned(provider, model)}
                              isBusy={picking === rowKey(provider.id, model)}
                              onPick={() => void pick(provider, model)}
                            />
                          </li>,
                          // A provider with several accounts also pins one account.
                          ...(onChoose ? [] : pinnableAccounts(provider)).map((account) => (
                            <li key={`${model}@${account.account}`}>
                              <ModelRow
                                model={formatPin({ provider: provider.id, label: account.label, model })}
                                isActive={isPinned(provider, model, account.account)}
                                isBusy={picking === rowKey(provider.id, model, account.account)}
                                onPick={() => void pick(provider, model, account.account)}
                              />
                            </li>
                          )),
                        ])}
                      </ul>
                    )}
                  </CollapsibleContent>
                </div>
              );
            })}
          </div>
        )}
      </DialogContent>
    </Dialog>
  );
}

const AUTO = 'auto';

function rowKey(provider: string, model: string, account?: string): string {
  return account ? `${provider}:${model}@${account}` : `${provider}:${model}`;
}

/** One model to pick: its whole name, its rank or provider, and a tick when pinned. */
function ModelRow({
  model,
  aside,
  isActive,
  isBusy,
  onPick,
}: {
  model: string;
  aside?: string | null;
  isActive: boolean;
  isBusy: boolean;
  onPick: () => void;
}) {
  return (
    <Item
      size="sm"
      className="min-w-0 gap-3"
      selected={isActive}
      disabled={isBusy}
      aria-pressed={isActive}
      onClick={onPick}
    >
      <Text variant="option" className="min-w-0 flex-1 [overflow-wrap:anywhere]">
        {model}
      </Text>
      {aside && (
        <Text variant="meta" className="shrink-0">
          {aside}
        </Text>
      )}
      <span className="flex w-4 shrink-0 justify-center text-accent-ink" aria-hidden>
        {isActive && <CheckIcon className="size-4" />}
      </span>
    </Item>
  );
}
