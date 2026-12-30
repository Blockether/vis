import { useEffect, useRef, useState } from 'react';
import type { RouterProvider } from '@/lib/wire.generated';
import { ProviderLimitReset } from '@/components/ProviderLimitReset/ProviderLimitReset';
import { ProviderMark } from '@/components/ProviderMark/ProviderMark';
import { ProviderAccounts } from '@/components/ProviderAccounts/ProviderAccounts';
import { useClock } from '@/lib/clock';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Button } from '@/components/Button/Button';
import { ItemConfirm, Item } from '@/components/Item/Item';
import { Text } from '@/components/Text/Text';
import { AccountKeyIcon, SignInIcon, RefreshIcon, ReconnectIcon, ThinkingLevelIcon, TrashIcon } from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { SwipeActions, type SwipeAction } from '@/components/SwipeActions/SwipeActions';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { levelName } from '@/lib/level-name';
import { providerAuthState, isProviderAuthed, defaultFirstProviders, providerStatusLine, type ProviderAuth, type ThinkingSetting, providerThinkingChoices } from '@/lib/provider-auth';
import { ProviderLimitMeters } from '@/components/ProviderLimitMeters/ProviderLimitMeters';
import { ProviderSummary } from '@/components/ProviderSummary/ProviderSummary';
import { ProviderNotice } from '@/components/ProviderNotice/ProviderNotice';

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
      <DropdownMenuLabel>{`Thinking level on ${provider.label}…`}</DropdownMenuLabel>
      {choices.map((choice) => (
        <DropdownMenuItem
          key={choice}
          title={levelName(choice)}
          isCurrent={choice === current}
          badge={choice === current ? 'in use' : undefined}
          icon={<ThinkingLevelIcon className="size-(--icon-row)" />}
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
  /** The provider whose thinking-default menu is open, and where it hangs. */
  const [thinkingAt, setThinkingAt] = useState<{ id: string; at: MenuPosition } | null>(null);
  // Escape unwinds THIS row's own surface first. Settings closes itself on an
  // Escape it hears on the window, so a menu opened inside it would leave with
  // the whole dialog on one keystroke; a capture listener always runs before
  // that one, whatever order the two mounted in.
  useEffect(() => {
    if (removing === null && thinkingAt === null) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setRemoving(null);
      setThinkingAt(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [removing, thinkingAt]);

  /** Hang this provider's thinking levels under the cell the press came from. */
  function openThinking(provider: RouterProvider, anchor: HTMLElement) {
    const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
    if (at) setThinkingAt({ id: provider.id, at });
  }

  const rows = defaultFirstProviders(providers ?? []);
  // The open provider, re-read from the live list: the row it was opened from is
  // replaced whenever a status answers.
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
    <div className="empty:hidden">
      {rows.map((provider) => {
        const authed = isProviderAuthed(provider);
        const rejected = providerAuthState(provider) === 'rejected';
        const isProbing = pending === `status:${provider.id}`;
        const mark = provider.limits?.dynamic?.quota_mark ?? null;
        const plan = provider.label.match(/^(.+) \((Subscription|Token Plan)\)$/);
        const limits = provider.limits?.dynamic?.limits ?? [];
        const unlimitedOnly = limits.length > 0 && limits.every((row) => row.is_unlimited);
        // Accounts live in the fold, so a provider that reports them always opens.
        const hasAccounts = provider.accounts !== undefined;
        const canExpand = authed && (!unlimitedOnly || hasAccounts);
        const isOpen = canExpand && expanded.has(provider.id);
        const panelId = `provider-limits-${provider.id}`;
        const hasLimits = limits.length > 0;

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
        // Routing is a model priority, not a rank on an account, so no verb here
        // names a default or a fallback.
        const actions: SwipeAction[] = [];
        if (authed)
          actions.push({
            key: 'refresh',
            label: 'Refresh',
            icon: <RefreshIcon isBusy={isProbing} className="size-(--icon-row)" />,
            onSelect: () => {
              if (!pending) void auth.recheck(provider.id);
            },
          });
        if (authed && provider.auth_kind === 'oauth')
          actions.push({
            key: 'sign-in-again',
            label: 'Reconnect',
            icon: <ReconnectIcon className="size-(--icon-row)" />,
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
            icon: <AccountKeyIcon className="size-(--icon-row)" />,
            onSelect: () => {
              if (pending) return;
              if (cloud === 'linked') void auth.disconnectConsole(provider);
              else void auth.signIn(provider, 'console');
            },
          });
        // The thinking level that sessions on this provider start with. The session
        // footer changes only its own session.
        if (provider.models.length > 0)
          actions.push({
            key: 'thinking',
            label: 'Thinking',
            name: 'Thinking level',
            icon: <ThinkingLevelIcon className="size-(--icon-row)" />,
            onSelect: (anchor) => openThinking(provider, anchor),
          });
        if (!provider.is_managed)
          actions.push({
            key: 'remove',
            label: 'Remove',
            icon: <TrashIcon className="size-(--icon-row)" />,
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
                  <span className="flex items-center pe-(--layout-md) sm:pe-(--layout-lg)">
                    <Button
                      variant="plain"
                      className="grid size-9 place-items-center"
                      aria-label={`${rejected ? 'Connect' : 'Sign in to'} ${provider.label}`}
                      onClick={() => void auth.signIn(provider)}
                    >
                      <SignInIcon className="size-(--icon-action)" />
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
                  className="min-h-(--layout-row) min-w-0 gap-(--layout-gap) py-0"
                  disabled={authed && !canExpand}
                  aria-expanded={canExpand ? isOpen : undefined}
                  aria-controls={isOpen ? panelId : undefined}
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
                  <ProviderMark provider={provider} />
                  <ProviderSummary
                    provider={plan && authed ? { ...provider, label: plan[1] } : provider}
                    detail={rejected ? providerStatusLine(provider) : undefined}
                    isAlarm={rejected}
                    mark={authed ? [plan?.[2], mark].filter(Boolean).join(' · ') : null}
                    isOpen={canExpand ? isOpen : undefined}
                  />
                </Item>
              </div>
            </SwipeActions>
            <CollapsibleContent open={isOpen} id={panelId} className="settings-expanded">
              <div
                role="region"
                aria-label={`${provider.label} limits`}
                className="ml-(--layout-indent) space-y-(--layout-sm) px-(--layout-gutter) pb-(--layout-sm)"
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
                <ProviderAccounts
                  provider={provider}
                  now={now}
                  onAdd={(label) => auth.addAccount(provider, label)}
                  onSignIn={(account) => auth.signIn(provider, undefined, account)}
                  onSignOut={(account) => auth.signOutAccount(provider, account)}
                  onLimits={(account) => auth.accountLimits(provider, account)}
                />
              </div>
            </CollapsibleContent>
            <ProviderNotice auth={auth} provider={provider} />
          </div>
        );
      })}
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
