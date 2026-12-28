import { Select } from '@/components/ui/select';
import { keyed } from '../lib/keyed';
import { FormLabel } from '@/components/ui/form-label';
import { useEffect, useRef, useState, type ReactNode } from 'react';
import type { AuthFlow } from '../lib/types';
import type { ProviderAdd, ProviderLimitRow, ProviderPreset, RouterProvider } from '../lib/wire.generated';
import { ProviderLimitReset } from './ProviderLimitReset';
import { ProviderMark } from './ProviderMark';
import { ProviderAccounts } from './ProviderAccounts';
import { humanMs, legacyQuotaValue, providerQuotaMark } from './provider-limits';
import { openExternalUrl } from '../lib/desktop';
import { useClock } from '../lib/clock';
import { Alert } from '@/components/ui/alert';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { SearchInput } from '@/components/ui/search-input';
import { ItemConfirm, Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import {
  AccountKeyIcon, ChevronIcon, SignInIcon, PlusIcon, RefreshIcon, ReconnectIcon,
  ThinkingLevelIcon, TrashIcon,
} from './icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { SwipeActions, type SwipeAction } from './SwipeActions';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { levelName } from '../lib/level-name';
import {
  providerAuthState, isProviderAuthed, defaultFirstProviders, providerStatusLine,
  type ProviderAuth, presetHint, type ThinkingSetting, providerThinkingChoices,
} from './provider-auth';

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
    <ul aria-label={`${provider.label} limits`} className={`space-y-(--layout-control) ${className}`}>
      {keyed(shown, ({ row, label }) => row.id ?? label).map(({ item: { row, label }, key }) => {
        const left = row.presentation?.percent_left;
        const resetAt = row.window?.resets_at;
        const reset = typeof resetAt === 'number' && resetAt > now ? humanMs(resetAt - now) : null;
        return (
          <li key={key} className="min-w-0">
            <span className="flex min-w-0 items-baseline gap-(--layout-md)">
              <Text variant="meta" className="min-w-0 flex-1 truncate text-white">
                {label}
              </Text>
              <Text variant="setting-value" className="shrink-0 figures-table">
                {row.presentation?.value ?? legacyQuotaValue(row)}
                {reset && ` · resets in ${reset}`}
              </Text>
            </span>
            {left !== undefined && (
              <span className="meter-track mt-(--layout-xs) block h-1.5 w-full bg-edge">
                <meter
                  className="sr-only"
                  aria-label={`${label} left`}
                  min={0}
                  max={100}
                  value={left}
                  aria-valuenow={left}
                />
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

/** Settings and the model picker share the name, quota and fold mark. */
export function ProviderSummary({
  provider,
  detail,
  isAlarm = false,
  mark,
  isOpen,
}: {
  provider: RouterProvider;
  detail?: string;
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
        <Text variant="label" className="block truncate">
          {provider.label}
        </Text>
        {detail && (
          <Text
            variant="meta"
            className={isAlarm ? `mt-(--layout-hairline) block whitespace-normal ${alarm}` : 'mt-(--layout-hairline) block truncate'}
          >
            {detail}
          </Text>
        )}
      </span>
      {mark && (
        <Text variant="setting-value" className="shrink-0 figures-table">
          {mark}
        </Text>
      )}
      {isOpen !== undefined && (
        <ChevronIcon open={isOpen} className="size-(--vis-icon-row) shrink-0 text-dialog-hint" aria-hidden />
      )}
    </>
  );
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
      {keyed(line.split(/(https?:\/\/\S+)/), (part) => part).map(({ item: part, key }, i) =>
        i % 2 === 1 ? (
          <a
            key={key}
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

/** Ask whether a sign-in with a known workspace id is the account `label` or a new one. */
function SameAccountPanel({ auth, label }: { auth: ProviderAuth; label: string }) {
  return (
    <div className="space-y-(--layout-md) border border-edge-strong bg-panel-2 p-(--layout-md)">
      <Text as="p" variant="label">
        Is this the same account as {label}?
      </Text>
      <Text as="p" variant="description">
        This sign-in has the same team workspace as {label}. Nothing is saved until you choose.
      </Text>
      <div className="flex flex-col gap-(--layout-gap) sm:flex-row">
        <Button className="flex-1" onClick={() => void auth.answerSameAccount('same')}>
          Same account
        </Button>
        <Button className="flex-1" onClick={() => void auth.answerSameAccount('new')}>
          A new account
        </Button>
        <Button
          variant="cancel"
          className="flex-1"
          onClick={() => void auth.answerSameAccount(null)}
        >
          Cancel
        </Button>
      </div>
    </div>
  );
}

function ProviderFlowPanel({ auth }: { auth: ProviderAuth }) {
  const [manual, setManual] = useState(false);
  const { flow } = auth;
  if (auth.sameAccount) return <SameAccountPanel auth={auth} label={auth.sameAccount.label} />;
  if (!flow) return null;
  const busy = auth.pending === 'auth:complete';
  const showManual = manual || !flow.callback_mode || flow.callback_mode === 'manual';
  // Only an api-key flow gets its daemon guidance pruned to the navigable line;
  // null means "nothing of it belongs here" rather than "no instructions".
  const apiKeyHint = flow.kind === 'api-key' ? apiKeyHintLine(flow.instructions) : null;

  return (
    <div className="space-y-(--layout-md) border border-edge-strong bg-panel-2 p-(--layout-md)">
      <Text as="p" variant="label">
        {flow.kind === 'api-key' || (flow.kind === 'pkce' && showManual)
          ? 'Finish sign-in'
          : 'Waiting for authorization…'}
      </Text>

      {flow.user_code && (
        <p className="select-all break-all border border-field-edge bg-input px-(--layout-md) py-(--layout-sm) text-center face-app type-display emphasis-strong spacing-display text-accent-ink">
          {flow.user_code}
        </p>
      )}

      {apiKeyHint !== null ? (
        <Text as="p" variant="description" className="break-words">
          {apiKeyHint}
        </Text>
      ) : flow.kind !== 'api-key' && flow.instructions?.length ? (
        <ol className="list-inside list-decimal space-y-(--layout-xs)">
          {flow.instructions.map((line) => (
            <li key={line}>
              <InstructionLine line={line} />
            </li>
          ))}
        </ol>
      ) : null}

      <BrowserSignIn {...{ flow, showManual, auth, setManual }} />

      {flow.kind === 'api-key' && (
        <ApiKeyFields {...{ auth, flow }} />
      )}

      <FlowActions {...{ flow, showManual, auth, busy }} />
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
    <div className="space-y-(--layout-sm) border-t border-edge-strong p-(--layout-md)">
      {err && <Alert variant="destructive">{err.text}</Alert>}
      {note && <Alert variant="success">{note.text}</Alert>}
      {isFlowing && <ProviderFlowPanel key={auth.flow?.flow_id} auth={auth} />}
    </div>
  );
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

  if (presets === null) return null;

  return (
    <Button
      variant="plain"
      className="flex min-h-(--layout-row) w-full items-center gap-(--layout-gap) px-(--layout-gutter) text-left hover:text-accent-ink"
      aria-label={isOpen ? 'Hide the providers this machine can add' : 'Add a provider'}
      aria-expanded={isOpen}
      onClick={onToggle}
    >
      <PlusIcon className="size-(--vis-icon-row) text-dialog-hint" />
      <Text variant="label">More providers</Text>
      <Text variant="setting-value" className="ml-auto">{presets.length} available</Text>
      <ChevronIcon open={isOpen} className="size-(--vis-icon-row) text-dialog-hint" />
    </Button>
  );
}

export function AddProviderPicker({ auth, onClose }: { auth: ProviderAuth; onClose: () => void }) {
  const { presets, pending } = auth;
  const [chosen, setChosen] = useState<ProviderPreset | null>(null);
  const [query, setQuery] = useState('');
  if (presets === null) return null;
  if (chosen) return <ProviderEndpoint auth={auth} chosen={chosen} onBack={() => setChosen(null)} onClose={onClose} />;

  return (
    <AddProviderBand>
      <div className="min-w-0">
        <SearchInput aria-label="Search providers" placeholder="Search providers" value={query}
          onChange={event => setQuery(event.target.value)} onClear={() => setQuery('')} />
        <Item onClick={() => {
          setChosen({ id: '', label: 'custom provider', models: [], is_local: false, auth_kind: 'api-key', base_url: 'http://localhost:1234/v1' });
        }}>Custom provider</Item>
        {presets.filter(row => `${row.label} ${row.id}`.toLowerCase().includes(query.trim().toLowerCase())).map((preset) => {
          const adding = pending === `add:${preset.id}`;
          return (
            <Item
              key={preset.id}
              className="min-h-(--layout-row) gap-(--layout-gap) py-0"
              disabled={adding}
              onClick={() => {
                if (preset.is_local || preset.id === 'cloudflare-ai-gateway') {
                  setChosen(preset);
                  return;
                }
                void (async () => {
                  await auth.addProvider(preset);
                  onClose();
                })();
              }}
            >
              <ProviderMark provider={preset} />
              {/* The whole row is the press; a long provider name can wrap beside its hint. */}
              <span className="flex min-w-0 flex-1 items-baseline gap-(--layout-md)">
                <Text variant="label" className="min-w-0 flex-1 [overflow-wrap:anywhere]" title={preset.label}>
                  {preset.label}
                </Text>
                <Text variant="setting-value" className="shrink-0">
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

function AddProviderBand({ children }: { children: ReactNode }) {
  return <div className="settings-expanded pl-(--layout-indent)">{children}</div>;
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
      <DropdownMenuLabel>{`Thinking level on ${provider.label}…`}</DropdownMenuLabel>
      {choices.map((choice) => (
        <DropdownMenuItem
          key={choice}
          title={levelName(choice)}
          isCurrent={choice === current}
          badge={choice === current ? 'in use' : undefined}
          icon={<ThinkingLevelIcon className="size-(--vis-icon-row)" />}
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
        const mark = providerQuotaMark(provider);
        const plan = provider.label.match(/^(.+) \((Subscription|Token Plan)\)$/);
        const limits = provider.limits?.dynamic?.limits ?? [];
        const unlimitedOnly = limits.length > 0 && limits.every((row) => row.is_unlimited);
        // Accounts live in the fold, so a provider that reports them always opens.
        const hasAccounts = provider.accounts !== undefined;
        const canExpand = authed && (!unlimitedOnly || hasAccounts);
        const isOpen = canExpand && expanded.has(provider.id);
        const panelId = `provider-limits-${provider.id}`;
        const hasLimits = limits.some(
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
        // Routing is a model priority, not a rank on an account, so no verb here
        // names a default or a fallback.
        const actions: SwipeAction[] = [];
        if (authed)
          actions.push({
            key: 'refresh',
            label: 'Refresh',
            icon: <RefreshIcon isBusy={isProbing} className="size-(--vis-icon-row)" />,
            onSelect: () => {
              if (!pending) void auth.recheck(provider.id);
            },
          });
        if (authed && provider.auth_kind === 'oauth')
          actions.push({
            key: 'sign-in-again',
            label: 'Reconnect',
            icon: <ReconnectIcon className="size-(--vis-icon-row)" />,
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
            icon: <AccountKeyIcon className="size-(--vis-icon-row)" />,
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
            icon: <ThinkingLevelIcon className="size-(--vis-icon-row)" />,
            onSelect: (anchor) => openThinking(provider, anchor),
          });
        if (!provider.is_managed)
          actions.push({
            key: 'remove',
            label: 'Remove',
            icon: <TrashIcon className="size-(--vis-icon-row)" />,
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
                      <SignInIcon className="size-(--vis-icon-action)" />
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

function BrowserSignIn({ flow, showManual, auth, setManual }: {
  flow: AuthFlow;
  showManual: boolean;
  auth: ProviderAuth;
  setManual: React.Dispatch<React.SetStateAction<boolean>>;
}) {
  return (
    <>
      {(flow.url || (flow.kind === 'pkce' && !showManual)) && (
        <div className="flex flex-wrap gap-x-(--layout-md) gap-y-(--layout-gap)">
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
        <div className="space-y-(--layout-sm)">
          <FormLabel label="Redirect URL">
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
          </FormLabel>
        </div>
      )}
    </>
  );
}

function ApiKeyFields({ auth, flow }: {
  auth: ProviderAuth;
  flow: AuthFlow;
}) {
  return (
    <div className="space-y-(--layout-sm)">
      <FormLabel label="API key">
        <Input
          inputClassName={providerField}
          id="provider-api-key"
          type="password"
          value={auth.apiKey}
          autoCapitalize="off"
          autoCorrect="off"
          spellCheck={false}
          placeholder="sk-••••••••••••••••••••••••"
          onChange={(event) => auth.setApiKey(event.target.value)}
        />
      </FormLabel>
      {flow.fields?.map((field) => (
        <div key={field.id} className="space-y-(--layout-sm)">
          <FormLabel label={field.optional ? `${field.label} (optional)` : field.label}>
            <Input
              inputClassName={providerField}
              id={`provider-field-${field.id}`}
              type={field.secret ? 'password' : 'text'}
              value={auth.fieldValues[field.id] ?? ''}
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              onChange={(event) => auth.setFieldValue(field.id, event.target.value)}
            />
          </FormLabel>
        </div>
      ))}
      {flow.fields?.length && flow.instructions?.[1] ? (
        <Text as="p" variant="description" className="break-words">
          {flow.instructions[1]}
        </Text>
      ) : null}
    </div>
  );
}

function FlowActions({ flow, showManual, auth, busy }: {
  flow: AuthFlow;
  showManual: boolean;
  auth: ProviderAuth;
  busy: boolean;
}) {
  return (
    <div className="flex flex-wrap items-center justify-end gap-(--layout-gap)">
      <Button variant="cancel" size="sm" onClick={() => void auth.cancelFlow()}>
        Cancel
      </Button>
      {flow.kind === 'pkce' && showManual && (
        <Button
          size="sm"
          disabled={!auth.redirectUrl.trim() || busy}
          onClick={() => void auth.finishPkce()}
        >
          {busy ? 'Finishing…' : 'Finish sign-in'}
        </Button>
      )}
      {flow.kind === 'api-key' && (
        <Button
          size="sm"
          disabled={!auth.apiKey.trim() || busy}
          onClick={() => void auth.finishApiKey()}
        >
          {busy ? 'Saving…' : 'Save key'}
        </Button>
      )}
    </div>
  );
}

function validEndpoint(chosen: ProviderPreset, url: string, id: string, models: string[], auth: ProviderAuth) {
  if (chosen.is_local) return true;
  if (!/^https?:\/\/[^\s]+$/.test(url.trim())) return false;
  if (chosen.id === 'cloudflare-ai-gateway') {
    return /^https:\/\/gateway\.ai\.cloudflare\.com\/v1\/[\w-]+\/[\w-]+\/compat\/?$/.test(url.trim());
  }
  const taken = [...(auth.presets ?? []), ...(auth.providers ?? [])];
  return /^[a-z][a-z0-9-]{0,63}$/.test(id) && models.length > 0 && !taken.some(row => row.id === id);
}

/** An API format that a provider without a preset can have. */
type ApiStyle = NonNullable<ProviderAdd['api_style']>;

const providerField = 'w-full border border-dialog-hint/65 bg-ink focus:border-accent-ink focus:ring-1 focus:ring-accent-ink';

function ProviderEndpoint({auth, chosen, onBack, onClose}: {
  auth: ProviderAuth;
  chosen: ProviderPreset;
  onBack: () => void;
  onClose: () => void;
}) {
  const [baseUrl, setBaseUrl] = useState('');

  const [id, setId] = useState('');
  const [models, setModels] = useState('');
  const [style, setStyle] = useState<ApiStyle>('openai-compatible-chat');
  const { pending } = auth;

  const custom = chosen.id === '';
  const cloudflare = chosen.id === 'cloudflare-ai-gateway';
  const modelIds = [...new Set(models.split(/[,\s]+/).filter(Boolean))];
  const busy = pending === `add:${custom ? id : chosen.id}`;
  const invalid = !validEndpoint(chosen, baseUrl, id, modelIds, auth);

  return (
    <AddProviderBand>
      <div className="space-y-(--layout-md) pl-(--layout-gutter) pr-(--layout-md) pb-(--layout-md)">
        <div className="space-y-(--layout-sm)">
          {custom && <>
            <FormLabel label="Provider ID">
              <Input inputClassName={providerField} placeholder="my-provider" value={id} autoCapitalize="off" onChange={event => setId(event.target.value)} />
            </FormLabel>
            <FormLabel label="API format">
              <Select className={`${providerField} enabled:hover:bg-ink aria-expanded:border-accent-ink`} aria-label="API format" value={style} onValueChange={(value) => setStyle(value as ApiStyle)} options={[
                {value: 'openai-compatible-chat', label: 'OpenAI Chat Completions'},
                {value: 'openai-compatible-responses', label: 'OpenAI Responses'},
                {value: 'anthropic', label: 'Anthropic Messages'},
              ]} />
            </FormLabel>
            <FormLabel label="Model IDs, separated by commas">
              <Input inputClassName={providerField} placeholder="org/model, another-model" value={models} autoCapitalize="off" onChange={event => setModels(event.target.value)} />
            </FormLabel>
          </>}
          <FormLabel label={custom ? 'Base URL' : cloudflare ? 'Cloudflare gateway URL' : `Where ${chosen.label} listens on that machine`}>
            <Input
              inputClassName={providerField}
              id="add-provider-base-url"
              value={baseUrl}
              inputMode="url"
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              placeholder={chosen.base_url}
              onChange={(event) => setBaseUrl(event.target.value)}
            />
          </FormLabel>
          <Text as="p" variant="description" className="break-words">
            {custom ? 'Use a unique lowercase ID with letters, digits and hyphens. Include the API prefix, such as /v1. Connect with your API key after adding.'
              : cloudflare ? 'Replace {account} and {gateway} with your IDs. Use a gateway with unified billing.'
              : `Leave it blank for ${chosen.base_url}. The gateway resolves this address.`}
          </Text>
        </div>
        <div className="flex flex-wrap items-center justify-end gap-(--layout-gap)">
          <Button variant="ghost" size="sm" disabled={busy} onClick={onBack}>
            Back
          </Button>
          <Button
            size="sm"
            disabled={busy || invalid}
            onClick={() => {
              void (async () => {
                if (custom) {
                  const config = { api_style: style, models: modelIds };
                  await auth.addProvider({ id, label: id, auth_kind: chosen.auth_kind }, baseUrl.trim(), config);
                } else {
                  await auth.addProvider(chosen, baseUrl.trim() || undefined);
                }
                setBaseUrl('');
                onClose();
              })();
            }}
          >
            {busy ? 'Adding…' : `Add ${chosen.label}`}
          </Button>
        </div>
      </div>
    </AddProviderBand>
  );
}
