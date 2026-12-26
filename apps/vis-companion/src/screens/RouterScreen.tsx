import { useAbortableLoad } from '../lib/use-abortable-load';
import { hasHardwarePointer } from '../lib/pointer';
import { useCallback, useEffect, useLayoutEffect, useRef, useState, type KeyboardEvent as ReactKeyboardEvent, type ReactNode } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { SessionModelPair } from '../lib/wire.generated';
import type { RouterProvider } from '../lib/types';
import { Alert } from '@/components/ui/alert';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { Popover, PopoverContent } from '@/components/ui/popover';
import { ButtonBase } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { SearchInput } from '@/components/ui/search-input';
import { Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import { CheckIcon, FastIcon, ModalityIcon, ReasoningIcon, ThinkingIcon, VerbosityIcon } from '../components/icons';
import { ProviderMark } from '../components/ProviderMark';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { layoutViewport } from '../lib/viewport-metrics';
import { ProviderLimitMeters, ProviderSummary } from '../components/ProviderAuth';
import {
  defaultFirstProviders,
  isProviderAuthed,
  providerAuthState,
  providerStatusLine,
  useProviderFleet,
} from '../components/provider-auth';
import { providerQuotaMark } from '../components/provider-limits';
import { useClock } from '../lib/clock';
import { formatPin, pinText, pinnableAccounts } from '../lib/provider-accounts';

interface Props {
  client: GatewayClient;
  /** Session whose model preference a pick writes. */
  sid?: string;
  onClose: () => void;
  /** The model the person picked. */
  onPicked?: (pref: SessionModelPair) => void;
  /**
   * Choose mode, for a models setting: a pick goes here instead of the session pin.
   * Resolves true when the choice is saved.
   */
  onChoose?: (pref: NonNullable<SessionModelPair>) => Promise<boolean>;
  pin?: SessionModelPair;
  /** The model button. With it the picker opens as a panel standing on that button. */
  anchor?: HTMLElement | null;
  /** The levels of the current model, first in the panel's foot. */
  reasoning?: ReasoningLevels;
  /** The other knobs of the next turn; each shows only when the model has it. */
  knobs?: PickerKnob[];
}

/** One next-turn setting in the panel's foot: every value side by side. */
export type PickerKnob = {
  id: 'speed' | 'verbosity' | 'thinking';
  label: string;
  value: string;
  choices: readonly string[];
  busy: boolean;
  choose: (value: string) => void | Promise<void>;
};

const KNOB_ICONS = { speed: FastIcon, verbosity: VerbosityIcon, thinking: ThinkingIcon };

export type ReasoningLevels = {
  label: string;
  value: string;
  choices: readonly string[];
  busy: boolean;
  choose: (value: string) => void | Promise<void>;
};

/** Width of the anchored panel; the class in `AnchoredPicker` paints the same. */
const ANCHORED_WIDTH = 680;

/** The panel stands on its button, left edges aligned. An iPhone moves the button while its
 *  keyboard closes and sends no event for each step, so an open panel looks at every frame. */
function useAnchorPosition(anchor: HTMLElement | null | undefined) {
  const panel = useRef<HTMLDivElement>(null);
  const [at, setAt] = useState<MenuPosition | null>(null);
  useLayoutEffect(() => {
    if (!anchor) return;
    let frame = 0;
    let last = '';
    const place = () => {
      frame = requestAnimationFrame(place);
      // A button that left the page has an empty box: keep the last place.
      if (!anchor.isConnected) return;
      const box = anchor.getBoundingClientRect();
      // The panel is laid out in its layer, which can differ from the window on iOS.
      const layer = panel.current?.parentElement?.getBoundingClientRect();
      const [top, viewport] = layer?.height ? [layer.top, layer] : [0, layoutViewport()];
      const next = menuPosition(
        { top: box.top - top, bottom: box.bottom - top, right: box.left + ANCHORED_WIDTH }, ANCHORED_WIDTH, viewport,
      );
      const key = JSON.stringify(next);
      if (key === last) return;
      last = key;
      setAt(next);
    };
    place();
    return () => cancelAnimationFrame(frame);
  }, [anchor]);
  return { at, panel };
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

/** The order the input marks of a row stand in. */
const INPUT_KINDS = ['text', 'image', 'pdf', 'audio', 'video'];

/** What a model reads, in mark order. Empty when the gateway does not say. */
function modelInputs(provider: RouterProvider, model: string): string[] {
  const input = provider.model_details?.find((detail) => detail.name === model)?.modalities?.input ?? [];
  return INPUT_KINDS.filter((kind) => input.includes(kind));
}

/** The inputs of a model as marks, at the right edge of its row. */
function InputMarks({ inputs, className }: { inputs?: string[]; className: string }) {
  if (!inputs || inputs.length === 0) return null;
  const label = `Reads ${inputs.join(', ')}`;
  return (
    <span role="img" aria-label={label} title={label} className={`flex shrink-0 items-center gap-(--layout-gap) ${className}`}>
      {inputs.map((kind) => <ModalityIcon key={kind} kind={kind} className="size-(--vis-icon-row)" />)}
    </span>
  );
}

/** Every word of the query is in the model or the provider name. */
function matchesQuery(provider: RouterProvider, model: string, words: string[]): boolean {
  const hay = `${model} ${provider.label} ${provider.id}`.toLowerCase();
  return words.every((word) => hay.includes(word));
}


function usePicker({ client, sid, onClose, onPicked, onChoose, pin, anchor }: Props) {
  const { fleet, pref, pick, picking } = useModelSelection({ client, sid, pin, onChoose, onPicked, onClose });
  const { providers, err, note } = fleet;
  const canPick = Boolean(sid || onChoose);
  const [expanded, setExpanded] = useState<string | null>(null);
  const [query, setQuery] = useState('');
  const { at, panel } = useAnchorPosition(anchor);
  // Reset hints are coarse: render once a minute.
  const now = useClock(true, 60_000);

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
  return {
    pref, pick, picking, providers, err, note, canPick, expanded, setExpanded, query, setQuery, at, panel,
    now, isPinned, rows, hasModels, words, matches, onSearchKey,
  };
}

type PickerView = ReturnType<typeof usePicker>;

function AnchoredPicker({ picker, options }: { picker: PickerView; options: Props }) {
  const { onChoose, onClose, reasoning, knobs } = options;
  const { pref, pick, picking, providers, err, expanded, setExpanded, query, setQuery, at, panel,
    now, isPinned, rows, words, matches, onSearchKey } = picker;
  const shown = expanded ?? (rows.some((provider) => provider.id === pref?.provider) ? pref?.provider : rows[0]?.id);
  const current = rows.find((provider) => provider.id === shown);
  const detail = current && pickerDetail(current);
  const railItem = (id: string, label: string, mark: ReactNode) => (
    <ButtonBase
      key={id}
      type="button"
      aria-label={label}
      title={label}
      aria-pressed={shown === id}
      onClick={() => {
        setQuery('');
        setExpanded(id);
      }}
      className="app-focus-ring mx-auto my-(--layout-hairline) flex size-9 shrink-0 items-center justify-center text-fg hover:text-accent-ink aria-pressed:text-accent-ink"
    >
      {mark}
    </ButtonBase>
  );
  return (
    <Popover open onOpenChange={(open) => !open && onClose()}>
      <PopoverContent
        ref={panel}
        size="menu"
        label="Model"
        at={at}
        // A fixed height: a switch of provider moves no row.
        className="h-[min(22rem,70vh)] w-[min(42.5rem,calc(100vw-24px))] type-detail text-fg"
      >
        <div className="flex min-h-0 flex-1">
          <nav aria-label="Providers" className="flex w-12 shrink-0 flex-col items-center overflow-y-auto border-r border-edge py-(--layout-xs)">
            {rows.map((provider) => railItem(provider.id, provider.label, <ProviderMark provider={provider} />))}
          </nav>

          <div className="flex min-w-0 flex-1 flex-col">
            {/* Search stands over the models only: a bare field with one rule under it. */}
            <div className="shrink-0">
              <SearchInput
                clearLabel="Clear model search"
                onClear={() => setQuery('')}
                // A touch screen would raise its keyboard over the list; a tap on
                // the field still opens it.
                autoFocus={hasHardwarePointer()}
                enterKeyHint="go"
                aria-label="Search models"
                placeholder="Search models"
                value={query}
                onChange={(event) => setQuery(event.target.value)}
                onKeyDown={onSearchKey}
              />
            </div>
            {err && <Alert variant="destructive" className="m-(--layout-md)">{err.text}</Alert>}
            <div className="flex min-h-0 flex-1 flex-col overflow-y-auto overscroll-contain">
              {providers === null ? (
                <p className="px-(--layout-gutter) py-(--layout-md) text-muted">Loading models…</p>
              ) : words.length > 0 ? (
                matches.length > 0 ? (
                  <ul aria-label="Matching models" className="py-(--layout-xs)">
                    {matches.map(({ provider, model }) => (
                      <li key={`${provider.id}:${model}`}>
                        <PanelRow
                          mark={<ProviderMark provider={provider} />}
                          model={model}
                          aside={provider.label}
                          inputs={modelInputs(provider, model)}
                          isActive={isPinned(provider, model)}
                          isBusy={picking === rowKey(provider.id, model)}
                          onPick={() => void pick(provider, model)}
                        />
                      </li>
                    ))}
                  </ul>
                ) : (
                  <p className="px-(--layout-gutter) py-(--layout-md) text-muted">No model matches “{query.trim()}”.</p>
                )
              ) : current ? (
                <>
                  {detail?.isAlarm && <p className="px-(--layout-gutter) pt-(--layout-sm) pb-(--layout-xs) type-caption text-warn">{detail.text}</p>}
                  <ul aria-label={`${current.label} models`} className="py-(--layout-xs)">
                    {current.models.flatMap((model) => [
                      <li key={model}>
                        <PanelRow
                          model={model}
                          inputs={modelInputs(current, model)}
                          isActive={isPinned(current, model)}
                          isBusy={picking === rowKey(current.id, model)}
                          onPick={() => void pick(current, model)}
                        />
                      </li>,
                      ...(onChoose ? [] : pinnableAccounts(current)).map((account) => (
                        <li key={`${model}@${account.account}`}>
                          <PanelRow
                            model={formatPin({ provider: current.id, label: account.label, model })}
                            inputs={modelInputs(current, model)}
                            isActive={isPinned(current, model, account.account)}
                            isBusy={picking === rowKey(current.id, model, account.account)}
                            onPick={() => void pick(current, model, account.account)}
                          />
                        </li>
                      )),
                    ])}
                  </ul>
                  <ProviderLimitMeters provider={current} now={now} className="mt-auto border-t border-edge px-(--layout-gutter) py-(--layout-md)" />
                </>
              ) : (
                <p className="px-(--layout-gutter) py-(--layout-md) text-muted">No signed-in providers.</p>
              )}
            </div>
          </div>
        </div>
        <ModelControls reasoning={reasoning} knobs={knobs} />
      </PopoverContent>
    </Popover>
  );
}

function ModelDialog({ picker, options }: { picker: PickerView; options: Props }) {
  const { onChoose, onClose } = options;
  const { pref, pick, picking, providers, err, note, canPick, expanded, setExpanded, query, setQuery,
    now, isPinned, rows, words, matches, hasModels, onSearchKey } = picker;
  return (
    // Session picks stay in their pane. Settings picks cover the app.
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
          <div className="sticky top-0 z-10 shrink-0 bg-panel-2">
            <SearchInput
              clearLabel="Clear model search"
              onClear={() => setQuery('')}
              enterKeyHint="go"
              aria-label="Search models"
              placeholder="Search models"
              value={query}
              onChange={(event) => setQuery(event.target.value)}
              onKeyDown={onSearchKey}
            />
          </div>
        )}

        {(err || note) && (
          <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-section)">
            {err && <Alert variant="destructive">{err.text}</Alert>}
            {note && <Alert variant="success">{note.text}</Alert>}
          </div>
        )}

        {providers === null && (
          <p className="py-(--layout-xxl) text-center">
            <Text variant="description">Loading models…</Text>
          </p>
        )}

        {providers !== null && rows.length === 0 && (
          <p className="py-(--layout-xxl) text-center">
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
                    inputs={modelInputs(provider, model)}
                    isActive={isPinned(provider, model)}
                    isBusy={picking === rowKey(provider.id, model)}
                    onPick={() => void pick(provider, model)}
                  />
                </li>
              ))}
            </ul>
          ) : (
            <p className="py-(--layout-xxl) text-center">
              <Text variant="description">No model matches “{query.trim()}”.</Text>
            </p>
          )
        ) : (
          <div className="divide-y divide-edge">
            {rows.map((provider) => {
              const open = expanded === provider.id;
              const detail = pickerDetail(provider);

              return (
                <div key={provider.id}>
                  <Item
                    className="min-w-0 gap-(--layout-md)"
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
                      className="border-b border-edge px-(--layout-gutter) py-(--layout-md) last:border-b-0"
                    />
                    {canPick && provider.models.length > 0 && (
                      <ul aria-label={`${provider.label} models`} className="divide-y divide-edge">
                        {provider.models.flatMap((model) => [
                          <li key={model}>
                            <ModelRow
                              model={model}
                              inputs={modelInputs(provider, model)}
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
                                inputs={modelInputs(provider, model)}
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

/**
 * Pick the model this session runs on. Nothing here signs in or out: provider
 * ACCOUNTS — OAuth, API keys, sign-out, re-check — live in one place, the
 * gateway's settings, so a credential is never managed from two screens.
 *
 * This dialog reads the same cached `/v1/router` fleet those settings write, so
 * a sign-in there is reflected here without a refetch.
 */
export function ProviderRouterDialog(props: Props) {
  const picker = usePicker(props);
  return props.anchor
    ? <AnchoredPicker picker={picker} options={props} />
    : <ModelDialog picker={picker} options={props} />;
}

function ModelControls({ reasoning, knobs }: Pick<Props, 'reasoning' | 'knobs'>) {
  // Reasoning leads the foot; the other next-turn knobs follow it.
  const footKnobs = [
    ...(reasoning && reasoning.choices.length > 0 ? [{ key: 'reasoning', Icon: ReasoningIcon, knob: reasoning }] : []),
    ...(knobs ?? []).map((knob) => ({ key: knob.id, Icon: KNOB_ICONS[knob.id], knob })),
  ];
  if (!footKnobs.length) return null;
  return (
    <div className="flex shrink-0 flex-wrap items-center gap-x-(--layout-xxl) gap-y-(--layout-xs) border-t border-edge px-(--layout-gutter) py-(--layout-sm)">
      {footKnobs.map(({ key, Icon, knob }) => (
        <div key={key} role="group" aria-label={knob.label} className="flex shrink-0 items-center gap-(--layout-gap)">
          <Icon className="size-(--vis-icon-row) text-muted" />
          <span className="text-muted max-sm:sr-only">{knob.label}</span>
          <div className="flex gap-(--layout-hairline)">
            {knob.choices.map((choice) => (
              <ButtonBase
                key={choice}
                type="button"
                disabled={knob.busy}
                aria-pressed={choice === knob.value}
                onClick={() => void knob.choose(choice)}
                className="app-focus-ring h-7 px-(--layout-control) capitalize text-muted hover:bg-hover/60 aria-pressed:bg-hover aria-pressed:text-fg disabled:opacity-60"
              >
                {choice}
              </ButtonBase>
            ))}
          </div>
        </div>
      ))}
    </div>
  );
}

function useModelSelection({ client, sid, pin, onChoose, onPicked, onClose }: Pick<Props,
  'client' | 'sid' | 'pin' | 'onChoose' | 'onPicked' | 'onClose'>) {
  // The session's project decides the providers that only projects register (#410).
  const fleet = useProviderFleet(client, sid);
  const [pinned, setPref] = useState<SessionModelPair>(null);
  const pref = onChoose ? null : pin === undefined ? pinned : pin;
  const [picking, setPicking] = useState<string | null>(null);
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

  useAbortableLoad(loadPref, pin === undefined);

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || event.defaultPrevented) return;
      event.preventDefault();
      onClose();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onClose]);

  async function choose(next: NonNullable<SessionModelPair>, key: string) {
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

  return { fleet, pref, pick, picking };
}

function rowKey(provider: string, model: string, account?: string): string {
  return account ? `${provider}:${model}@${account}` : `${provider}:${model}`;
}

/** One model row of the anchored panel: logo, name, provider, and what the model reads. */
function PanelRow({
  mark,
  model,
  aside,
  inputs,
  isActive,
  isBusy,
  onPick,
}: {
  mark?: ReactNode;
  model: string;
  aside?: string | null;
  inputs?: string[];
  isActive: boolean;
  isBusy: boolean;
  onPick: () => void;
}) {
  return (
    <ButtonBase
      type="button"
      disabled={isBusy}
      aria-pressed={isActive}
      onClick={onPick}
      className="app-focus-ring flex min-h-9 w-full items-center gap-(--layout-md) px-(--layout-gutter) text-left hover:bg-hover/60 aria-pressed:bg-hover disabled:opacity-60 mouse:min-h-8"
    >
      {mark}
      <span className="min-w-0 truncate" title={model}>{model}</span>
      {/* The pin is a quiet tick by the name, as in Codex, not a filled row. */}
      <span className="flex w-4 shrink-0 text-accent-ink" aria-hidden>
        {isActive && <CheckIcon className="size-(--vis-icon-row)" />}
      </span>
      <span className="flex-1" />
      {aside && <span className="shrink-0 type-caption text-muted">{aside}</span>}
      <InputMarks inputs={inputs} className="text-muted" />
    </ButtonBase>
  );
}

/** One model to pick: its whole name, its rank or provider, and a tick when pinned. */
function ModelRow({
  model,
  aside,
  inputs,
  isActive,
  isBusy,
  onPick,
}: {
  model: string;
  aside?: string | null;
  inputs?: string[];
  isActive: boolean;
  isBusy: boolean;
  onPick: () => void;
}) {
  return (
    <Item
      size="sm"
      className="min-w-0 gap-(--layout-md)"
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
      <InputMarks inputs={inputs} className="text-muted" />
      <span className="flex w-4 shrink-0 justify-center text-accent-ink" aria-hidden>
        {isActive && <CheckIcon className="size-(--vis-icon-row)" />}
      </span>
    </Item>
  );
}
