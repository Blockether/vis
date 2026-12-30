import { useAbortableLoad } from '@/lib/use-abortable-load';
import { hasHardwarePointer } from '@/lib/pointer';
import { useCallback, useEffect, useLayoutEffect, useRef, useState, type KeyboardEvent as ReactKeyboardEvent, type ReactNode } from 'react';
import type { GatewayClient } from '@/lib/gateway';
import type { ProviderAccount, ProviderModel, RouterProvider, ModelPref } from '@/lib/wire.generated';
import { Alert } from '@/components/Alert/Alert';
import { DialogContent, Dialog } from '@/components/Dialog/Dialog';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { ButtonBase } from '@/components/Button/Button';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { Item } from '@/components/Item/Item';
import { LevelSlider } from '@/components/LevelSlider/LevelSlider';
import { Text } from '@/components/Text/Text';
import { cn } from '@/lib/utils';
import { CheckIcon, FastIcon, ModalityIcon, PlusIcon, ReasoningIcon } from '@/components/Icons/Icons';
import { ComposerResponseControls, type ChoiceControl } from '@/components/ComposerResponseControls/ComposerResponseControls';
import { Marked } from '@/components/SearchResultRows/SearchResultRows';
import { ProviderMark } from '@/components/ProviderMark/ProviderMark';
import { modelName } from '@/lib/model-name';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { layoutViewport } from '@/lib/viewport-metrics';
import { ProviderSummary } from '@/components/ProviderAuth/ProviderAuth';
import {
  defaultFirstProviders,
  isProviderAuthed,
  isProviderAvailable,
  providerAuthState,
  providerStatusLine,
} from '@/components/ProviderAuth/provider-auth';
import { useProviderFleet } from '@/hooks/useProviderAuth';
import { isQuotaSpent } from '@/components/ProviderAuth/provider-limits';
import { useClock } from '@/lib/clock';
import { levelName } from '@/lib/level-name';
import { formatPin, pinText, pinnableAccounts } from '@/lib/provider-accounts';

interface Props {
  client: GatewayClient;
  /** Session whose model preference a pick writes. */
  sid?: string;
  onClose: () => void;
  /** The model the person picked. */
  onPicked?: (pref: ModelPref | null) => void;
  /** Open the provider settings: of one that cannot run a turn now, or of all, to add one. */
  onManageProvider?: (providerId?: string) => void;
  /**
   * Choose mode, for a models setting: a pick goes here instead of the session pin.
   * Resolves true when the choice is saved.
   */
  onChoose?: (pref: ModelPref) => Promise<boolean>;
  pin?: ModelPref | null;
  /** The model button. With it the picker opens as a panel standing on that button. */
  anchor?: HTMLElement | null;
  /** The levels of the current model, first in the panel's foot. */
  reasoning?: ChoiceControl;
  /** The other knobs of the next turn; each shows only when the model has it. */
  knobs?: PickerKnob[];
}

/** One next-turn setting in the panel's foot: a slider from the lightest value. */
export type PickerKnob = ChoiceControl & { id: 'speed' };

/** The mark of each slider, and what each level gives. A level without words shows only its name. */
const KNOBS: Record<'reasoning' | PickerKnob['id'], { icon: typeof FastIcon; hints: Record<string, string> }> = {
  reasoning: {
    icon: ReasoningIcon,
    hints: {
      quick: 'Answers fast', balanced: 'Speed and care', deep: 'Hard problems',
      none: 'No thinking', minimal: 'A glance', low: 'Answers fast', medium: 'Speed and care',
      high: 'Hard problems', xhigh: 'Long problems', max: 'Takes its time',
    },
  },
  speed: { icon: FastIcon, hints: { normal: 'Standard speed', fast: 'Faster replies', ultrafast: 'Fastest replies' } },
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
 * a spent one says so; a healthy one says how many models it has.
 */
function pickerDetail(provider: RouterProvider, isBlocked: boolean): { text: string; isAlarm: boolean } {
  const state = providerAuthState(provider);
  if (state === 'rejected' || state === 'degraded') {
    return { text: providerStatusLine(provider), isAlarm: true };
  }
  if (isBlocked) return { text: 'Out of quota', isAlarm: false };
  return { text: modelCount(provider), isAlarm: false };
}

function modelCount({ models }: RouterProvider): string {
  return `${models.length} ${models.length === 1 ? 'model' : 'models'}`;
}

/** The order the input marks of a row stand in. */
const INPUT_KINDS = ['text', 'image', 'pdf', 'audio', 'video'];

/**
 * What a model reads, in mark order. A model newer than the catalog comes without inputs. Every
 * model here reads text, so that mark is sure, and the rest stays unsaid.
 */
function modelInputs(provider: RouterProvider, model: string): string[] {
  const input = provider.model_details?.find((detail) => detail.name === model)?.modalities?.input ?? [];
  const known = INPUT_KINDS.filter((kind) => input.includes(kind));
  return known.length > 0 ? known : ['text'];
}

/** The inputs of a model as marks, at the right edge of its row. */
function InputMarks({ inputs, className }: { inputs?: string[]; className: string }) {
  if (!inputs || inputs.length === 0) return null;
  const label = `Reads ${inputs.join(', ')}`;
  return (
    <span role="img" aria-label={label} title={label} className={`flex shrink-0 items-center gap-(--layout-gap) ${className}`}>
      {inputs.map((kind) => <ModalityIcon key={kind} kind={kind} className="size-(--icon-row)" />)}
    </span>
  );
}

/** Every word of the query is in the model or the provider name. */
function matchesQuery(provider: RouterProvider, model: string, words: string[]): boolean {
  const hay = `${model} ${modelName(model)} ${provider.label} ${provider.id}`.toLowerCase();
  return words.every((word) => hay.includes(word));
}


/** A provider or model that opens settings instead of a pick. */
const BLOCKED = 'opacity-(--disabled-item-opacity) grayscale';

function usePicker({ client, sid, onClose, onPicked, onChoose, onManageProvider, pin, anchor }: Props) {
  const { fleet, pref, pick, picking } = useModelSelection({ client, sid, pin, onChoose, onPicked, onClose });
  const { providers, err, note } = fleet;
  const canPick = Boolean(sid || onChoose);
  const [expanded, setExpanded] = useState<string | null>(null);
  const [query, setQuery] = useState('');
  const { at, panel } = useAnchorPosition(anchor);
  // A spent quota comes back at its reset: look once a minute.
  const now = useClock(true, 60_000);

  // A provider with one account has no row for it, so a pin of that account marks the model.
  const isPinned = (provider: RouterProvider, model: string, account?: string) =>
    pref?.provider === provider.id && pref.model === model
    && pinnableAccounts(provider).find((row) => row.account === pref.account)?.account === account;

  // A model order in settings outlives today's quota, so only a session pick is blocked.
  const isBlocked = (provider: RouterProvider) => !onChoose && !isProviderAvailable(provider, now);
  const isAccountBlocked = (provider: RouterProvider, account: ProviderAccount) =>
    isBlocked(provider) || account.status.auth_state === 'rejected' || isQuotaSpent(account.limits, now);
  // A signed-out account has nothing to pick; machine settings signs it in. One that worked
  // and cannot run now stays, last and gray, as the way to its settings.
  const listed = defaultFirstProviders(providers ?? []).filter((provider) =>
    isProviderAuthed(provider) || (!onChoose && providerAuthState(provider) === 'rejected'));
  const rows = [...listed.filter((provider) => !isBlocked(provider)), ...listed.filter(isBlocked)];
  const manage = (provider?: RouterProvider) => {
    if (!onManageProvider) return;
    onClose();
    onManageProvider(provider?.id);
  };
  // A pick from the search also opens its provider, for when the search is cleared.
  const choose = (provider: RouterProvider, model: string) => {
    if (isBlocked(provider)) return manage(provider);
    setExpanded(provider.id);
    void pick(provider, model);
  };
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
      choose(matches[0].provider, matches[0].model);
    }
  }
  return {
    pref, pick, picking, providers, err, note, canPick, expanded, setExpanded, query, setQuery, at, panel,
    isPinned, isBlocked, isAccountBlocked, manage, choose, rows, hasModels, words, matches, onSearchKey,
  };
}

type PickerView = ReturnType<typeof usePicker>;

/** Search and results share an arrow-key path. Providers and sliders keep their keys. */
function moveThroughModels(event: ReactKeyboardEvent<HTMLDivElement>) {
  const { currentTarget, target, key } = event;
  if (event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
  const search = currentTarget.querySelector<HTMLInputElement>('input[type=search]');
  const fromSearch = target === search;
  if (!fromSearch && !(target instanceof Element && target.matches('.picker-model'))) return;
  if (key !== 'ArrowDown' && key !== 'ArrowUp' && (fromSearch || (key !== 'Home' && key !== 'End'))) return;
  const models = [...currentTarget.querySelectorAll<HTMLButtonElement>('.picker-model:enabled')];
  if (!models.length) return;
  const at = models.findIndex((model) => model === target);
  const index = key === 'Home' ? 0 : key === 'End' ? models.length - 1
    : key === 'ArrowDown' ? Math.min(at + 1, models.length - 1) : fromSearch ? models.length - 1 : at - 1;
  event.preventDefault();
  event.stopPropagation();
  (models[index] ?? search)?.focus();
}

function AnchoredPicker({ picker, options }: { picker: PickerView; options: Props }) {
  const { onChoose, onClose, onManageProvider, reasoning, knobs } = options;
  const { pref, pick, picking, providers, err, expanded, setExpanded, query, setQuery, at, panel,
    isPinned, isBlocked, isAccountBlocked, manage, choose, rows, words, matches, onSearchKey } = picker;
  const open = rows.filter((provider) => !isBlocked(provider));
  const wanted = expanded ?? pref?.provider;
  const current = open.find((provider) => provider.id === wanted) ?? open[0];
  const detail = current && pickerDetail(current, false);
  const columnItem = (provider: RouterProvider) => {
    const blocked = isBlocked(provider);
    const detail = pickerDetail(provider, blocked).text;
    const label = blocked ? `${provider.label}: ${detail}. Open settings` : provider.label;
    return (
      <ButtonBase
        key={provider.id}
        type="button"
        aria-label={label}
        title={label}
        // Search results come from every provider, so none is open then.
        aria-pressed={blocked ? undefined : words.length === 0 && current?.id === provider.id}
        onClick={() => {
          if (blocked) return manage(provider);
          setQuery('');
          setExpanded(provider.id);
        }}
        className={cn('app-focus-ring picker-provider', blocked && BLOCKED)}
      >
        <ProviderMark provider={provider} />
        <span className="grid min-w-0 max-sm:hidden">
          <span className="truncate emphasis-label">{provider.label}</span>
          <span className="truncate type-caption text-muted">{blocked ? detail : modelCount(provider)}</span>
        </span>
      </ButtonBase>
    );
  };
  return (
    <Popover open onOpenChange={(open) => !open && onClose()}>
      <PopoverContent
        ref={panel}
        size="menu"
        label="Model"
        at={at}
        onKeyDown={moveThroughModels}
        // A fixed height: a switch of provider moves no row.
        className="h-[min(25rem,70dvh)] w-[min(42.5rem,calc(100vw-24px))] type-detail text-fg"
      >
        {/* Above both columns: it searches every provider. */}
        <SearchInput
          className="picker-search"
          clearLabel="Clear model search"
          onClear={() => setQuery('')}
          // A touch screen would raise its keyboard over the list; a tap on
          // the field still opens it.
          autoFocus={hasHardwarePointer()}
          enterKeyHint="go"
          aria-label="Search models"
          placeholder="Search all models"
          value={query}
          onChange={(event) => setQuery(event.target.value)}
          onKeyDown={onSearchKey}
          // A pick keeps the panel open, so it needs a way out that a finger can see.
          onCloseSearch={onClose}
          closeLabel="Close model picker"
        />
        <div className="picker-body">
          <nav aria-label="Providers" className="picker-column border-r border-dialog-edge">
            <div className="picker-providers">{rows.map(columnItem)}</div>
            {onManageProvider && (
              <ButtonBase
                type="button"
                aria-label="Add provider"
                title="Add provider"
                onClick={() => manage()}
                className="app-focus-ring picker-add"
              >
                <PlusIcon className="size-(--icon-row)" />
                <span className="truncate type-composer-copy emphasis-strong max-sm:hidden">Add provider</span>
              </ButtonBase>
            )}
          </nav>

          <div className="picker-results">
            {err && <Alert variant="destructive" className="m-(--layout-md)">{err.text}</Alert>}
            <div className="picker-list">
              {providers === null ? (
                <p className="px-(--layout-gutter) py-(--layout-md) text-muted">Loading models…</p>
              ) : words.length > 0 ? (
                matches.length > 0 ? (
                  <ul aria-label="Matching models" className="pb-(--layout-xs)">
                    {matches.map(({ provider, model }) => (
                      <li key={`${provider.id}:${model}`}>
                        <PanelRow
                          mark={<ProviderMark provider={provider} />}
                          model={model}
                          query={query}
                          aside={provider.label}
                          inputs={modelInputs(provider, model)}
                          isActive={isPinned(provider, model)}
                          isBusy={picking === rowKey(provider.id, model)}
                          isBlocked={isBlocked(provider)}
                          onPick={() => choose(provider, model)}
                        />
                      </li>
                    ))}
                  </ul>
                ) : (
                  <p className="px-(--layout-gutter) py-(--layout-md) text-muted [overflow-wrap:anywhere]">No model matches “{query.trim()}”.</p>
                )
              ) : current ? (
                <>
                  {detail?.isAlarm && <p className="px-(--layout-gutter) pt-(--layout-sm) pb-(--layout-xs) type-caption text-warn">{detail.text}</p>}
                  <ul aria-label={`${current.label} models`} className="pb-(--layout-xs)">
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
                            model={model}
                            aside={account.label}
                            pin={formatPin({ provider: current.id, label: account.label, model })}
                            inputs={modelInputs(current, model)}
                            isActive={isPinned(current, model, account.account)}
                            isBusy={picking === rowKey(current.id, model, account.account)}
                            isBlocked={isAccountBlocked(current, account)}
                            onPick={() => isAccountBlocked(current, account)
                              ? manage(current) : void pick(current, model, account.account)}
                          />
                        </li>
                      )),
                    ])}
                  </ul>
                </>
              ) : (
                <p className="px-(--layout-gutter) py-(--layout-md) text-muted">{rows.length > 0 ? 'No available providers.' : 'No signed-in providers.'}</p>
              )}
            </div>
            <ModelControls reasoning={reasoning} knobs={knobs} />
          </div>
        </div>
      </PopoverContent>
    </Popover>
  );
}

function ModelDialog({ picker, options }: { picker: PickerView; options: Props }) {
  const { onChoose, onClose, onManageProvider } = options;
  const { pref, pick, picking, providers, err, note, canPick, expanded, setExpanded, query, setQuery,
    isPinned, isBlocked, isAccountBlocked, manage, choose, rows, words, matches, hasModels, onSearchKey } = picker;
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
                    query={query}
                    aside={provider.label}
                    inputs={modelInputs(provider, model)}
                    isActive={isPinned(provider, model)}
                    isBusy={picking === rowKey(provider.id, model)}
                    isBlocked={isBlocked(provider)}
                    onPick={() => choose(provider, model)}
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
              const blocked = isBlocked(provider);
              const open = !blocked && expanded === provider.id;
              const detail = pickerDetail(provider, blocked);

              return (
                <div key={provider.id}>
                  <Item
                    className={cn('min-w-0 gap-(--layout-md)', blocked && BLOCKED)}
                    onClick={() => (blocked ? manage(provider) : setExpanded(open ? null : provider.id))}
                    title={blocked ? 'Open settings' : undefined}
                    aria-expanded={blocked ? undefined : open}
                  >
                    <ProviderSummary
                      provider={provider}
                      detail={detail.text}
                      isAlarm={detail.isAlarm}
                      isOpen={open}
                    />
                  </Item>

                  <CollapsibleContent open={open} className="border-t border-edge-strong bg-panel-2">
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
                                model={model}
                                aside={account.label}
                                pin={formatPin({ provider: provider.id, label: account.label, model })}
                                inputs={modelInputs(provider, model)}
                                isActive={isPinned(provider, model, account.account)}
                                isBusy={picking === rowKey(provider.id, model, account.account)}
                                isBlocked={isAccountBlocked(provider, account)}
                                onPick={() => isAccountBlocked(provider, account)
                                  ? manage(provider) : void pick(provider, model, account.account)}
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
        {providers !== null && onManageProvider && (
          <div className="sticky bottom-0 z-10 mt-auto shrink-0 border-t border-edge-strong bg-panel-2">
            <Item className="min-h-9 min-w-0 gap-(--layout-md) py-0 text-muted mouse:min-h-8" onClick={() => manage()}>
              <PlusIcon className="size-(--icon-action)" />
              Add provider
            </Item>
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

// A visible member session checks for grants and revocations without a reconnect.
const MEMBER_CATALOG_REFRESH_MS = 30_000;

/** Members see only the gateway's chat catalog and write only this session's model. */
export function MemberModelPicker({ client, sid, pin, onPicked }: {
  client: GatewayClient;
  sid: string;
  pin: ModelPref | null;
  onPicked: (pref: ModelPref | null) => void;
}) {
  const [catalog, setCatalog] = useState<{ client: GatewayClient; models: ProviderModel[]; signal: AbortSignal }>();
  const [open, setOpen] = useState(false);
  const [query, setQuery] = useState('');
  const [error, setError] = useState(false);
  const [saving, setSaving] = useState(false);
  const loadCatalog = useCallback(async (signal: AbortSignal) => {
    try {
      const { models } = await client.modelsCatalog(signal);
      if (!signal.aborted) {
        setCatalog({ client, models, signal });
        if (!models.length) setOpen(false);
      }
    } catch {
      if (!signal.aborted) { setCatalog(undefined); setOpen(false); }
    }
  }, [client]);
  useEffect(() => {
    const controller = new AbortController();
    let reading = false;
    const refresh = () => {
      if (reading || document.visibilityState === 'hidden') return;
      reading = true;
      void loadCatalog(controller.signal).finally(() => { reading = false; });
    };
    refresh();
    window.addEventListener('focus', refresh);
    window.addEventListener('online', refresh);
    document.addEventListener('visibilitychange', refresh);
    const timer = window.setInterval(refresh, MEMBER_CATALOG_REFRESH_MS);
    return () => {
      controller.abort();
      window.clearInterval(timer);
      document.removeEventListener('visibilitychange', refresh);
      window.removeEventListener('focus', refresh);
      window.removeEventListener('online', refresh);
    };
  }, [loadCatalog]);

  if (catalog?.client !== client || catalog.signal.aborted || !catalog.models?.length) return null;
  const { models, signal } = catalog;
  const words = query.trim().toLowerCase().split(/\s+/).filter(Boolean);
  const matches = models.filter(({ provider, name, label }) => {
    const hay = `${provider} ${name} ${modelName(name)} ${label}`.toLowerCase();
    return words.every((word) => hay.includes(word));
  });

  async function pick({ provider, name }: ProviderModel) {
    if (saving) return;
    setSaving(true);
    setError(false);
    try {
      const saved = await client.setSessionModel(sid, provider, name);
      if (signal.aborted) return;
      onPicked(saved ? { provider: saved.provider, model: saved.model } : null);
      setOpen(false);
    } catch {
      if (!signal.aborted) setError(true);
    }
    if (!signal.aborted) setSaving(false);
  }

  const title = pin?.model ? `${pin.provider}/${pin.model}` : 'Change provider and model';
  return (
    <>
      <ComposerResponseControls controls={{ model: {
        value: pin?.model ?? 'model', title,
        choose: () => { setOpen(true); setQuery(''); setError(false); },
      } }} />
      {open && (
        <Dialog variant="fit" within="session" onOpenChange={() => setOpen(false)}>
          <DialogContent title="Model" closeLabel="Close model picker" onClose={() => setOpen(false)}>
            <div className="sticky top-0 z-10 shrink-0 bg-panel-2">
              <SearchInput
                aria-label="Search models" placeholder="Search models" clearLabel="Clear model search"
                value={query} onChange={(event) => setQuery(event.target.value)} onClear={() => setQuery('')}
                onKeyDown={(event) => {
                  if (event.key === 'Enter' && matches[0]) { event.preventDefault(); void pick(matches[0]); }
                }}
              />
            </div>
            {error && <Alert variant="destructive" className="m-(--layout-md)">Could not change the model.</Alert>}
            {matches.length > 0 ? (
              <ul aria-label="Models" className="divide-y divide-edge">
                {matches.map((model) => (
                  <li key={JSON.stringify([model.provider, model.name])}>
                    <ModelRow model={model.name} aside={model.provider} query={query}
                      isActive={pin?.provider === model.provider && pin.model === model.name}
                      isBusy={saving} onPick={() => void pick(model)} />
                  </li>
                ))}
              </ul>
            ) : (
              <p className="py-(--layout-xxl) text-center"><Text variant="description">No matching models.</Text></p>
            )}
          </DialogContent>
        </Dialog>
      )}
    </>
  );
}

function ModelControls({ reasoning, knobs = [] }: Pick<Props, 'reasoning' | 'knobs'>) {
  const sliders = [
    ...(reasoning?.choices.length ? [{ ...reasoning, id: 'reasoning' as const }] : []),
    ...knobs.filter(({ choices }) => choices.length > 0),
  ];
  if (!sliders.length) return null;
  return (
    // Under the models, so the last slider shares its row with "Add provider".
    <div className="shrink-0">
      {sliders.map(({ id, label, choices, value, choose }) => {
        const { icon: Icon, hints } = KNOBS[id];
        return (
          <div key={id} role="group" aria-label={label} className="border-t border-dialog-edge">
            <LevelSlider
              label={label}
              icon={<Icon className="size-(--icon-row) shrink-0" />}
              levels={choices}
              value={value}
              name={levelName}
              hint={(level) => hints[level]}
              onPick={(picked) => void choose(picked)}
            />
          </div>
        );
      })}
    </div>
  );
}

function useModelSelection({ client, sid, pin, onChoose, onPicked, onClose }: Pick<Props,
  'client' | 'sid' | 'pin' | 'onChoose' | 'onPicked' | 'onClose'>) {
  // The session's project decides the providers that only projects register (#410).
  const fleet = useProviderFleet(client, sid);
  const [pinned, setPref] = useState<ModelPref | null>(null);
  // The pick on its way to the gateway. It shows at once, and the answer replaces it.
  const [wanted, setWanted] = useState<ModelPref | null>(null);
  const waiting = useRef<{ provider: string; model: string; account?: string } | null>(null);
  const isSaving = useRef(false);
  const pref = onChoose ? null : wanted ?? (pin === undefined ? pinned : pin);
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
  // A session pick keeps the picker open: the levels under the models belong to the same choice.
  // Picks save one after the other and only the newest waits, so the session ends on the last one.
  async function pick(provider: RouterProvider, model: string, account?: string) {
    if (onChoose) return choose({ provider: provider.id, model }, `${provider.id}:${model}`);
    if (!sid) return;
    waiting.current = { provider: provider.id, model, account };
    setWanted(waiting.current);
    if (isSaving.current) return;
    isSaving.current = true;
    while (waiting.current) {
      const next = waiting.current;
      waiting.current = null;
      await save(sid, next);
    }
    isSaving.current = false;
    setWanted(null);
  }

  async function save(session: string, { provider, model, account }: { provider: string; model: string; account?: string }) {
    try {
      const saved = await client.setSessionModel(session, provider, model, account);
      fleet.setErr(null);
      setPref(saved);
      if (saved) onPicked?.(saved);
    } catch (e) {
      fleet.setErr((e as Error).message);
    }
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
  pin = model,
  query = '',
  aside,
  inputs,
  isActive,
  isBusy,
  isBlocked = false,
  onPick,
}: {
  mark?: ReactNode;
  model: string;
  /** The exact text of the pin, for the tooltip. */
  pin?: string;
  /** The search, to mark in the name. */
  query?: string;
  aside?: string | null;
  inputs?: string[];
  isActive: boolean;
  isBusy: boolean;
  isBlocked?: boolean;
  onPick: () => void;
}) {
  return (
    <ButtonBase
      type="button"
      disabled={isBusy}
      aria-pressed={isActive}
      onClick={onPick}
      className={cn(
        'app-focus-ring flex min-h-(--layout-model-height) w-full items-center gap-(--layout-model-gap) px-(--layout-model-inset) text-left picker-model disabled:opacity-(--disabled-action-opacity)',
        isBlocked && BLOCKED,
      )}
    >
      {mark}
      <span className="picker-name">
        <span className="min-w-0 truncate" title={isBlocked ? `${pin}: open settings` : pin}>
          <Marked text={modelName(model)} needle={query} />
        </span>
        {aside && <span className="truncate type-caption emphasis-regular text-muted">{aside}</span>}
      </span>
      <InputMarks inputs={inputs} className="text-muted" />
    </ButtonBase>
  );
}

/** One model to pick: its whole name, its rank or provider, and a tick when pinned. */
function ModelRow({
  model,
  pin = model,
  query = '',
  aside,
  inputs,
  isActive,
  isBusy,
  isBlocked = false,
  onPick,
}: {
  model: string;
  /** The exact text of the pin, for the tooltip. */
  pin?: string;
  /** The search, to mark in the name. */
  query?: string;
  aside?: string | null;
  inputs?: string[];
  isActive: boolean;
  isBusy: boolean;
  isBlocked?: boolean;
  onPick: () => void;
}) {
  return (
    <Item
      size="sm"
      className={cn('min-w-0 gap-(--layout-md)', isBlocked && BLOCKED)}
      selected={isActive}
      disabled={isBusy}
      aria-pressed={isActive}
      onClick={onPick}
    >
      <Text variant="option" title={pin} className="min-w-0 flex-1 emphasis-strong [overflow-wrap:anywhere]">
        <Marked text={modelName(model)} needle={query} />
      </Text>
      {aside && (
        <Text variant="meta" className="shrink-0">
          {aside}
        </Text>
      )}
      <InputMarks inputs={inputs} className="text-muted" />
      <span className="flex w-4 shrink-0 justify-center text-accent-ink" aria-hidden>
        {isActive && <CheckIcon className="size-(--icon-row)" />}
      </span>
    </Item>
  );
}
