import { useAbortableLoad } from '../../lib/use-abortable-load';
import { settingPreview, type SettingAction } from './setting-preview';
import { NestedFieldStatus, useFieldSaves } from '@/components/ui/use-field-saves';
import { SaveIndicator } from '@/components/ui/save-status';
import { SettingFeedback, useSaveStatus } from '@/components/ui/use-save-status';
import { useEditorBoundary } from '@/components/ui/use-editor-boundary';
import { FormLabel } from '@/components/ui/form-label';
import { SettingInfo } from '@/components/ui/setting-info';
import { Fragment, type ReactNode, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { reserveAuthTab, watchAuth, type AuthTab, type AuthWatch } from '../../lib/oauth';
import { projectName } from '../../lib/path';
import { SwipeActions, type SwipeAction } from '../../components/SwipeActions';

import {
  GatewayClient,
  GatewayError,
  GatewayOAuthError,
  INCOMPATIBLE_STATUS,
  onSettingsChanged,
} from '../../lib/gateway';
import { filterSettings, settingsSections, replaceSetting, settingWriteMessage } from '../../lib/setting-tree';
import type {
  GatewayConn,
  McpAuthFlow,
  McpServer,
  McpKeep,
  McpServerInput,
  McpTransport,
  SettingDecidedIn,
  SettingValue,
  SettingsProjectExtensions,
  SettingsScope,
  SpeechPrefs,
  Toggle,
  ToggleGroup,
} from '../../lib/types';
import {
  AccountKeyIcon,
  AlertIcon,
  LoadingIcon,
  McpIcon,
  MinusIcon,
  RefreshIcon,
  AddressIcon,
  AppIcon,
  ArrowOutIcon,
  FastIcon,
  MemoryIcon,
  TimerIcon,
  CircleSlashIcon,
  ChevronIcon,
  PlayIcon,
  PlusIcon,
  StopIcon,
  TrashIcon,
} from '../../components/icons';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { ItemConfirm } from '@/components/ui/item';
import { Select } from '@/components/ui/select';
import { Switch } from '@/components/ui/switch';
import { Text } from '@/components/ui/text';
import { Toggle as ToggleControl } from '@/components/ui/toggle';
import {
  AddProviderButton,
  AddProviderPicker,
  ProviderRows,
  unscopedMessage,
  useProviderAuth,
} from '../../components/ProviderAuth';
import { NotificationsPanel } from './NotificationSettings';
import { SpeechEnginesPanel, type SaveSpeechPrefs } from './SpeechSettings';
import { DecisionModelsPanel } from './DecisionModelsPanel';
import { GenerationModelsPanel } from './GenerationModelsPanel';
import { matchesEngineModel } from './engine-model-search';
import { SettingsGroup, SettingsDisclosure, SettingsItemList } from './SettingsSection';
import { SettingsLoading, SettingsPanel, SettingsSection } from './SettingsLayout';
import { isExtensionGroup, isSkillGroup, splitExtensionSkills } from './extension-groups';
import { ExtensionsPanel, SkillSources, type SettingHead } from './ExtensionSettings';
import { ownsLegend, SettingField, SettingMachine, SettingState, SettingTag } from './SettingField';
import { machineLabel } from '../../lib/fleet';
import { PresetsField } from './PresetsField';
import { ModelsField } from './ModelsField';

/** Closed-choice setting: one shared picker, with saving disabling input. */
export function EnumSetting({
  toggle,
  busy = false,
  disabled = false,
  onPick,
}: {
  toggle: Toggle;
  busy?: boolean;
  /** Locked by a more specific scope: the value shows, but cannot change. */
  disabled?: boolean;
  onPick: (value: string) => void;
}) {
  return (
    <Select
      className="w-28 self-center justify-end border-0 bg-transparent pr-0 sm:w-40"
      aria-label={toggle.label}
      aria-busy={busy}
      value={typeof toggle.value === 'string' ? toggle.value : ''}
      disabled={busy || disabled}
      onValueChange={onPick}
      options={(toggle.choices ?? []).map((choice) => ({
        value: choice,
        label: toggle.choice_labels?.[choice] ?? choice,
      }))}
    />
  );
}

type FieldFeedback = ReturnType<typeof useSaveStatus>;

// Keep the acknowledged status on the row even when a new value remounts its input.
function fieldStatus(feedback: FieldFeedback | undefined, dirty: boolean, invalid = false) {
  if (invalid) return 'error';
  if (feedback && feedback.status !== 'idle') return feedback.status;
  return dirty ? 'dirty' : 'idle';
}

/** Leaving the field or pressing Enter saves the draft. */
export function StringSetting({
  toggle,
  feedback,
  busy,
  disabled = false,
  onSave,
}: {
  toggle: Toggle;
  feedback?: FieldFeedback;
  busy: boolean;
  /** Locked by a more specific scope: the value shows, but cannot change. */
  disabled?: boolean;
  onSave: (value: string) => Promise<boolean>;
}) {
  const saved = typeof toggle.value === 'string' ? toggle.value : '';
  const [draft, setDraft] = useState(saved);
  const changed = draft !== saved;
  // A row that accepts a blank value saves it: that removes the saved value.
  const canSave = Boolean(toggle.is_optional) || Boolean(draft.trim());
  const multiline = toggle.multiline || toggle.editor === 'multiline';
  const edit = (value: string) => {
    feedback?.setStatus('idle');
    setDraft(value);
  };
  const save = () => {
    if (!busy && !disabled && changed && canSave) {
      void onSave(draft).then((ok) => {
        if (ok) setDraft(draft.trim());
      });
    }
  };
  const editor = useEditorBoundary({
    enabled: changed && !disabled,
    onLeave: save,
    onCancel: () => edit(saved),
  });
  return (
    <form
      className="min-w-0 space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-xs)"
      {...editor}
      aria-busy={busy}
      onSubmit={(event) => {
        event.preventDefault();
        save();
      }}
    >
      <FormLabel status={fieldStatus(feedback, changed, changed && !canSave)} label={toggle.label} hint={toggle.description} tag={<SettingTag />}>
        {multiline ? (
          <Input multiline aria-label={toggle.label} value={draft} disabled={busy || disabled}
            onChange={(event) => edit(event.target.value)} />
        ) : (
          <Input
            aria-label={toggle.label}
            value={draft}
            maxLength={toggle.max_length}
            disabled={busy || disabled}
            required={!toggle.is_optional}
            onChange={(event) => edit(event.target.value)}
          />
        )}
      </FormLabel>
    </form>
  );
}

function secretRemovalCost({ inherited_source: source }: Toggle) {
  return source && source !== 'default' ? `The ${source} value applies again.` : undefined;
}

/**
 * Gateway-backed secret: the row action, Set or Replace, shows only whether a value is saved. A new value
 * is typed into a masked field, sent once, and cleared from this state at once.
 */
export function SecretSetting({
  toggle,
  feedback,
  busy,
  disabled = false,
  onSave,
  onRemove,
}: {
  toggle: Toggle;
  feedback?: FieldFeedback;
  busy: boolean;
  /** Locked by a more specific or a wider scope: the status shows, but cannot change. */
  disabled?: boolean;
  onSave: (value: string) => Promise<boolean>;
  /** Present only when this row's own target holds the value. */
  onRemove?: () => Promise<boolean> | void;
}) {
  const [isEditing, setIsEditing] = useState(false);
  const [isRemoveAsked, setIsRemoveAsked] = useState(false);
  const [draft, setDraft] = useState('');
  // The panel's error banner can be scrolled away, so a failed save also speaks here.
  const [isFailed, setIsFailed] = useState(false);
  const action = useRef<HTMLButtonElement>(null);
  const remove = useRef<HTMLButtonElement>(null);
  const field = useRef<HTMLInputElement>(null);
  const retryFocus = useRef(false);
  // A closed form or question gives focus back to the row, never to the page.
  const refocus = useRef<'action' | 'remove' | null>(null);
  const isSet = toggle.is_set === true;
  useEffect(() => {
    // A disabled button cannot take focus, so wait until the request settles.
    if (isEditing || isRemoveAsked || busy || !refocus.current) return;
    const target = refocus.current === 'remove' ? remove.current : null;
    refocus.current = null;
    (target ?? action.current)?.focus();
  }, [isEditing, isRemoveAsked, busy]);
  // Only an explicit submit returns focus. Tab and clicks keep their destination.
  useEffect(() => {
    if (isFailed && !busy && retryFocus.current) field.current?.focus();
  }, [isFailed, busy]);
  const close = (restoreFocus: boolean) => {
    setDraft('');
    setIsFailed(false);
    refocus.current = restoreFocus ? 'action' : null;
    setIsEditing(false);
  };
  const save = (restoreFocus: boolean) => {
    if (busy || disabled) return;
    if (!draft.trim()) {
      if (!restoreFocus) close(false);
      return;
    }
    // Never leave the typed secret in the editor while the request runs.
    setDraft('');
    setIsFailed(false);
    retryFocus.current = restoreFocus;
    void onSave(draft).then((ok) => {
      if (ok) close(restoreFocus);
      else setIsFailed(true);
    });
  };
  const editor = useEditorBoundary({
    enabled: isEditing && !disabled,
    onLeave: () => save(false),
    onCancel: () => {
      feedback?.setStatus('idle');
      close(true);
    },
  });
  if (isRemoveAsked && onRemove)
    return (
      <ItemConfirm
        question={`Remove ${toggle.label}?`}
        cost={secretRemovalCost(toggle)}
        keepLabel="Keep"
        confirmLabel={busy ? 'Removing…' : 'Remove'}
        isBusy={busy}
        onKeep={() => {
          refocus.current = 'remove';
          setIsRemoveAsked(false);
        }}
        onConfirm={() => {
          void Promise.resolve(onRemove()).then(() => {
            refocus.current = 'action';
            setIsRemoveAsked(false);
          });
        }}
      />
    );
  return (
    <div className="grid min-w-0 grid-cols-[minmax(0,1fr)_auto] items-center gap-x-(--layout-gap) px-(--layout-gutter) py-(--layout-hairline) min-h-(--layout-row)">
      <div className="flex min-w-0 items-center">
        <Text as="p" variant="label" className="break-words">{toggle.label}<SettingTag /></Text>
        <SaveIndicator label={toggle.label} status={fieldStatus(feedback, !!draft.trim(), isFailed)} />
        <SettingInfo label={toggle.label} hint={toggle.description} />
      </div>
      {/* On a phone the actions take their own line, so the label keeps the width. */}
      <div className="col-span-2 flex min-w-0 flex-wrap items-center justify-end gap-(--layout-gap) mt-(--layout-xs) empty:hidden sm:col-span-1 sm:mt-0">
        {!isEditing && (
          <Button
            ref={action}
            type="button"
            variant="outline"
            size="panel"
            disabled={busy || disabled}
            onClick={() => setIsEditing(true)}
          >
            {isSet ? 'Replace' : 'Set'}
          </Button>
        )}
        {!isEditing && onRemove && (
          <Button
            ref={remove}
            type="button"
            variant="outline"
            size="panel"
            disabled={busy || disabled}
            onClick={() => setIsRemoveAsked(true)}
          >
            Remove
          </Button>
        )}
      </div>
      {isEditing && (
        <form
          className="settings-expanded col-span-2 flex min-w-0 flex-wrap items-center justify-end gap-(--layout-gap)"
          {...editor}
          aria-busy={busy}
          onSubmit={(event) => {
            event.preventDefault();
            save(true);
          }}
        >
          <div className="min-w-0 flex-1 basis-48">
            <Input
              ref={field}
              type="password"
              aria-label={toggle.label}
              value={draft}
              maxLength={toggle.max_length}
              disabled={busy || disabled}
              autoComplete="off"
              autoCorrect="off"
              autoCapitalize="off"
              spellCheck={false}
              data-1p-ignore
              data-lpignore="true"
              autoFocus
              onChange={(event) => {
                feedback?.setStatus('idle');
                setIsFailed(false);
                setDraft(event.target.value);
              }}
            />
          </div>
          {isFailed && (
            <p role="alert" className="w-full face-app type-settings-detail text-err">
              Not saved. Enter the value again.
            </p>
          )}
        </form>
      )}
    </div>
  );
}

/** Values compare by content: an object's key order is not a change. */
function sameValue(a: unknown, b: unknown): boolean {
  const canonical = (value: unknown): unknown =>
    Array.isArray(value)
      ? value.map(canonical)
      : value && typeof value === 'object'
        ? Object.fromEntries(
            Object.entries(value)
              .sort(([left], [right]) => left.localeCompare(right))
              .map(([key, item]) => [key, canonical(item)]),
          )
        : value;
  return JSON.stringify(canonical(a)) === JSON.stringify(canonical(b));
}

// A setting is written atomically, but each nested label reports its own change.
function settingSnapshot(value: SettingValue) {
  const snapshot: Record<string, string> = { value: JSON.stringify(value) };
  function row(prefix: string, entry: unknown) {
    if (!entry || typeof entry !== 'object') return;
    for (const [key, part] of Object.entries(entry)) snapshot[prefix + key] = JSON.stringify(part);
  }
  if (Array.isArray(value)) value.forEach((entry, index) => row(`${index}.`, entry));
  else if (value && typeof value === 'object') {
    row('', value);
    if (Array.isArray(value.rules)) value.rules.forEach((entry, index) => row(`rules.${index}.`, entry));
  }
  return snapshot;
}

/**
 * Write a complete value on field exit. Invalid text stays in the form.
 */
export function ValueSetting({
  toggle,
  feedback,
  busy,
  disabled = false,
  onSave,
}: {
  toggle: Toggle;
  feedback?: FieldFeedback;
  busy: boolean;
  /** Locked by a more specific scope: the value shows, but cannot change. */
  disabled?: boolean;
  onSave: (value: SettingValue) => Promise<boolean>;
}) {
  const saved = toggle.value ?? (toggle.type === 'array' ? [] : toggle.type === 'object' ? {} : 0);
  const [draft, setDraft] = useState<SettingValue>(saved);
  const [raw, setRaw] = useState<string | undefined>(undefined);
  const [error, setError] = useState<string | undefined>(undefined);
  const [saveError, setSaveError] = useState<string | undefined>(undefined);
  const fieldError = error ?? saveError;
  const fields = useFieldSaves(settingSnapshot(draft));
  const changed = error !== undefined || !sameValue(draft, saved);
  const cancel = () => {
    feedback?.setStatus('idle');
    fields.begin(settingSnapshot(saved));
    setDraft(saved);
    setRaw(undefined);
    setError(undefined);
    setSaveError(undefined);
  };
  const save = () => {
    if (!disabled && (changed || fields.summary === 'saving') && error === undefined) {
      setSaveError(undefined);
      void fields.commit(() => onSave(draft).catch((cause: Error) => {
        setSaveError(cause.message);
        return false;
      }));
    }
  };
  const editor = useEditorBoundary({
    enabled: (changed || fields.summary === 'saving') && !disabled,
    onFieldLeave: save,
    onLeave: save,
    onCancel: cancel,
  });
  return (
    <form
      className="flex min-h-(--layout-row) min-w-0 flex-col justify-center gap-(--layout-gap) px-(--layout-gutter) py-(--layout-xs)"
      {...editor}
      aria-busy={busy}
      noValidate={toggle.type === 'number'}
      onSubmit={(event) => {
        event.preventDefault();
        save();
      }}
    >
      <SettingFeedback.Provider value={<SaveIndicator label={toggle.label} status={fieldStatus(feedback, changed, !!fieldError)} />}>
        {/* A list's own legend holds the label, the description and its add action. */}
        {!ownsLegend(toggle) && (
          <div className="flex min-w-0 items-center">
            <Text as="p" variant="label" className="break-words">{toggle.label}<SettingTag /></Text>
            <SettingInfo label={toggle.label} hint={toggle.description} />
          </div>
        )}
        {/* Safari counts a flex-item fieldset's legend twice in its height; a block parent avoids it. */}
        <div className="min-w-0">
          <NestedFieldStatus.Provider value={fields.field}>
            <SettingField
              setting={toggle}
              value={draft}
              disabled={disabled || (busy && fields.summary !== 'saving')}
              raw={raw}
              onChange={(value, keepRaw) => {
                feedback?.setStatus('idle');
                setSaveError(undefined);
                setDraft(value);
                if (!keepRaw) {
                  setRaw(undefined);
                  setError(undefined);
                }
              }}
              onRawChange={(text, problem) => {
                feedback?.setStatus('idle');
                setRaw(text);
                setError(problem);
                setSaveError(undefined);
              }}
            />
          </NestedFieldStatus.Provider>
        </div>
      </SettingFeedback.Provider>
      {fieldError && (
        <p className="text-err" role="alert">
          <Text variant="description" ink="inherit">
            {fieldError}
          </Text>
        </p>
      )}
    </form>
  );
}

/** The settings dialog name of a scope: global settings are Machine settings. */
export function scopeTitle(scope: SettingsScope): string {
  return scope === 'global' ? 'Machine' : `${scope.charAt(0).toUpperCase()}${scope.slice(1)}`;
}

/**
 * Why this row is read-only here, or null: the tooltip of its `(locked)` mark. A wider scope decides an inherited extension
 * setting (#373). A more specific scope can also decide the row for the open session:
 * changing it here would not change what that session uses.
 */
export function lockNote(toggle: Toggle): string | null {
  if (toggle.lock_reason) return toggle.lock_reason;
  if (toggle.decided_in) {
    return `Set in ${scopeTitle(toggle.decided_in.scope)} settings. You cannot change it per ${toggle.scope ?? 'scope'}.`;
  }
  // A restricted boolean denies with false, a restricted enum with its first choice.
  const denied = toggle.type === 'enum' ? toggle.value === toggle.choices?.[0] : toggle.enabled === false;
  if (toggle.inheritance === 'restrict' && denied && toggle.source
      && toggle.source !== 'default' && toggle.source !== toggle.scope) {
    return `${toggle.source.charAt(0).toUpperCase()}${toggle.source.slice(1)} settings deny this permission. This scope cannot allow it.`;
  }
  const by = toggle.overridden_by;
  if (!by) return null;
  const where = `${by.scope.charAt(0).toUpperCase()}${by.scope.slice(1)} settings`;
  const effect =
    by.enabled !== undefined
      ? `turn this ${by.enabled ? 'on' : 'off'}`
      : (toggle.type === 'enum' || toggle.type === 'number') && by.value !== undefined
        ? `set this to ${String(by.value)}`
        : 'set this';
  return `${where} ${effect} for this session. Change it in ${where}.`;
}

/**
 * One setting row and the rows under it, at any depth. Each level stands one step in.
 * A boolean parent that is off shows no rows under it: they cannot act until it is on.
 */
export function settingTree(toggle: Toggle, render: (toggle: Toggle) => ReactNode): ReactNode {
  const children = toggle.type === 'boolean' && toggle.enabled === false ? [] : toggle.children ?? [];
  return (
    <Fragment key={toggle.id}>
      {render(toggle)}
      {children.length > 0 && (
        <div className="settings-expanded ps-(--layout-md) sm:ps-(--layout-lg)">
          {children.map((child) => settingTree(child, render))}
        </div>
      )}
    </Fragment>
  );
}

/** The machine and scoped dialogs share the value row; only scopes can inherit. */
type SettingRowProps = {
  toggle: Toggle;
  /** The gateway's refusal of this row's last write, for an editor that shows it in place. */
  error?: string | null;
  busy: boolean;
  preview?: boolean | string;
  /** Only on the row that names an extension: the label is its heading, with its scope beside it. */
  head?: SettingHead;
  onToggle: () => Promise<boolean>;
  onPick: (value: SettingValue) => Promise<boolean>;
  onInherit?: () => Promise<boolean>;
  /** Removes a secret's saved value at this row's own target; scoped rows use `onInherit`. */
  onRemove?: () => Promise<boolean>;
  /** Opens the settings that decide a read-only inherited row. */
  onOpenSettings?: (where: SettingDecidedIn) => void;
};

function useSettingEditor({ toggle, busy, preview, head, error, onToggle, onPick, onInherit, onRemove, onOpenSettings }: SettingRowProps) {
  const feedback = useSaveStatus();
  const { status, setStatus } = feedback;
  const track = async (write: () => Promise<boolean>) => {
    setStatus('saving');
    const ok = await write().catch((error) => {
      setStatus('error');
      throw error;
    });
    setStatus(ok ? 'saved' : 'error');
    return ok;
  };
  const pick = (value: SettingValue) => track(() => onPick(value));
  const remove = onRemove ?? onInherit;
  const lock = lockNote(toggle);
  // One word beside the label says the state; the reason is its tooltip.
  const state = lock
    ? { word: 'locked' as const, reason: lock }
    : onInherit && !toggle.is_override
      ? { word: 'inherited' as const, reason: `Inherited from ${toggle.source ?? 'default'}` }
      : null;
  const isSecret = toggle.editor === 'secret';
  // Only the target that holds the value can remove it.
  const isOwnSecret = isSecret
    && (toggle.is_override === true || (toggle.is_set === true && toggle.source === (toggle.scope ?? 'global')));

  return {
    toggle, busy, preview, head, error, onToggle, onInherit, onOpenSettings, feedback, status,
    track, pick, remove, lock, state, isSecret, isOwnSecret,
  };
}

type SettingEditorModel = ReturnType<typeof useSettingEditor>;

function SettingLabel({ model }: { model: SettingEditorModel }) {
  const { toggle, head, status } = model;
  return (
    <div className="min-w-0">
      <div className="flex items-center">
        {toggle.id === 'speech_model_memory' && <MemoryIcon className="mr-(--layout-gap) size-4 text-dialog-hint" />}
        {toggle.id === 'speech_preload_model' && <FastIcon className="mr-(--layout-gap) size-4 text-dialog-hint" />}
        <Text as={head ? (head.level === 4 ? 'h4' : head.level === 5 ? 'h5' : 'h6') : 'p'} id={head?.id} variant={head ? 'heading' : 'label'} className="min-w-0 break-words">{toggle.label}</Text>
        <SaveIndicator status={status} label={toggle.label} />
        {!head && <SettingInfo label={toggle.label} hint={toggle.description} />}
        {toggle.is_experimental && (
          <span className="ml-(--layout-sm) bg-thinking-surface px-(--layout-xs) face-app type-settings-detail text-warn">Experimental</span>
        )}
        <SettingTag />
        {head?.scope && <Text variant="meta" className="ms-auto">{head.scope}</Text>}
      </div>
    </div>
  );
}

function SettingControl({ model }: { model: SettingEditorModel }) {
  const {
    toggle, busy, preview, error, onToggle, onInherit, feedback, status, track, pick, remove, lock,
    isSecret, isOwnSecret,
  } = model;
  if (isSecret) {
    return (
      <SecretSetting key={toggle.id} toggle={toggle} busy={busy} disabled={lock !== null}
        feedback={feedback} onSave={pick} onRemove={isOwnSecret && remove ? () => track(remove) : undefined} />
    );
  }
  if (toggle.editor === 'presets') {
    return (
      <PresetsField toggle={toggle} busy={busy} disabled={lock !== null} error={error} status={status} onSave={pick} />
    );
  }
  if (toggle.editor === 'models') {
    return (
      <ModelsField asPanel={!onInherit} toggle={toggle} busy={busy} disabled={lock !== null} status={status} onSave={pick} />
    );
  }
  if (toggle.type === 'string') {
    return (
      <StringSetting key={`${toggle.id}:${toggle.value}`} toggle={toggle} busy={busy} disabled={lock !== null} feedback={feedback} onSave={pick} />
    );
  }
  if (toggle.type === 'number' || toggle.type === 'array' || toggle.type === 'object') {
    return (
      <ValueSetting key={toggle.id} toggle={toggle} busy={busy} disabled={lock !== null} feedback={feedback} onSave={pick} />
    );
  }
  return (
    <div className="grid min-w-0 grid-cols-[minmax(0,1fr)_auto] min-h-(--layout-row) items-center gap-x-(--layout-gap) gap-y-(--layout-xs) px-(--layout-gutter)">
      <SettingLabel model={model} />
      {toggle.type === 'boolean' && <Switch className="self-center" label={toggle.label} checked={typeof preview === 'boolean' ? preview : !!toggle.enabled} isBusy={busy} disabled={busy || lock !== null} onCheckedChange={() => void track(onToggle)} />}
      {toggle.type === 'enum' && <EnumSetting toggle={typeof preview === 'string' ? { ...toggle, value: preview } : toggle} busy={busy} disabled={lock !== null} onPick={(value) => void pick(value)} />}
    </div>
  );
}

function SettingScope({ model }: { model: SettingEditorModel }) {
  const { toggle, busy, onInherit, onOpenSettings, track, lock, isSecret } = model;
  return (
    <>
      {toggle.decided_in && onOpenSettings && (
        <div className="flex justify-end px-(--layout-gutter) pb-(--layout-sm)">
          <Button variant="outline" size="panel" onClick={() => onOpenSettings(toggle.decided_in!)}>
            Open {scopeTitle(toggle.decided_in.scope)} settings
          </Button>
        </div>
      )}
      {onInherit && toggle.is_override && !toggle.decided_in && (
        <div className="flex flex-wrap items-center justify-between gap-(--layout-gap) px-(--layout-gutter) pb-(--layout-sm)">
          <Text variant="description">Set here</Text>
          {/* A secret row removes its own value with a confirmed Remove instead. */}
          {!isSecret && <Button variant="outline" size="panel" disabled={busy || (lock !== null && toggle.inheritance !== 'restrict')} onClick={() => void track(onInherit)}>Use inherited value</Button>}
        </div>
      )}
    </>
  );
}

export function SettingRow(props: SettingRowProps) {
  const model = useSettingEditor(props);
  const { state } = model;
  return (
    <SettingState.Provider value={state}>
      <div>
        <SettingControl model={model} />
        <SettingScope model={model} />
      </div>
    </SettingState.Provider>
  );
}

const MODELS_TITLE = 'Models';

/** One page of a machine's settings: a fixed section, or a group the gateway names. */
export type MachineSection = 'general' | 'engines' | 'models' | 'skills' | 'mcp' | 'extensions' | `group:${string}`;

const behaviorLabels: Record<string, string> = {
  provider_fallback: 'Provider fallback',
  vision_fallback_describe: 'Image descriptions',
  refusal_fallback: 'Refusal fallback',
};

function routingLabel(row: Toggle) {
  if (row.id === 'model_routing') return 'Agents';
  if (row.id === 'subagent_models') return 'Subagents';
  return row.label;
}

/**
 * What a search keeps of one machine's catalog. The machine's panel draws from it, and the
 * settings dialog hides a machine whose search keeps nothing.
 */
export function searchMachine(groups: readonly ToggleGroup[], search: string) {
  const needle = search.toLowerCase().trim();
  const hit = (...texts: string[]) => !needle || texts.join(' ').toLowerCase().includes(needle);
  // A search keeps the rows that match by name or description, and a whole group that matches by title.
  const sections = splitExtensionSkills(settingsSections(groups));
  const modelRows = sections.find((group) => group.id === 'providers')?.toggles.filter((row) =>
    row.editor === 'models' && hit(MODELS_TITLE, 'Routing', routingLabel(row), row.label),
  ) ?? [];
  const catalog = sections.map((group) => group.id === 'providers'
    ? { ...group, toggles: group.toggles.filter((row) => row.editor !== 'models') }
    : group);
  const soundRows = catalog
    .filter((group) => group.id === 'general' || group.id === 'sounds')
    .flatMap((group) => group.toggles)
    .filter((row) => row.id === 'sounds' || row.id === 'sound_presets');
  const sounds = hit('Notifications') ? soundRows : filterSettings(soundRows, (row) => hit(row.label, row.description ?? ''));
  const speechRows = catalog.flatMap((group) => group.toggles)
    .filter((row) => row.id === 'speech_model_memory' || row.id === 'speech_preload_model');
  const showSpeechGroup = hit('Engines') || hit('Speech engines', 'Speech to text', 'Text to speech', 'voice', 'ASR', 'TTS');
  const speechOptions = showSpeechGroup || hit('Resources') ? speechRows :
    filterSettings(speechRows, (row) => hit(row.label, voiceLabel(row), row.description ?? ''));
  // The timeout ID carries the model ref, so search can keep a machine before reading residency.
  const idlePrefix = 'engine_idle_';
  const engineModelMatches = (row: Toggle) => row.id.startsWith(idlePrefix) &&
    matchesEngineModel(row.id.slice(idlePrefix.length), needle);
  const engineGroup = catalog.find((group) => group.id === 'engines');
  const speechSet = new Set(speechRows);
  const soundSet = new Set(soundRows);
  const engineOptions = engineGroup?.toggles.filter((row) => !speechSet.has(row)) ?? [];
  const engineRows = hit('Engines') || hit('Idle timeout per model', 'Resources') ? engineOptions :
    filterSettings(engineOptions, (row) => hit(row.label, row.description ?? '', row.id) || engineModelMatches(row));
  const showDecisionGroup = hit('Engines') || hit('Decision models', 'System One', 'SystemOne');
  const isDecisionShown = showDecisionGroup || engineOptions.some(engineModelMatches);
  const decisionSearch = showDecisionGroup ? '' : needle;
  const shown = catalog
    .map((group) => {
      const rows = group.toggles.filter((row) => !soundSet.has(row) && !speechSet.has(row));
      const toggles = (group.id === 'providers' ? hit(MODELS_TITLE, 'Behavior') : hit(group.title)) || (isSkillGroup(group) && hit('Skills'))
        ? rows
        : filterSettings(rows, (toggle) => hit(toggle.label, behaviorLabels[toggle.id] ?? '', toggle.description ?? ''));
      return { ...group, toggles };
    })
    .filter((group) => !needle || group.toggles.length > 0);
  // The gateway names the sections. This machine adds its own panels to the section with the same id.
  const section = (id: string) => shown.find((group) => group.id === id);
  const general = section('general');
  const providers = section('providers');
  // Older gateways still send Voice as its own section; its rows stand in General.
  const voice = section('voice');
  const skills = shown.filter(isSkillGroup);
  const sectionIds = ['general', 'engines', 'providers', 'voice'];
  // Panels without setting rows stand in a search only when their own name matches.
  const extensions = (hit('Extensions') ? sections : shown).filter(isExtensionGroup);
  const isNotificationsShown = hit('Notifications') || sounds.length > 0;
  const isSpeechShown = showSpeechGroup;
  const isGenerationShown = hit(
    'Engines', 'Generation models', 'GGUF', 'multimodal', 'llama.cpp', 'libmtmd',
    'MLX', 'safetensors', 'Metal', 'CUDA', 'CPU', 'backends',
  );
  const isEnginesShown = isSpeechShown || speechOptions.length > 0 || isGenerationShown || isDecisionShown || engineRows.length > 0;
  const isProvidersShown = hit(MODELS_TITLE, 'Providers') || Boolean(providers?.toggles.length) || modelRows.length > 0;
  const isMcpShown = hit('MCP servers');
  const generalRows = general?.toggles.filter((toggle) => !toggle.is_experimental) ?? [];
  const experimentalRows = general?.toggles.filter((toggle) => toggle.is_experimental) ?? [];
  const isGeneralShown =
    generalRows.length > 0 || experimentalRows.length > 0 || Boolean(voice) || isNotificationsShown;
  const otherGroups = shown.filter(
    (group) => group.toggles.length > 0 && !isExtensionGroup(group) && !isSkillGroup(group) && !sectionIds.includes(group.id),
  );
  const isEmpty =
    Boolean(needle) && !isGeneralShown && !isEnginesShown && !isProvidersShown && otherGroups.length === 0 && !skills.length && !isMcpShown && !extensions.length;
  return {
    needle, general, providers, modelRows, voice, skills, extensions, otherGroups, generalRows, experimentalRows,
    sounds, isNotificationsShown, isSpeechShown, isProvidersShown, isMcpShown,
    isGeneralShown, isEmpty, speechOptions, engineRows, isEnginesShown, isDecisionShown, isGenerationShown, decisionSearch,
  };
}

/**
 * ONE MACHINE'S OWN SETTINGS, standing under that machine's own row in `SettingsDialog`.
 *
 * These panels used to be a dialog of their own — `Machine settings`, opened from a
 * machine's `⋯` — so the two halves of one question ("where do I change this?") stood
 * behind two different doors that could not be open at once. The panels are unchanged;
 * what left is the frame around them, and the dialog now owns Escape, the title and
 * the way out.
 */
function settingsGroups(settings: Awaited<ReturnType<GatewayClient['settings']>>) {
  return settings.groups ?? [];
}

type MachineSettingsProps = {
  gateway: GatewayConn;
  speechPrefs: SpeechPrefs;
  onSpeechChange: SaveSpeechPrefs;
  /** The session open on this machine: rows its own scopes decide stay locked. */
  contextSessionId?: string;
  /** Opens the Providers band, for a route from the model picker. */
  isProvidersOpen?: boolean;
  /** Focuses this provider's row in the Providers band (#406). */
  focusProviderId?: string;
  /** The dialog's search: only matching rows and panels stand. */
  search?: string;
  /** Draw only this section (`MachineSection`), as one page of the settings screen. */
  only?: MachineSection;
  /** Hears each catalog this machine answers with, so the screen can list its sections. */
  onGroups?: (groups: ToggleGroup[]) => void;
};

function useMachineSections({
  gateway,
  speechPrefs,
  onSpeechChange,
  contextSessionId,
  isProvidersOpen = false,
  focusProviderId,
  search = '',
  only,
  onGroups,
}: MachineSettingsProps) {
  // ONE CLIENT PER MACHINE, and the transport pair is its whole identity. A fresh
  // `new GatewayClient(...)` per render re-fired every panel's `load` on every
  // unrelated re-render of the dialog; renaming a machine — a field no client reads
  // — must not rebuild it either. The panels mount only while this machine's row is
  // open, so nothing here talks to a gateway the reader has not opened.
  const client = useMemo(
    () => new GatewayClient({ url: gateway.url, token: gateway.token }),
    [gateway.url, gateway.token],
  );
  const machineTitle = machineLabel(gateway);
  const settingMachine = useMemo(() => ({ client, label: machineTitle }), [client, machineTitle]);
  const { groups, pending, rowErr, save, failure, err, load, projectExtensions } =
    useMachineCatalog(client, contextSessionId, onGroups);
  // A Vis band and an extension under Extensions draw and save their rows the same way.
  const settingRow = (toggle: Toggle, head?: SettingHead) =>
    settingTree(
      toggle,
      (row) => (
        <SettingRow key={row.id} toggle={row} head={row === toggle ? head : undefined} busy={pending.has(row.id)} preview={pending.get(row.id)}
          error={rowErr?.id === row.id ? rowErr.message : null}
          onToggle={() => save(row, 'toggle')} onPick={(value) => save(row, 'value', value)} onRemove={() => save(row, 'inherit')} />
      ),
    );
  const rowList = (toggles: Toggle[]) =>
    toggles.length > 0 && (
      <div>
        {toggles.map((toggle) => settingRow(toggle))}
      </div>
    );
  const settingRows = (group: ToggleGroup) => rowList(group.toggles);
  const isReady = failure === null && groups !== null;
  const {
    needle, general, providers, modelRows, voice, skills, extensions, otherGroups, generalRows, experimentalRows,
    sounds, isNotificationsShown, isSpeechShown, isProvidersShown, isMcpShown,
    isGeneralShown, isEmpty, speechOptions, engineRows, isEnginesShown, isDecisionShown, isGenerationShown, decisionSearch,
  } = searchMachine(groups ?? [], search);
  // The sections mount only once this machine has answered with its catalog. On a phone the
  // sheet is as tall as its content, so a full stack of sections that a refusal then replaces
  // with one banner made the sheet jump to full height and back.
  const isNoMatch = isReady && isEmpty;
  const filtered = Boolean(needle && needle !== 'engines');
  const isPage = (id: MachineSection) => !only || only === id;

  return {
    gateway, speechPrefs, onSpeechChange, contextSessionId, isProvidersOpen, focusProviderId,
    search, client, settingMachine, groups, failure, err, load, projectExtensions, settingRow,
    rowList, settingRows, isReady, needle, general, providers, modelRows, voice, skills, extensions,
    otherGroups, generalRows, experimentalRows, sounds, isNotificationsShown, isSpeechShown,
    isProvidersShown, isMcpShown, isGeneralShown, speechOptions, engineRows, isEnginesShown,
    isDecisionShown, isGenerationShown, decisionSearch, isNoMatch, filtered, isPage,
  };
}

type MachineSectionsModel = ReturnType<typeof useMachineSections>;

function GeneralSection({ model }: { model: MachineSectionsModel }) {
  const {
    gateway, client, rowList, settingRows, general, voice, generalRows, experimentalRows, sounds,
    isNotificationsShown, isGeneralShown, isPage,
  } = model;
  return (
    <>
      {isGeneralShown && isPage('general') && (
      <SettingsSection title={general?.title ?? 'General'}>
        {rowList(generalRows)}
        {voice && settingRows(voice)}
        {isNotificationsShown && (
          <NotificationsPanel client={client} gateway={gateway}>
            {rowList(sounds)}
          </NotificationsPanel>
        )}
        {experimentalRows.length > 0 && (
          <SettingsPanel title="Experimental" isFoldable>
            {rowList(experimentalRows)}
          </SettingsPanel>
        )}
      </SettingsSection>
      )}
    </>
  );
}

function EngineSection({ model }: { model: MachineSectionsModel }) {
  const {
    speechPrefs, onSpeechChange, client, settingRow, rowList, isSpeechShown, speechOptions,
    engineRows, isEnginesShown, isDecisionShown, isGenerationShown, decisionSearch, filtered, isPage,
  } = model;
  return (
    <>
      {isEnginesShown && isPage('engines') && (
        <SettingsSection title="Engines">
          <div className="space-y-(--layout-md) pb-(--layout-sm)">
            {isSpeechShown && (
              <SettingsGroup title="Speech">
                <SpeechEnginesPanel client={client} prefs={speechPrefs} onChange={onSpeechChange} />
              </SettingsGroup>
            )}
            {(isGenerationShown || isDecisionShown) && (
              <SettingsGroup title="Models">
                {isGenerationShown && <GenerationModelsPanel key={`generation-${filtered}`} defaultOpen={filtered} client={client} />}
                {isDecisionShown && <DecisionModelsPanel key={`decision-${filtered}`} defaultOpen={filtered} client={client} search={decisionSearch} />}
              </SettingsGroup>
            )}
            {(speechOptions.length > 0 || engineRows.length > 0) && (
              <SettingsGroup title="Resources">
                {rowList(speechOptions.map((row) => ({
                  ...row, label: voiceLabel(row),
                })))}
                {engineRows.length > 0 && (
                  <IdleTimeout key={String(filtered)} defaultOpen={filtered}>
                    {engineRows.map((row) => (
                      <div key={row.id} data-engine-setting={row.id}>{settingRow(row)}</div>
                    ))}
                  </IdleTimeout>
                )}
              </SettingsGroup>
            )}
          </div>
        </SettingsSection>
      )}
    </>
  );
}

function ModelsSection({ model }: { model: MachineSectionsModel }) {
  const {
    gateway, contextSessionId, isProvidersOpen, focusProviderId, client, rowList, needle, providers,
    modelRows, isProvidersShown, isPage,
  } = model;
  return (
    <>
      {/* Only a route from the model picker opens the band; else the bands context decides. */}
      {isProvidersShown && isPage('models') && (
        <ModelsPanel
          showAccounts={!needle || 'models providers'.includes(needle)}
          defaultOpen={isProvidersOpen || undefined}
          client={client}
          machine={gateway.id ?? gateway.url}
          contextSessionId={contextSessionId}
          focusProviderId={focusProviderId}
          routing={modelRows.length > 0 && rowList(modelRows.map((row) => ({ ...row, label: routingLabel(row) })))}
          behavior={providers && rowList(providers.toggles.map((row) => ({
            ...row, label: behaviorLabels[row.id] ?? row.label,
          })))}
        />
      )}
    </>
  );
}

function MachineGroups({ model }: { model: MachineSectionsModel }) {
  const { groups, failure, load, settingRows, otherGroups, isPage } = model;
  return (
    <>
      {failure === 'incompatible' ? null : failure === 'unreachable' ? (
        <SettingsPanel title="Settings">
          <div className="flex flex-col items-center gap-(--layout-gap) px-(--layout-gutter) py-(--layout-lg) text-center">
            <Text as="p" variant="description">Machine unreachable</Text>
            <Button variant="meta-picker" onClick={() => void load()}>
              Retry
            </Button>
          </div>
        </SettingsPanel>
      ) : failure === 'unauthorized' ? (
        <SettingsPanel title="Settings">
          <div className="flex flex-col items-center gap-(--layout-gap) px-(--layout-gutter) py-(--layout-lg) text-center">
            <Text as="p" variant="description">Token missing or invalid.</Text>
            <Text as="p" variant="description" className="max-w-sm">
              Run <code className="text-accent-ink">vis-agent gateway pair</code> on this machine. Paste the new link.
            </Text>
            <Button variant="meta-picker" onClick={() => void load()}>
              Retry
            </Button>
          </div>
        </SettingsPanel>
      ) : groups === null ? (
        <SettingsLoading />
      ) : groups.length === 0 ? (
        <SettingsPanel title="Settings">
          <p className="px-(--layout-gutter) py-(--layout-xxl) text-center">
            <Text variant="description">No settings on this machine.</Text>
          </p>
        </SettingsPanel>
      ) : (
        // A band's meta says what the list itself CANNOT — `unauthorized`, `app
        // logs`, `this device`. A tally of the rows you are already looking at is
        // not that, and it said the same nothing over every group.
        otherGroups.filter((group) => isPage(`group:${group.id}`)).map((group) => (
            <SettingsPanel key={group.id} title={group.title}>
              {settingRows(group)}
            </SettingsPanel>
          ))
      )}
    </>
  );
}

function MachineIntegrations({ model }: { model: MachineSectionsModel }) {
  const {
    gateway, client, load, projectExtensions, settingRow, settingRows, isReady, needle, skills,
    extensions, isMcpShown, isPage,
  } = model;
  return (
    <>
      {isReady && (
        <>
          {isPage('skills') && <SkillSources groups={skills} rows={settingRows} searching={Boolean(needle)} />}
          {isMcpShown && isPage('mcp') && <McpServersPanel client={client} machine={gateway.id ?? gateway.url} />}
          {extensions.length > 0 && isPage('extensions') && (
            <ExtensionsPanel client={client} groups={extensions}
              projectExtensions={projectExtensions} hasActions={!needle} onRefresh={load} renderSetting={settingRow} />
          )}
        </>
      )}
    </>
  );
}

export function MachineSettings(props: MachineSettingsProps) {
  const model = useMachineSections(props);
  const { search, settingMachine, err, isReady, isNoMatch } = model;
  return (
    <SettingMachine.Provider value={settingMachine}>
    <div className="min-w-0 touch-pan-y overflow-x-hidden">
      {err && (
        <div className="px-(--layout-gutter) py-(--layout-section)">
          <Alert variant="destructive">{err}</Alert>
        </div>
      )}

      {isReady && (
        <>
          {isNoMatch && (
            <Text as="p" role="status" variant="description" className="px-(--layout-gutter) py-(--layout-lg) text-center [overflow-wrap:anywhere]">
              No settings match “{search.trim()}”.
            </Text>
          )}
          <GeneralSection model={model} />
          <EngineSection model={model} />
          <ModelsSection model={model} />
        </>
      )}

      <MachineGroups model={model} />

      <MachineIntegrations model={model} />
    </div>
    </SettingMachine.Provider>
  );
}

function writeSetting(client: GatewayClient, id: string, action: SettingAction, value?: SettingValue) {
  return action === 'value' ? client.setSetting(id, action, value) : client.setSetting(id, action);
}

function useMachineCatalog(client: GatewayClient, contextSessionId?: string, onGroups?: (groups: ToggleGroup[]) => void) {
  // Reopening the dialog paints the gateway's last known toggles immediately;
  // `load` below refreshes them (and `setSetting` patches the cache in place).
  const [groups, setGroups] = useState<ToggleGroup[] | null>(
    () => client.cachedSettings()?.groups ?? null,
  );
  const onGroupsRef = useRef(onGroups);
  useLayoutEffect(() => {
    onGroupsRef.current = onGroups;
  });
  const latestGroups = useRef(groups);
  const publishGroups = useCallback((next: ToggleGroup[] | null) => {
    latestGroups.current = next;
    setGroups(next);
    if (next) onGroupsRef.current?.(next);
  }, []);
  const [err, setErr] = useState<string | null>(null);
  // A refusal that a row shows at its own editor, such as a presets row.
  const [rowErr, setRowErr] = useState<{ id: string; message: string } | null>(null);
  // The project extensions of the open session; a machine reload report names them (#373).
  const [projectExtensions, setProjectExtensions] = useState<SettingsProjectExtensions | undefined>();
  const writes = useRef(new Map<string, boolean | string | undefined>());
  const [pending, setPending] = useState(() => new Map<string, boolean | string | undefined>());
  const catalogEpoch = useRef(0);
  const refreshAfterWrite = useRef(false);
  const [failure, setFailure] = useState<'unreachable' | 'unauthorized' | 'incompatible' | null>(
    null,
  );
  const load = useCallback(
    async (signal?: AbortSignal, background = false) => {
      const version = ++catalogEpoch.current;
      const stale = () => signal?.aborted || version !== catalogEpoch.current;
      // Status flags are assigned only after the request settles, and never once the
      // caller has been torn down — so mounting this loader writes no state
      // synchronously and none after unmount.
      try {
        const settings = await client.settings(undefined, undefined, contextSessionId);
        if (stale()) return;
        if (!background) setErr(null);
        setFailure(null);
        publishGroups(settingsGroups(settings));
        setProjectExtensions(settings.project_extensions);
      } catch (e) {
        if (stale()) return;
        if (background) {
          const reason = (e as Error).message;
          setErr((current) => current ?? reason);
          return;
        }
        // A token-gated gateway that's actually up answers /healthz (so the list
        // reads Online) but 401s on /v1/settings. Surface that as "unauthorized",
        // NOT "offline" — otherwise the dialog contradicts the reachable list.
        if (e instanceof GatewayError && e.status === 401) {
          setErr(null);
          setFailure('unauthorized');
          publishGroups(null);
          return;
        }
        setErr((e as Error).message);
        publishGroups(null);
        if (e instanceof GatewayError && e.status === INCOMPATIBLE_STATUS) {
          setFailure('incompatible');
          return;
        }
        setFailure('unreachable');
      }
    },
    [client, contextSessionId, publishGroups],
  );

  useAbortableLoad(load);
  useEffect(() => {
    const controller = new AbortController();
    // Another client can save a setting while this dialog is open.
    const offChanged = onSettingsChanged(client.base, () => {
      if (writes.current.size) refreshAfterWrite.current = true;
      else void load(controller.signal);
    });
    return () => { controller.abort(); offChanged(); };
  }, [client, load]);

  // Escape belongs to the dialog that frames these panels.

  function patch(updated: Toggle) {
    publishGroups(latestGroups.current?.map((group) => ({
      ...group,
      toggles: replaceSetting(group.toggles, updated),
    })) ?? null);
    // The gateway returns the effective row even when storage or a change hook fails.
    if (updated.change_error) setErr(updated.change_error);
  }

  async function save(toggle: Toggle, action: SettingAction, value?: SettingValue) {
    if (writes.current.has(toggle.id)) return false;
    writes.current.set(toggle.id, settingPreview(toggle, action, value));
    setPending(new Map(writes.current));
    setErr(null);
    setRowErr(null);
    return persist(toggle, action, value).finally(() => {
      writes.current.delete(toggle.id);
      setPending(new Map(writes.current));
      if (!writes.current.size && refreshAfterWrite.current) {
        refreshAfterWrite.current = false;
        void load(undefined, true);
      }
    });
  }

  async function persist(toggle: Toggle, action: SettingAction, value?: SettingValue) {
    try {
      const updated = await writeSetting(client, toggle.id, action, value);
      catalogEpoch.current += 1;
      patch(updated);
      // Feature flags can reveal or hide dependent settings.
      if (toggle.is_experimental) refreshAfterWrite.current = true;
      return !updated.change_error;
    } catch (e) {
      const message = settingWriteMessage((e as Error).message, toggle, value);
      if (toggle.editor === 'presets') setRowErr({ id: toggle.id, message });
      else setErr(message);
      return false;
    }
  }

  return { groups, pending, rowErr, save, failure, err, load, projectExtensions };
}

/**
 * A server that answers "connecting" may still be mid-handshake after a start or
 * sign-in. Poll until it settles, but give each server its own 30-second deadline:
 * a stalled peer must neither stay "connecting" forever nor postpone another
 * server's verdict. The gateway continues its own health retries.
 */
const MCP_SETTLE_POLL_MS = 1500;
const MCP_SETTLE_WINDOW_MS = 30_000;

/** The mask of a stored env or header value. The gateway never sends the value. */
const SAVED = '•••';

type McpServerWrite = { server: McpServerInput; keep: McpKeep };

/**
 * Read env or header rows. A header line is `Name: value` or `Name=value`; a name holds
 * neither sign, so the first one splits. An environment line is always `NAME=value`.
 * A stored row that keeps the mask goes to `keep`, and the gateway copies its value.
 * `replaced` is a name, in lowercase, that a new value replaces.
 */
function storedRows(text: string, separator: RegExp, stored: string[] = [], replaced: string | null) {
  const names = new Set(stored);
  const keep: string[] = [];
  const values: Record<string, string> = {};
  let invalid = false;
  for (const line of text.split('\n')) {
    const index = line.search(separator);
    const key = index < 0 ? '' : line.slice(0, index).trim();
    const value = line.slice(index + 1).trim();
    if (!line.trim()) continue;
    if (!key || (value === SAVED && !names.has(key))) {
      invalid = true;
      continue;
    }
    if (key.toLowerCase() === replaced) continue;
    if (value !== SAVED) values[key] = value;
    else if (names.has(key)) keep.push(key);
  }
  return { keep, values, invalid };
}

function withServer(rows: McpServer[] | null, server: McpServer) {
  return rows?.some((row) => row.name === server.name)
    ? rows.map((row) => row.name === server.name ? server : row)
    : [...(rows ?? []), server];
}

function maskedRows(names: string[] | undefined, separator: string) {
  return (names ?? []).map((key) => key + separator + SAVED).join('\n');
}

type McpServersPanelProps = {
  client: GatewayClient;
  target?: import('../../lib/types').SettingsTarget;
  /** The paired machine's id. A new client of the same machine keeps a sign-in. */
  machine?: string;
};

function useMcpServers({
  client,
  target,
  machine,
}: McpServersPanelProps) {
  const isScoped = Boolean(target && target.scope !== 'global');
  // The rows this machine gave last time are the first frame; `load` below
  // revalidates them underneath. Opening on `null` flashed an empty band and
  // then moved every panel under it down (see `cachedMcpServers`).
  const [servers, setServers] = useState<McpServer[] | null>(() => client.cachedMcpServers(target));
  const [showForm, setShowForm] = useState(false);
  const [transport, setTransport] = useState<McpTransport>('stdio');
  const [name, setName] = useState('');
  const [command, setCommand] = useState('');
  const [args, setArgs] = useState('');
  const [cwd, setCwd] = useState('');
  const [url, setUrl] = useState('');
  const [env, setEnv] = useState('');
  const [headers, setHeaders] = useState('');
  // Write-only: sent as `Authorization: Bearer …`, never read back.
  const [bearer, setBearer] = useState('');
  // Servers whose save-time probe met an OAuth challenge: they offer sign-in at
  // once, before any session has tried to connect them.
  const [challenged, setChallenged] = useState<Set<string>>(() => new Set());
  const [busy, setBusy] = useState<string | null>(null);
  const [enableIntent, setEnableIntent] = useState<{ name: string; enabled: boolean } | null>(null);
  const inventoryEpoch = useRef(0);
  const [inventoryError, setInventoryError] = useState<string | null>(null);
  const [actionError, setError] = useState<string | null>(null);
  const error = actionError ?? inventoryError;
  const { status, setStatus } = useSaveStatus();
  const [statusName, setStatusName] = useState<string | null>(null);
  const [auth, setAuth] = useState<{
    flow: McpAuthFlow;
    scope: GatewayClient | string;
    tab?: AuthTab;
  } | null>(null);
  // A sign-in belongs to a machine, not to one address (see useProviderAuth).
  const scope = machine ?? client;
  const authFlow = auth?.scope === scope ? auth.flow : null;
  const authEpoch = useRef(0);
  const stopAuth = useRef<AuthWatch | null>(null);
  // The server being edited, or null while adding. Editing keys the save by the
  // ORIGINAL name: `POST /v1/mcp/servers` replaces by name, so a renamed field
  // would fork a second server instead of updating this one.
  const [editing, setEditing] = useState<McpServer | null>(null);
  // The row a save just wrote. Closing the add form shortens the page, so a phone
  // was left below the list; the row scrolls into view, open, after the reload.
  const revealRequest = useRef<string | null>(null);
  const listRef = useRef<HTMLDivElement | null>(null);
  useEffect(() => {
    const revealed = revealRequest.current;
    if (!revealed || !servers?.some((server) => server.name === revealed)) return;
    listRef.current
      ?.querySelector(`[data-mcp-server="${CSS.escape(revealed)}"]`)
      ?.scrollIntoView({ block: 'center' });
    revealRequest.current = null;
  });
  // The one destructive question open at a time, asked in the row itself.
  const [confirming, setConfirming] = useState<{
    name: string;
    kind: 'remove' | 'signout';
  } | null>(null);

  // Escape unwinds the row's own question first, before the dialog hears it.
  useEffect(() => {
    if (confirming === null) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setConfirming(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [confirming]);

  const settlingSince = useRef(new Map<string, number>());
  const [timedOut, setTimedOut] = useState<Set<string>>(() => new Set());
  const load = useCallback(
    async (signal?: AbortSignal, isPoll = false) => {
      const version = ++inventoryEpoch.current;
      // A user action opens a fresh settle window; a poll only spends the open one.
      if (!isPoll) {
        setError(null);
        settlingSince.current.clear();
        setTimedOut(new Set());
      }
      try {
        const rows = await client.mcpServers(signal, target);
        if (signal) {
          if (signal.aborted) return;
        }
        if (version !== inventoryEpoch.current) return;
        setServers(rows);
        if (isPoll) {
          const pending = new Set(rows.filter((row) => mcpServerState(row).isSettling).map((row) => row.name));
          setTimedOut((previous) => {
            const remaining = new Set([...previous].filter((name) => pending.has(name)));
            return remaining.size === previous.size ? previous : remaining;
          });
        }
        setInventoryError(null);
      } catch (e) {
        if (signal) {
          if (signal.aborted) return;
        }
        if (version === inventoryEpoch.current) setInventoryError((e as Error).message);
      }
    },
    [client, target],
  );

  useAbortableLoad(load);

  useEffect(() => {
    const pending = servers?.filter((server) => mcpServerState(server).isSettling) ?? [];
    const names = new Set(pending.map((server) => server.name));
    for (const name of settlingSince.current.keys()) {
      if (!names.has(name)) settlingSince.current.delete(name);
    }
    const now = Date.now();
    for (const { name } of pending) {
      if (!settlingSince.current.has(name)) settlingSince.current.set(name, now);
    }
    const waiting = pending.filter(({ name }) => !timedOut.has(name));
    if (!waiting.length) return;
    const untilDeadline = Math.min(
      ...waiting.map(({ name }) => MCP_SETTLE_WINDOW_MS - (now - settlingSince.current.get(name)!)),
    );
    const deadlineTimer = window.setTimeout(() => {
      const expired = waiting
        .filter(({ name }) => Date.now() - settlingSince.current.get(name)! >= MCP_SETTLE_WINDOW_MS)
        .map(({ name }) => name);
      if (expired.length) setTimedOut((previous) => new Set([...previous, ...expired]));
    }, Math.max(0, untilDeadline));
    const pollTimer = window.setTimeout(() => void load(undefined, true), MCP_SETTLE_POLL_MS);
    return () => {
      window.clearTimeout(deadlineTimer);
      window.clearTimeout(pollTimer);
    };
  }, [servers, timedOut, load]);

  const iconPending = servers?.some((row) => row.favicon_pending);
  useEffect(() => {
    if (!iconPending) return;
    // The gateway coalesces fetches. Stop even if a stale snapshot still says pending.
    const timers = [1200, 4000, 8000].map((delay) => window.setTimeout(() => void load(undefined, true), delay));
    return () => timers.forEach((timer) => window.clearTimeout(timer));
  }, [iconPending, load]);

  const clientRef = useRef(client);
  const loadRef = useRef(load);
  useEffect(() => {
    clientRef.current = client;
    loadRef.current = load;
  }, [client, load]);

  useEffect(
    () => () => {
      authEpoch.current += 1;
    },
    [scope],
  );

  useEffect(() => {
    if (!auth || auth.scope !== scope) return;
    const { flow, tab } = auth;
    const verdictOf = (value: McpAuthFlow) => ({ status: value.status, message: value.error });
    const watcher = watchAuth(
      flow,
      {
        complete: (input) =>
          clientRef.current.mcpAuthComplete(flow.server, flow.flow_id, input).then(verdictOf),
        poll: () => clientRef.current.mcpAuthPoll(flow.server, flow.flow_id).then(verdictOf),
        cancel: () => clientRef.current.mcpAuthCancel(flow.server, flow.flow_id),
      },
      (verdict) => {
        authEpoch.current += 1;
        setAuth(null);
        setBusy(null);
        if (verdict.status === 'ok') {
          setChallenged((current) => {
            const next = new Set(current);
            next.delete(flow.server);
            return next;
          });
          void loadRef.current();
        }
        else setError(verdict.message ?? 'Authorization failed. Start sign-in again.');
      },
      undefined,
      tab,
    );
    stopAuth.current = watcher;
    return () => {
      watcher.stop();
      if (stopAuth.current === watcher) stopAuth.current = null;
    };
  }, [auth, scope]);

  const values = { name, command, args, cwd, env, url, bearer, headers };
  const writes = useFieldSaves(values);
  const [created, setCreated] = useState(false);

  function openForm(server: McpServer | null) {
    setStatusName(null);
    setStatus('idle');
    setError(null);
    setEditing(server);
    setTransport(server?.transport ?? 'stdio');
    setCreated(false);
    const initial = {
      name: server?.name ?? '', command: server?.command ?? '', args: (server?.args ?? []).join('\n'),
      cwd: server?.cwd ?? '', url: server?.url ?? '', bearer: '',
      env: maskedRows(server?.env_names, '='), headers: maskedRows(server?.header_names, ': '),
    };
    writes.begin(initial);
    setName(initial.name);
    setCommand(initial.command);
    setArgs(initial.args);
    setCwd(initial.cwd);
    setUrl(initial.url);
    setEnv(initial.env);
    setHeaders(initial.headers);
    setBearer('');
    setShowForm(true);
  }

  function closeForm() {
    writes.begin({});
    setError(null);
    setShowForm(false);
    setEditing(null);
    setName('');
    setCommand('');
    setArgs('');
    setCwd('');
    setUrl('');
    setEnv('');
    setHeaders('');
    setBearer('');
  }

  const spec = (): McpServerWrite | string => {
    const token = bearer.trim().replace(/^Bearer\s+/i, '');
    const headerSplit = storedRows(headers, /[:=]/, editing?.header_names, token ? 'authorization' : null);
    const headerMap: Record<string, string> = {
      ...headerSplit.values,
      ...(token ? { Authorization: `Bearer ${token}` } : {}),
    };
    const envSplit = storedRows(env, /=/, editing?.env_names, null);
    if (transport === 'stdio' && envSplit.invalid) return 'Write each environment variable as NAME=value.';
    if (transport !== 'stdio' && headerSplit.invalid) return 'Write each header as Name: value.';
    const envMap = envSplit.values;
    // Send the map when names are stored, so a deleted row removes its value.
    const hasEnv = Boolean(editing?.env_names?.length);
    const hasHeaders = Boolean(editing?.header_names?.length);
    // An edit must not silently re-enable a disabled server or drop its timeout:
    // the row carries the whole non-secret spec, so both are carried back.
    const kept = {
      ...(editing ? { enabled: servers?.find((row) => row.name === editing.name)?.enabled ?? editing.enabled } : {}),
      ...(editing?.timeout_ms ? { timeout_ms: editing.timeout_ms } : {}),
    };
    const server: McpServerInput = transport === 'stdio'
      ? {
          ...kept,
          transport,
          command: command.trim(),
          args: args
            .split('\n')
            .map((arg) => arg.trim())
            .filter(Boolean),
          ...(cwd.trim() ? { cwd: cwd.trim() } : {}),
          ...(Object.keys(envMap).length || hasEnv ? { env: envMap } : {}),
        }
      : {
          ...kept,
          transport,
          url: url.trim(),
          ...(Object.keys(headerMap).length || hasHeaders ? { headers: headerMap } : {}),
        };
    const keep = transport === 'stdio' ? { keep_env: envSplit.keep } : { keep_headers: headerSplit.keep };
    return { server, keep };
  };

  const saving = writes.summary === 'saving';
  const editorStatus = writes.summary;
  function failed(message: string) {
    setError(message);
    setStatus('error');
    return false;
  }

  function submitServer(leave: boolean, afterClose?: () => void) {
    const serverName = editing ? editing.name : name.trim();
    const missing = !serverName ? 'Server name is required.'
      : transport === 'stdio' ? !command.trim() && 'An executable is required.'
      : !url.trim() && 'An MCP endpoint is required.';
    if (!leave && missing) return;
    void writes.commit(async () => {
      if (missing) return failed(missing);
      if (!editing && !created && servers?.some((row) => row.name === serverName)) return failed('This server already exists.');
      return validateAndSave(serverName);
    }, leave ? () => {
      closeForm();
      if (afterClose) {
        afterClose();
        return;
      }
      if (writes.dirty || saving) {
        setStatusName(serverName);
        setStatus('saved');
        revealRequest.current = serverName;
      }
    } : undefined);
  }

  async function validateAndSave(serverName: string) {
    const write = spec();
    if (typeof write === 'string') return failed(write);
    const { server: candidate, keep } = write;
    // Only an edit that keeps stored values sends the keep lists.
    const kept: [string, McpServerInput, typeof target, McpKeep?] =
      keep.keep_env?.length || keep.keep_headers?.length
        ? [serverName, candidate, target, keep]
        : [serverName, candidate, target];
    setError(null);
    try {
      const probe = await client.testMcpServer(...kept);
      const saved = await client.saveMcpServer(...kept);
      if (!editing) setCreated(true);
      setServers((rows) => withServer(rows, saved));
      if (probe.needs_auth) setChallenged((current) => new Set(current).add(serverName));
      void load();
      return true;
    } catch (e) {
      return failed((e as Error).message);
    }
  }

  async function toggle(server: McpServer) {
    const enabled = !server.enabled;
    setBusy(server.name);
    setError(null);
    setStatusName(server.name);
    setStatus('saving');
    setEnableIntent({ name: server.name, enabled });
    try {
      const saved = await client.setMcpServerEnabled(server.name, enabled, target);
      setServers((current) => current?.map((row) => row.name === saved.name ? saved : row) ?? null);
      setStatus('saved');
      void load();
    } catch (e) {
      failed((e as Error).message);
    }
    setEnableIntent(null);
    setBusy(null);
  }

  // Kill / start are RUNTIME ops: they stop or revive the child process without
  // touching anybody's config, so they stay available for hand-written servers
  // too. A kill holds until Start — the gateway will not silently reconnect it.
  async function setRunning(server: McpServer, running: boolean) {
    setBusy(server.name);
    try {
      if (running) await client.startMcpServer(server.name);
      else await client.killMcpServer(server.name);
      await load();
    } catch (e) {
      setError((e as Error).message);
    }
    setBusy(null);
  }

  // Bind every flow to the paired client that initiated it, never the currently
  // selected machine after a switch. A late start is cancelled without opening a URL.
  // The gateway always issues a loopback callback: on a phone the native receiver
  // binds that port and opens the system browser itself. Elsewhere the browser only
  // honours an open made inside the tap, so the tab is claimed before the fetch that
  // produces the URL and navigated once it arrives.
  async function authorize(server: McpServer) {
    const epoch = ++authEpoch.current;
    stopAuth.current?.stop();
    setAuth(null);
    setBusy(server.name);
    setError(null);
    const tab = reserveAuthTab();
    await (async () => {
      try {
        const flow = await client.mcpAuthStart(server.name, target);
        if (authEpoch.current !== epoch) {
          if (tab) tab.close();
          await client.mcpAuthCancel(flow.server, flow.flow_id).catch(() => {});
          return;
        }
        setAuth({ flow, scope, tab });
      } catch (error) {
        tab?.close();
        if (authEpoch.current === epoch)
          setError(
            error instanceof GatewayOAuthError
              ? error.message
              : (gatewayErrorMessage(error) ??
                  'Cannot start sign-in. Check the gateway and MCP server settings, then try again.'),
          );
      }
    })().finally(() => {
      if (authEpoch.current === epoch) setBusy(null);
    });
  }

  function cancelAuth() {
    authEpoch.current += 1;
    stopAuth.current?.stop();
    setAuth(null);
    setBusy(null);
  }

  async function signOut(server: McpServer) {
    setBusy(server.name);
    try {
      await client.mcpAuthLogout(server.name, target);
      await load();
    } catch (e) {
      setError((e as Error).message);
    }
    setBusy(null);
  }

  async function remove(server: McpServer) {
    setBusy(server.name);
    try {
      await client.deleteMcpServer(server.name, target);
      await load();
    } catch (e) {
      setError((e as Error).message);
    }
    setBusy(null);
  }

  const actionHandlers = useRef({ authorize, cancelAuth, setRunning, submitServer });
  useLayoutEffect(() => {
    actionHandlers.current = { authorize, cancelAuth, setRunning, submitServer };
  });
  const [rowActions] = useState(() => ({
    leave: (afterClose?: () => void) => actionHandlers.current.submitServer(true, afterClose),
    authorize: (server: McpServer) => actionHandlers.current.authorize(server),
    cancelAuth: () => actionHandlers.current.cancelAuth(),
    setRunning: (server: McpServer, running: boolean) => actionHandlers.current.setRunning(server, running),
  }));

  function confirmAction(name: string, kind: 'remove' | 'signout') {
    const ask = () => setConfirming({ name, kind });
    if (editing?.name === name) rowActions.leave(ask);
    else ask();
  }

  // Opening the row must not expose a stored URL credential in the input.
  const keepEndpoint = url === editing?.url && /[?@#]/.test(url);
  const boundary = useEditorBoundary({
    enabled: showForm && !writes.closing,
    onCancel: () => { if (!saving) closeForm(); },
    onFieldLeave: () => submitServer(false),
    onLeave: () => submitServer(true),
  });
  useLayoutEffect(() => {
    if (showForm) listRef.current?.querySelector<HTMLElement>('[data-mcp-editor]')?.focus({ preventScroll: true });
  }, [showForm, editing]);

  return {
    isScoped, servers, showForm, transport, setTransport, name, setName, command, setCommand, args,
    setArgs, cwd, setCwd, url, setUrl, env, setEnv, headers, setHeaders, bearer, setBearer,
    challenged, busy, enableIntent, setError, error, status, statusName, authFlow, editing, listRef,
    confirming, setConfirming, timedOut, writes, created, openForm, saving, editorStatus,
    submitServer, toggle, signOut, remove, rowActions, confirmAction, keepEndpoint, boundary,
  };
}

type McpServersModel = ReturnType<typeof useMcpServers>;

function StdioFields({ model }: { model: McpServersModel }) {
  const { command, setCommand, args, setArgs, cwd, setCwd, env, setEnv, editing, writes } = model;
  return (
    <>
      <FormLabel label="Executable" status={writes.field('command')}>
        <Input multiline disabled={writes.closing}
          autoGrow
          spellCheck={false}
          value={command}
          onChange={(event) => setCommand(event.target.value.replace(/[\r\n]/g, ''))}
          placeholder="npx"
          autoCapitalize="none"
          autoCorrect="off"
        />
      </FormLabel>
      <FormLabel
        label="Arguments" status={writes.field('args')}
        hint="Enter one argument per line. Arguments go directly to the program without a shell."
      >
        <Input multiline disabled={writes.closing}
          value={args}
          onChange={(event) => setArgs(event.target.value)}
          placeholder="One per line"
          autoGrow
          spellCheck={false}
        />
      </FormLabel>
      <FormLabel label="Working directory" status={writes.field('cwd')} hint="Optional. Run the program from this directory.">
        <Input disabled={writes.closing}
          value={cwd}
          onChange={(event) => setCwd(event.target.value)}
          placeholder="~/project"
          autoCapitalize="none"
          autoCorrect="off"
        />
      </FormLabel>
      <FormLabel
        label="Environment variables" status={writes.field('env')}
        hint={
          editing?.env_names?.length
            ? `One NAME=value per line. ${SAVED} keeps the stored value. Delete a line to remove it.`
            : 'One NAME=value per line. Values are write-only after saving.'
        }
      >
        <Input multiline disabled={writes.closing}
          value={env}
          onChange={(event) => setEnv(event.target.value)}
          placeholder="API_TOKEN=…"
          autoGrow
          spellCheck={false}
        />
      </FormLabel>
    </>
  );
}

function HttpFields({ model }: { model: McpServersModel }) {
  const { url, setUrl, headers, setHeaders, bearer, setBearer, editing, writes, keepEndpoint } = model;
  return (
    <>
      <FormLabel label="Streamable HTTP endpoint" status={writes.field('url')}>
        <Input disabled={writes.closing}
          value={keepEndpoint ? '' : url}
          onChange={(event) => setUrl(event.target.value)}
          placeholder={keepEndpoint ? 'Saved endpoint · type to replace' : 'https://mcp.example.com/mcp'}
          inputMode="url"
          autoCapitalize="none"
          autoCorrect="off"
        />
      </FormLabel>
      <FormLabel
        label="Bearer token" status={writes.field('bearer')}
        hint={
          editing && hasStaticAuth(editing)
            ? 'A token is stored. Leave blank to keep it. Delete the Authorization line to remove it.'
            : 'Sent as Authorization: Bearer <token>. Leave blank for OAuth sign-in or a public server.'
        }
      >
        <Input disabled={writes.closing}
          inputClassName="spacing-default"
          type="password"
          value={bearer}
          onChange={(event) => setBearer(event.target.value)}
          placeholder={editing && hasStaticAuth(editing) ? '••••••••' : 'Paste a token'}
          autoComplete="off"
          autoCapitalize="none"
          autoCorrect="off"
          spellCheck={false}
        />
      </FormLabel>
      <FormLabel
        label="Other headers" status={writes.field('headers')}
        hint={
          editing?.header_names?.length
            ? `One Name: value per line. ${SAVED} keeps the stored value. Delete a line to remove it.`
            : 'One Name: value per line. Values are write-only after saving.'
        }
      >
        <Input multiline disabled={writes.closing}
          value={headers}
          onChange={(event) => setHeaders(event.target.value)}
          placeholder="X-Api-Key: …"
          autoGrow
          spellCheck={false}
        />
      </FormLabel>
    </>
  );
}

function McpServerEditor({ model }: { model: McpServersModel }) {
  const {
    transport, setTransport, name, setName, setError, editing, writes, created, saving, editorStatus,
  } = model;
  return (
    <div data-mcp-editor tabIndex={-1} aria-busy={saving} onChange={() => setError(null)}
      className={`min-w-0 space-y-(--layout-sm) px-(--layout-gutter) pb-(--layout-md) outline-none ${editing ? 'settings-expanded' : ''}`}
      role="group" aria-label={editing ? `Edit ${editing.name}` : 'New MCP server'}>
      {!editing && <div className="flex h-9 items-center gap-(--layout-gap)">
        <TransportIcon transport={transport} />
        <Text variant="label" className="min-w-0 truncate">New server</Text>
        <SaveIndicator status={editorStatus} label="New server" />
      </div>}
      {!editing && (
        <div className="grid grid-cols-2 gap-(--layout-xs)" role="group" aria-label="MCP transport">
          {(['stdio', 'streamable_http'] as const).map((kind) => (
            <ToggleControl
              key={kind}
              pressed={transport === kind}
              disabled={saving || created}
              onClick={() => { setError(null); setTransport(kind); }}
              className="w-full"
            >
              {kind === 'stdio' ? 'Local command' : 'Streamable HTTP'}
            </ToggleControl>
          ))}
        </div>
      )}
      {!editing && (
        <FormLabel label="Server name" status={writes.field('name')}>
          <Input disabled={saving || created}
            value={name}
            onChange={(event) => setName(event.target.value)}
            placeholder="filesystem"
            autoCapitalize="none"
            autoCorrect="off"
          />
        </FormLabel>
      )}
      {transport === 'stdio' ? (
        <StdioFields model={model} />
      ) : (
        <HttpFields model={model} />
      )}
    </div>
  );
}

function serverActions(server: McpServer, model: McpServersModel, idle: boolean, isSigningIn: boolean) {
  const { isScoped, challenged, rowActions, confirmAction } = model;
  // THE VERBS OF THIS SERVER, waiting under its own row's trailing edge,
  // the way a provider's and a machine's do. Kill and start are runtime
  // verbs, so a config-file server carries them too; only the edits that
  // would rewrite somebody's `vis.yml` are missing from it.
  const actions: SwipeAction[] = [];
  // A signed-out server's one missing verb is a real button on the row, not a
  // menu item: the status word only reports the state.
  const canSignIn = !!server.url && !hasStaticAuth(server);
  const needsSignIn =
    server.enabled && !server.is_killed && !isSigningIn && (needsOAuth(server) || (canSignIn && !server.is_authorized && challenged.has(server.name)));
  // A server that the gateway says needs no sign-in gets no sign-in verb.
  const offersAuth =
    isSigningIn || !!server.is_authorized || (server.needs_auth === undefined && !server.is_connected);
  if (canSignIn && !needsSignIn && offersAuth)
    actions.push(
      // While the browser holds the sign-in, the same slot takes it back.
      isSigningIn
        ? {
            key: 'auth',
            label: 'Cancel',
            name: `Cancel signing in to ${server.name}`,
            icon: <CircleSlashIcon className="size-4" />,
            onSelect: rowActions.cancelAuth,
          }
        : {
            key: 'auth',
            label: server.is_authorized ? 'Re-auth' : 'Sign in',
            name: server.is_authorized ? `Sign in to ${server.name} again` : `Sign in to ${server.name} with OAuth`,
            icon: <ArrowOutIcon className="size-4" />,
            onSelect: () => {
              if (idle) void rowActions.authorize(server);
            },
          },
    );
  if (server.url && server.is_authorized)
    actions.push({
      key: 'signout',
      label: 'Sign out',
      name: `Sign out of ${server.name}`,
      icon: <CircleSlashIcon className="size-4" />,
      onSelect: () => confirmAction(server.name, 'signout'),
    });
  if (!isScoped) actions.push({
    key: 'run',
    label: server.is_killed ? 'Start' : 'Kill',
    name: server.is_killed
      ? `Start ${server.name}`
      : `Kill ${server.name} until it is started again`,
    icon: server.is_killed ? (
      <PlayIcon className="size-4" />
    ) : (
      <StopIcon className="size-4" />
    ),
    onSelect: () => {
      if (idle) void rowActions.setRunning(server, server.is_killed);
    },
  });
  if (server.is_managed && (!isScoped || server.is_override)) {
    actions.push({
      key: 'remove',
      label: isScoped ? 'Use inherited' : 'Remove',
      name: isScoped ? `Use inherited definition for ${server.name}` : `Remove ${server.name} from this machine`,
      icon: <TrashIcon className="size-4" />,
      tone: 'danger',
      onSelect: () => confirmAction(server.name, 'remove'),
    });
  }
  return { actions, needsSignIn };
}

function McpServerIdentity({ server, model, expanded, idle }: {
  server: McpServer;
  model: McpServersModel;
  expanded: boolean;
  idle: boolean;
}) {
  const { status, statusName, editing, openForm, editorStatus, rowActions } = model;
  const summary = serverSummary(server);
  const identity = (
    <>
      <TransportIcon transport={server.transport} favicon={server.favicon} />
      <span className="flex min-w-0 items-center gap-(--layout-xs)">
        <Text variant="label" ink="inherit" className="truncate">{server.name}</Text>
        <SaveIndicator status={expanded && editorStatus !== 'idle' ? editorStatus : statusName === server.name ? status : 'idle'} label={server.name} />
        {server.is_managed && <ChevronIcon open={expanded} className="size-3.5 shrink-0" />}
      </span>
    </>
  );
  const row = 'flex min-w-0 flex-1 items-center gap-(--layout-gap) self-stretch text-left';
  return (
    <>
      {server.is_managed ? (
        <Button variant="plain" className={`${row} hover:text-accent-ink`} title={summary}
          aria-expanded={expanded} aria-label={`${expanded ? 'Collapse' : 'Edit'} ${server.name}`} disabled={!idle}
          onClick={() => editing ? rowActions.leave(expanded ? undefined : () => openForm(server)) : openForm(server)}>
          {identity}
        </Button>
      ) : <span className={row} title={summary}>{identity}</span>}
    </>
  );
}

function McpServerStatus({ server, model, state, idle, needsSignIn }: {
  server: McpServer;
  model: McpServersModel;
  state: ReturnType<typeof mcpServerState>;
  idle: boolean;
  needsSignIn: boolean;
}) {
  const { isScoped, rowActions } = model;
  const retry = state.canRetry && !isScoped && !needsSignIn;
  const StatusIcon = retry ? RefreshIcon : state.icon;
  const statusClass = 'flex shrink-0 items-center gap-(--layout-xs) self-stretch whitespace-nowrap type-settings-detail';
  return (
    <>
      {needsSignIn ? (
        <Button variant="plain" aria-label={`Sign in to ${server.name}`} disabled={!idle}
          className={`${statusClass} text-warn transition-colors hover:text-accent-ink focus-visible:underline`}
          onClick={() => void rowActions.authorize(server)}>
          <AccountKeyIcon className="size-3 shrink-0" />
          <span className="@max-[350px]:hidden">Sign in required</span>
          <span className="@min-[350px]:hidden">Sign in</span>
        </Button>
      ) : retry ? (
        <Button variant="plain" aria-label={`Reconnect ${server.name}`} title={`Reconnect ${server.name}`}
          className={`${statusClass} ${state.tone} hover:text-accent-ink focus-visible:underline`}
          disabled={!idle} onClick={() => void rowActions.setRunning(server, true)}>
          <StatusIcon className="size-3" />
          <span>{state.word}</span>
        </Button>
      ) : server.enabled && (
        <span className={`${statusClass} ${state.tone}`} title={state.label}>
          <StatusIcon className="size-3" />
          <span>{state.word}</span>
        </span>
      )}
    </>
  );
}

function McpServerConfirmation({ model, server, removal }: {
  model: McpServersModel;
  server: McpServer;
  removal: boolean;
}) {
  const { isScoped, setConfirming, signOut, remove, busy } = model;
  const name = server.name;
  const prompt = isScoped ? `Use inherited definition for ${name}?` : `Remove ${name}?`;
  const confirmLabel = isScoped ? 'Use inherited' : 'Yes, remove';
  const confirm = removal ? remove : signOut;
  return (
    <ItemConfirm
      question={removal ? prompt : `Sign out of ${name}?`}
      confirmLabel={removal ? confirmLabel : 'Yes, sign out'}
      isBusy={busy === name}
      onKeep={() => setConfirming(null)}
      onConfirm={() => {
        setConfirming(null);
        void confirm(server);
      }}
    />
  );
}

function McpServerEntry({ model, server }: { model: McpServersModel; server: McpServer }) {
  const {
    busy, enableIntent, authFlow, editing, confirming, timedOut, writes, toggle,
  } = model;
  const expanded = editing?.name === server.name;
  const isSigningIn = authFlow?.server === server.name;
  const idle = busy === null && !writes.closing;

  // The confirmation replaces the row at its own height.
  if (confirming?.name === server.name) {
    return <McpServerConfirmation model={model} server={server} removal={confirming.kind === 'remove'} />;
  }

  const { actions, needsSignIn } = serverActions(server, model, idle, isSigningIn);

  const state = mcpServerState(server, isSigningIn, timedOut.has(server.name));
  return (
    <div className="min-w-0" data-mcp-server={server.name}>
      <SwipeActions label={server.name} actions={actions} alignMenuWithHeader>
        <div className="@container flex min-w-0 items-center gap-(--layout-lg) px-(--layout-gutter)">
          <div
            role="group"
            aria-label={server.name}
            aria-description={needsSignIn ? 'Sign-in required' : state.label}
            className="flex min-h-(--layout-row) min-w-0 flex-1 items-center gap-(--layout-gap)"
          >
            <McpServerIdentity server={server} model={model} expanded={expanded} idle={idle} />
            <McpServerStatus server={server} model={model} state={state} idle={idle} needsSignIn={needsSignIn} />
          </div>
          <Switch
            label={`${server.name} MCP server`}
            checked={enableIntent?.name === server.name ? enableIntent.enabled : server.enabled}
            isBusy={busy === server.name}
            disabled={!server.is_managed || !idle}
            title={
              server.is_managed
                ? state.label
                : 'Listed from a hand-written config file; edit it there.'
            }
            aria-description={
              server.is_managed
                ? state.label
                : `${state.label}. Listed from a hand-written config file; edit it there.`
            }
            onCheckedChange={() => void toggle(server)}
          />
        </div>
      </SwipeActions>
      {expanded && <McpServerEditor model={model} />}
    </div>
  );
}

export function McpServersPanel(props: McpServersPanelProps) {
  const model = useMcpServers(props);
  const {
    isScoped, servers, showForm, busy, error, editing, listRef, writes, openForm, submitServer,
    boundary,
  } = model;
  return (
    <SettingsPanel
      title="MCP servers"
      headingLevel={isScoped ? 3 : 4}
    >
      <div ref={listRef}>
        {error && (
          <div className="px-(--layout-gutter) py-(--layout-md)">
            <Alert variant="destructive">{error}</Alert>
          </div>
        )}
        <div {...boundary} className="contents">
        {showForm && !editing && <McpServerEditor model={model} />}
        {(!showForm || editing) && servers?.map((server) => (
          <McpServerEntry key={server.name} model={model} server={server} />
        ))}
        {!showForm && servers === null && (
          <p className="py-(--layout-lg) text-center">
            <Text variant="description">Checking MCP servers…</Text>
          </p>
        )}
        {servers?.length === 0 && !showForm && (
          <p className="py-(--layout-lg) text-center">
            <Text variant="description">No MCP servers on this gateway.</Text>
          </p>
        )}
        {(!showForm || editing) && (
          <Button variant="plain" aria-label="Add an MCP server" disabled={busy !== null || writes.closing}
            className="mt-(--layout-xs) flex min-h-(--layout-row) w-full items-center gap-(--layout-gap) px-(--layout-gutter) text-left type-settings-detail text-dialog-hint hover:text-accent-ink"
            onClick={() => editing ? submitServer(true, () => openForm(null)) : openForm(null)}>
            <PlusIcon className="size-4 shrink-0" />
            Add server
          </Button>
        )}
        </div>
      </div>
    </SettingsPanel>
  );
}

/** The gateway's canonical `error.message`, which it writes to be shown; none for a transport failure. */
function gatewayErrorMessage(error: unknown): string | null {
  if (!(error instanceof GatewayError)) return null;
  const message = (error.body as { error?: { message?: unknown } } | undefined)?.error?.message;
  return typeof message === 'string' && message ? message : null;
}

/** Whether `server` sends its own `Authorization` header, so OAuth does not apply. */
function hasStaticAuth(server: McpServer): boolean {
  return (server.header_names ?? []).some((name) => name.toLowerCase() === 'authorization');
}

/**
 * Whether an HTTP server waits for an OAuth sign-in. The gateway says so after a
 * connect met the challenge; a gateway without `needs_auth` keeps the old guess.
 */
function needsOAuth(server: McpServer): boolean {
  if (!server.url || server.is_authorized || hasStaticAuth(server)) return false;
  return server.needs_auth ?? !server.is_connected;
}

/** Connection status is separate from the enable switch, which only reports configuration. */
function mcpServerState(
  server: McpServer,
  isSigningIn = false,
  timedOut = false,
): {
  tone: string;
  label: string;
  word: string;
  icon: typeof MinusIcon;
  canRetry?: boolean;
  isSettling?: boolean;
} {
  if (isSigningIn)
    return {
      tone: 'text-warn',
      label: 'Waiting for the browser to finish sign-in',
      icon: LoadingIcon, word: 'signing in',
      isSettling: true,
    };
  if (server.is_killed)
    return {
      tone: 'text-dialog-hint',
      label: 'Killed — start it to reconnect',
      icon: MinusIcon, word: 'Stopped',
    };
  if (!server.enabled) return { tone: 'text-dialog-hint', label: 'Disabled', icon: MinusIcon, word: 'Disabled' };
  if (server.is_connected) return { tone: 'text-ok', label: 'Connected', icon: McpIcon, word: 'Connected' };
  if (needsOAuth(server))
    return {
      tone: 'text-warn',
      label: 'Sign-in required',
      icon: AccountKeyIcon, word: 'Sign in required',
    };
  if (server.status === 'disconnected')
    return { tone: 'text-dialog-hint', label: 'Connects when a session uses it', icon: MinusIcon, word: 'Not connected' };
  if (server.status === 'unhealthy' || timedOut)
    return { tone: 'text-err', label: 'Unhealthy — could not connect', icon: AlertIcon, canRetry: true, word: 'Offline' };
  return {
    tone: 'text-warn',
    label: 'Connecting',
    icon: LoadingIcon, word: 'connecting',
    isSettling: true,
  };
}

function TransportIcon({ transport, favicon }: { transport: McpTransport; favicon?: string }) {
  if (transport !== 'stdio' && favicon?.startsWith('data:image/png;base64,')) {
    return <img alt="" className="size-4 shrink-0" src={favicon} />;
  }
  const size = 'size-4 shrink-0 text-dialog-hint';
  return transport === 'stdio' ? <AppIcon name="terminal" className={size} /> : <AddressIcon className={size} />;
}

function serverSummary(server: McpServer) {
  if (server.transport === 'stdio') return projectName(server.command) || 'Local command';
  // Never include credentials, URL paths or query strings in the list.
  try {
    return new URL(server.url ?? '').host || 'HTTP';
  } catch {
    return 'HTTP';
  }
}

/**
 * Provider accounts ON THIS GATEWAY: live auth status, the quota each account
 * has left, sign-in, and removal — the whole terminal-free equivalent of
 * `vis-agent auth login/logout/status`.
 *
 * Every credential lives on the daemon: this panel starts flows, polls them,
 * and asks for verdicts, but never holds a token, verifier, or device code.
 * The exchange itself is `useProviderAuth`, shared with the router dialog.
 */
function ModelsPanel({
  showAccounts,
  defaultOpen,
  client,
  machine,
  contextSessionId,
  focusProviderId,
  routing,
  behavior,
}: {
  showAccounts: boolean;
  defaultOpen?: boolean;
  client: GatewayClient;
  /** The paired machine's id. A new client of the same machine keeps a sign-in. */
  machine?: string;
  /** The open session: its project decides the providers that only projects register (#410). */
  contextSessionId?: string;
  focusProviderId?: string;
  routing: ReactNode;
  behavior: ReactNode;
}) {
  const auth = useProviderAuth(client, contextSessionId, machine);
  const { providers, err, note } = auth;
  const [isAdding, setIsAdding] = useState(false);
  // A message that names a provider is painted inside THAT provider's row by
  // `ProviderNotice`; only what has no row left to live in surfaces here.
  const fleetErr = unscopedMessage(err, providers);
  const fleetNote = unscopedMessage(note, providers);
  const accounts = (
    <div>
      {(fleetErr || fleetNote) && (
        <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-section)">
          {fleetErr && <Alert variant="destructive">{fleetErr.text}</Alert>}
          {fleetNote && <Alert variant="success">{fleetNote.text}</Alert>}
        </div>
      )}

      {providers === null && (
        <p className="py-(--layout-lg) text-center">
          <Text variant="description">Checking provider sign-in…</Text>
        </p>
      )}

      {providers?.length === 0 && (
        <p className="py-(--layout-lg) text-center">
          <Text variant="description">No providers configured on this machine.</Text>
        </p>
      )}

      <ProviderRows auth={auth} focusId={focusProviderId} />
      <AddProviderButton auth={auth} isOpen={isAdding} onToggle={() => setIsAdding(!isAdding)} />
      {isAdding && <AddProviderPicker auth={auth} onClose={() => setIsAdding(false)} />}
    </div>
  );

  return (
    <SettingsSection title={MODELS_TITLE} defaultOpen={defaultOpen}>
      <div className="space-y-(--layout-md) pb-(--layout-sm)">
        {showAccounts && <SettingsGroup title="Providers">{accounts}</SettingsGroup>}
        {routing && <SettingsGroup title="Routing">{routing}</SettingsGroup>}
        {behavior && <SettingsGroup title="Behavior">{behavior}</SettingsGroup>}
      </div>
    </SettingsSection>
  );
}

function IdleTimeout({ defaultOpen, children }: { defaultOpen: boolean; children: ReactNode }) {
  const [open, setOpen] = useState(defaultOpen);
  return (
    <>
      <SettingsDisclosure icon={<TimerIcon className="size-4" />} label="Idle timeout" value="Per engine"
        isOpen={open} onClick={() => setOpen(!open)} />
      {open && <SettingsItemList className="settings-expanded pl-(--layout-indent)">{children}</SettingsItemList>}
    </>
  );
}

function voiceLabel(row: Toggle) {
  return row.id === 'speech_model_memory' ? 'Voice memory limit' : 'Preload voice model';
}
