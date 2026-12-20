import { useFieldSaves } from '@/components/ui/use-field-saves';
import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import { useEditorBoundary } from '@/components/ui/use-editor-boundary';
import { FormLabel } from '@/components/ui/form-label';
import { SettingInfo } from '@/components/ui/setting-info';
import { useContext, useState } from 'react';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { ItemConfirm } from '@/components/ui/item';
import { Select } from '@/components/ui/select';
import { Text } from '@/components/ui/text';
import { PencilIcon, PlayIcon, PlusIcon, TrashIcon } from '../../components/icons';
import { homeifyPath } from '../../lib/path';
import type { CustomPreset, PresetsOptions, PresetsValue, SettingValue, Toggle } from '../../lib/types';
import { SettingMachine, SettingTag } from './SettingField';

/** The value of a presets row, with a missing or broken part read as empty. */
export function presetsValue(value: SettingValue | undefined, options: PresetsOptions): PresetsValue {
  const object = value && typeof value === 'object' && !Array.isArray(value) ? value : {};
  const custom = (Array.isArray(object.custom) ? object.custom : []).flatMap((entry) => {
    if (!entry || typeof entry !== 'object' || Array.isArray(entry) || typeof entry.name !== 'string') return [];
    const raw = entry.slots && typeof entry.slots === 'object' && !Array.isArray(entry.slots) ? entry.slots : {};
    const slots = Object.fromEntries(
      Object.entries(raw).flatMap(([slot, text]) => (typeof text === 'string' ? [[slot, text]] : [])),
    );
    return [{ name: entry.name, slots }];
  });
  const active = typeof object.active === 'string' && object.active ? object.active : (options.builtin[0]?.id ?? '');
  return { active, custom };
}

/** The slot values that a new preset starts with: a built-in preset gives its own id to each slot. */
export function presetSlots(value: PresetsValue, options: PresetsOptions): Record<string, string> {
  const custom = value.custom.find((preset) => preset.name === value.active);
  return Object.fromEntries(
    options.slots.map((slot) => [slot.id, custom ? (custom.slots[slot.id] ?? '') : value.active]),
  );
}

/** A name that no other preset has, without regard to case. */
function freeName(value: PresetsValue, options: PresetsOptions): string {
  const taken = new Set([
    ...options.builtin.flatMap((preset) => [preset.id.toLowerCase(), preset.label.toLowerCase()]),
    ...value.custom.map((preset) => preset.name.toLowerCase()),
  ]);
  for (let index = 1; ; index += 1) {
    const name = index === 1 ? 'My preset' : `My preset ${index}`;
    if (!taken.has(name.toLowerCase())) return name;
  }
}

/** Why a preset name cannot be saved, or null. The gateway checks the same rules. */
function nameProblem(name: string, value: PresetsValue, options: PresetsOptions, editing?: string): string | null {
  const wanted = name.trim().toLowerCase();
  if (!wanted) return 'Enter a name.';
  if (options.builtin.some((preset) => preset.id.toLowerCase() === wanted || preset.label.toLowerCase() === wanted))
    return 'A built-in preset has this name.';
  if (value.custom.some((preset) => preset.name !== editing && preset.name.toLowerCase() === wanted))
    return 'Another preset has this name.';
  return null;
}

type Draft = { initial: PresetsValue; editing?: string; name: string; slots: Record<string, string> };

/**
 * A setting whose value is a set of named presets, each with one value for every slot.
 * Built-in presets come first and cannot change; the person adds, edits and deletes
 * their own. Each change writes the whole value at once. The slots and the built-in
 * presets come from `editor_options`, so the editor knows no setting of its own.
 */
type PresetsFieldProps = {
  toggle: Toggle;
  busy: boolean;
  /** Locked: the presets show, but cannot change. */
  disabled?: boolean;
  /** The gateway's refusal of the last write. */
  error?: string | null;
  status?: SaveStatus;
  onSave: (value: SettingValue) => Promise<boolean>;
};

function usePresetEditor({
  toggle,
  busy,
  disabled = false,
  error,
  status,
  onSave,
}: PresetsFieldProps) {
  const options: PresetsOptions = toggle.editor_options ?? { slots: [], builtin: [] };
  const [optimistic, setOptimistic] = useState<PresetsValue | null>(null);
  const value = optimistic ?? presetsValue(toggle.value, options);
  const machine = useContext(SettingMachine);
  const [draft, setDraft] = useState<Draft | null>(null);
  const [isDeleteAsked, setDeleteAsked] = useState(false);
  const [preview, setPreview] = useState<{ key: string; note?: string } | null>(null);
  const locked = disabled || busy || optimistic !== null;
  const builtin = options.builtin.find((preset) => preset.id === value.active);
  const custom = value.custom.find((preset) => preset.name === value.active);
  const isFull = options.max_custom !== undefined && value.custom.length >= options.max_custom;
  const canPreview = options.is_previewable === true && machine !== null;
  const exampleId = options.builtin[0]?.id;

  async function save(next: PresetsValue) {
    setOptimistic(next);
    return onSave(next as unknown as SettingValue).finally(() => setOptimistic(null));
  }

  /** What one slot value plays, in words. */
  const slotText = (text: string) => {
    if (!text) return 'No sound';
    const preset = options.builtin.find((one) => one.id === text);
    return preset ? `${preset.label} (built in)` : homeifyPath(text);
  };

  async function play(key: string, slot: string, text: string) {
    if (!machine) return;
    setPreview({ key });
    // Only the answer for the preview that is current may change it: a late answer
    // for an earlier click must not clear or mark the newer one.
    const settle = (next: { key: string; note?: string } | null) =>
      setPreview((now) => (now?.key === key ? next : now));
    try {
      const result = await machine.client.previewSetting(toggle.id, slot, text);
      if (result.is_played) settle(null);
      else settle({ key, note: 'The gateway did not play this sound.' });
    } catch (e) {
      settle({ key, note: (e as Error).message });
    }
  }

  const previewButton = (key: string, slot: string, label: string, text: string) =>
    canPreview && text && (
      <Button
        size="icon"
        variant="outline"
        type="button"
        aria-label={`Preview ${label}`}
        disabled={disabled || preview?.key === key && preview.note === undefined}
        aria-busy={preview?.key === key && preview.note === undefined}
        onClick={() => void play(key, slot, text)}
      >
        <PlayIcon />
      </Button>
    );

  const problem = draft ? nameProblem(draft.name, draft.initial, options, draft.editing) : null;
  const fields = useFieldSaves(draft ? { ...draft.slots, $name: draft.name } : {});
  const feedback = draft ? fields.summary : status;

  function begin(editing?: string) {
    const name = editing ?? freeName(value, options);
    const slots = presetSlots(value, options);
    fields.begin({ ...slots, $name: name });
    setDraft({ initial: value, editing, name, slots });
  }

  function submit(leave = true) {
    if (!draft || problem) return;
    const { initial, editing } = draft;
    const name = draft.name.trim();
    const preset: CustomPreset = { name, slots: draft.slots };
    const customs = editing === undefined
      ? [...initial.custom, preset]
      : initial.custom.map((one) => (one.name === editing ? preset : one));
    const active = editing === undefined || initial.active === editing ? name : initial.active;
    void fields.commit(() => save({ active, custom: customs }), leave ? () => setDraft(null) : undefined);
  }

  async function remove(name: string) {
    const active = value.active === name ? (options.builtin[0]?.id ?? '') : value.active;
    if (await save({ active, custom: value.custom.filter((one) => one.name !== name) })) setDeleteAsked(false);
  }

  const boundary = useEditorBoundary({
    enabled: draft !== null && !fields.closing,
    onFieldLeave: () => submit(false),
    onLeave: () => void submit(),
    onCancel: () => setDraft(null),
  });
  const choices = [
    ...options.builtin.map((preset) => ({ value: preset.id, label: `${preset.label} (built in)` })),
    ...value.custom.map((preset) => ({ value: preset.name, label: preset.name })),
  ];
  // A value that names no preset still shows, so the person sees what is saved.
  if (!choices.some((choice) => choice.value === value.active))
    choices.push({ value: value.active, label: `${value.active} (missing)` });

  return {
    toggle, busy, disabled, error, options, value, draft, setDraft, isDeleteAsked, setDeleteAsked,
    preview, locked, builtin, custom, isFull, canPreview, exampleId, save, slotText, previewButton,
    problem, fields, feedback, begin, submit, remove, boundary, choices,
  };
}

type PresetEditorModel = ReturnType<typeof usePresetEditor>;

function PresetPicker({ model }: { model: PresetEditorModel }) {
  const {
    toggle, busy, value, draft, isDeleteAsked, setDeleteAsked, locked, custom, isFull, save, begin,
    choices,
  } = model;
  return (
    <div className="flex min-w-0 items-center gap-(--layout-gap) mouse:gap-(--layout-xs)">
      <Select
        className="min-w-0 flex-1"
        aria-label={toggle.label}
        aria-busy={busy}
        disabled={locked || draft !== null}
        options={choices}
        value={value.active}
        onValueChange={(active) => {
          if (active !== value.active) void save({ ...value, active });
        }}
      />
      <div role="group" aria-label={`Actions for ${toggle.label}`} className="flex items-center gap-(--layout-gap) mouse:gap-(--layout-xs)">
        <Button
          size="icon"
          type="button"
          variant="ghost"
          aria-label="New preset"
          title="New preset"
          disabled={locked || isFull || draft !== null || isDeleteAsked}
          onClick={() => begin()}
        >
          <PlusIcon className="size-4" />
        </Button>
        {custom && (
          <>
            <Button
              size="icon"
              variant="outline"
              type="button"
              aria-label={`Edit ${custom.name}`}
              title="Edit"
              disabled={locked || draft !== null || isDeleteAsked}
              onClick={() => begin(custom.name)}
            >
              <PencilIcon />
            </Button>
            <Button
              size="icon"
              type="button"
              variant="remove"
              aria-label={`Delete ${custom.name}`}
              title="Delete"
              disabled={locked || draft !== null || isDeleteAsked}
              onClick={() => setDeleteAsked(true)}
            >
              <TrashIcon className="size-3.5" />
            </Button>
          </>
        )}
      </div>
    </div>
  );
}

function PresetSlots({ model }: { model: PresetEditorModel }) {
  const { options, value, draft, preview, builtin, custom, canPreview, slotText, previewButton } = model;
  return (
    <>
      {draft === null && (
        // One grid for all rows, so the slot names make one column and the values another.
        <ul
          aria-label={`Sounds of ${builtin?.label ?? value.active}`}
          className={`grid min-w-0 gap-x-(--layout-lg) ${canPreview ? 'grid-cols-[auto_minmax(0,1fr)_auto]' : 'grid-cols-[auto_minmax(0,1fr)]'}`}
        >
          {options.slots.map((slot) => {
            const text = builtin ? builtin.id : (custom?.slots[slot.id] ?? '');
            const key = `active:${slot.id}`;
            return (
              <li key={slot.id} className="col-span-full grid min-h-8 grid-cols-subgrid items-center mouse:min-h-7">
                <Text variant="description">{slot.label}</Text>
                <Text variant="option" className="min-w-0 break-words">{slotText(text)}</Text>
                {previewButton(key, slot.id, slot.label, text)}
                {preview?.key === key && preview.note && (
                  <Text as="p" variant="description" className="col-span-full text-err" role="alert">{preview.note}</Text>
                )}
              </li>
            );
          })}
        </ul>
      )}
    </>
  );
}

function PresetForm({ model }: { model: PresetEditorModel }) {
  const {
    disabled, options, draft, setDraft, preview, exampleId, previewButton, problem, fields, submit,
    boundary,
  } = model;
  return (
    <>
      {draft && (
        <form
          {...boundary}
          aria-label={draft.editing === undefined ? 'New preset' : `Edit ${draft.editing}`}
          className="flex min-w-0 flex-col gap-(--layout-md) pt-(--layout-md)"
          onSubmit={(event) => {
            event.preventDefault();
            void submit();
          }}
        >
          <FormLabel label="Name" status={fields.field('$name')}>
            <Input
              autoFocus
              value={draft.name}
              maxLength={60}
              disabled={disabled || fields.closing}
              onChange={(event) => setDraft({ ...draft, name: event.target.value })}
            />
          </FormLabel>
          {problem && (
            <Text as="p" variant="description" className="-mt-(--layout-sm) text-err" role="alert">{problem}</Text>
          )}
          <div className="flex items-center">
            <Text variant="label">Sounds</Text>
            <SettingInfo label="Sounds" hint={`Leave a sound empty for silence. Enter a built-in preset id${exampleId ? `, such as ${exampleId},` : ''} or the path of a sound file on the gateway machine.`} />
          </div>
          {options.slots.map((slot) => {
            const key = `draft:${slot.id}`;
            const text = draft.slots[slot.id] ?? '';
            return (
              <div key={slot.id} className="flex min-w-0 flex-col gap-(--layout-xs)">
                <FormLabel label={slot.label} status={fields.field(slot.id)} hint={slot.description}>
                  <Input
                    value={text}
                    disabled={disabled || fields.closing}
                    action={previewButton(key, slot.id, slot.label, text) || undefined}
                    onChange={(event) => setDraft({ ...draft, slots: { ...draft.slots, [slot.id]: event.target.value } })}
                  />
                </FormLabel>
                {preview?.key === key && preview.note && (
                  <Text as="p" variant="description" className="text-err" role="alert">{preview.note}</Text>
                )}
              </div>
            );
          })}
        </form>
      )}
    </>
  );
}

export function PresetsField(props: PresetsFieldProps) {
  const model = usePresetEditor(props);
  const { toggle, busy, error, isDeleteAsked, setDeleteAsked, custom, feedback, remove } = model;
  return (
    <div className="flex min-w-0 flex-col gap-(--layout-md) px-(--layout-gutter) py-(--layout-sm)">
      <div className="flex min-w-0 items-center">
        <Text as="p" variant="label" className="break-words">{toggle.label}<SettingTag /></Text>
        <SaveIndicator label={toggle.label} status={feedback} />
        <SettingInfo label={toggle.label} hint={toggle.description} />
      </div>
      {/* The picker has its own line, so a longer preset name or the verbs of an own preset do not move the text. */}
      <PresetPicker model={model} />
      <PresetSlots model={model} />
      {isDeleteAsked && custom && (
        <ItemConfirm
          question={`Delete ${custom.name}?`}
          keepLabel="Keep"
          confirmLabel={busy ? 'Deleting…' : 'Delete'}
          isBusy={busy}
          onKeep={() => setDeleteAsked(false)}
          onConfirm={() => void remove(custom.name)}
        />
      )}
      <PresetForm model={model} />
      {error && (
        <p className="text-err" role="alert">
          <Text variant="description" ink="inherit">{error}</Text>
        </p>
      )}
    </div>
  );
}
