import { useEffect, useRef } from 'react';

import { useCommands } from '../lib/commands';
import { keepKeyboard } from '../lib/keyboard';
import { ButtonBase } from '@/components/ui/button';
import type { ReactNode } from 'react';

type CycleControl = {
  label: string;
  value: string;
  busy: boolean;
  cycle: () => void | Promise<void>;
};

type ChoiceControl = {
  label: string;
  value: string;
  /** Every level the next turn can use, lightest first. */
  choices: readonly string[];
  busy: boolean;
  choose: (value: string) => void | Promise<void>;
};

type ToggleControl = {
  enabled: boolean;
  busy: boolean;
  toggle: () => void | Promise<void>;
};

export type ComposerResponseControlsModel = {
  model: {
    value: string;
    title: string;
    /** The provider's logo. */
    mark?: ReactNode;
    /** Open the picker on this button. */
    choose: (anchor: HTMLElement | null) => void;
    /** Each button this mounts. An open picker stands on the newest one. */
    follow?: (anchor: HTMLElement | null) => void;
  };
  /** A cycle for the simplified modes, or a list of the exact levels of the model. */
  reasoning?: ChoiceControl | CycleControl;
  verbosity?: CycleControl;
  thinking?: ToggleControl;
  speed?: CycleControl;
};

const ACRONYMS = new Set(['gpt', 'glm', 'ai', 'llm', 'oss', 'vl']);

/** A model id as people say it: claude-opus-5-5 -> Claude Opus 5.5, gpt-6.3-astra -> GPT-6.3 Astra. */
export function modelName(id: string): string {
  const words: string[] = [];
  for (const part of id.split(/[-_]/).filter(Boolean)) {
    const last = words.at(-1);
    if (/^\d{1,2}$/.test(part) && last && /^\d+(\.\d+)*$/.test(last)) words[words.length - 1] = `${last}.${part}`;
    else if (/^\d/.test(part) && last === 'GPT') words[words.length - 1] = `GPT-${part}`;
    else words.push(ACRONYMS.has(part.toLowerCase()) ? part.toUpperCase() : part[0]!.toUpperCase() + part.slice(1));
  }
  return words.join(' ');
}

/** The model of the next turn, in the composer's action row. Its picker holds the other knobs. */
export function ComposerResponseControls({
  controls,
}: {
  controls: ComposerResponseControlsModel;
}) {
  const modelButton = useRef<HTMLButtonElement>(null);
  const { model } = controls;
  // A remount makes a new button. The picker must not stay on the one that left.
  const follow = model.follow;
  useEffect(() => {
    follow?.(modelButton.current);
  }, [follow]);
  // The C-x m keys still step the knobs without opening the picker.
  const reasoning = controls.reasoning;
  useCommands({
    'pick-model': () => model.choose(modelButton.current),
    'pick-reasoning':
      reasoning &&
      !reasoning.busy &&
      ('cycle' in reasoning ? reasoning.cycle : () => model.choose(modelButton.current)),
    'cycle-verbosity': controls.verbosity && !controls.verbosity.busy && controls.verbosity.cycle,
    'toggle-thinking-summary': controls.thinking && !controls.thinking.busy && controls.thinking.toggle,
    'cycle-codex-speed': controls.speed && !controls.speed.busy && controls.speed.cycle,
  });
  // The logo names the provider, so the pill shows only the model. A thin rule parts
  // the name from the level; a phone keeps the logo and the name and drops the level.
  const name = modelName(model.value.slice(model.value.lastIndexOf('/') + 1));
  const level = reasoning && reasoning.value[0]!.toUpperCase() + reasoning.value.slice(1);
  return (
    <ButtonBase
      ref={modelButton}
      type="button"
      data-composer-controls
      onPointerDown={keepKeyboard}
      onMouseDown={keepKeyboard}
      onClick={(event) => model.choose(event.currentTarget)}
      aria-label="Change provider and model"
      title={model.title}
      className="app-focus-ring inline-flex h-8 min-w-0 shrink items-center justify-center gap-(--layout-compact) rounded-none bg-transparent px-(--layout-md) type-secondary max-sm:px-(--layout-compact) text-dialog-foreground transition-colors hover:bg-hover hover:text-white mouse:h-7"
    >
      {model.mark}
      <span className="truncate emphasis-label">{name}</span>
      {level && <>
        <span data-model-rule aria-hidden="true" className="h-3 w-px shrink-0 bg-edge max-sm:hidden" />
        <span className="shrink-0 text-dialog-hint max-sm:hidden">{level}</span>
      </>}
    </ButtonBase>
  );
}
