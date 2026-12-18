import { useRef } from 'react';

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
  };
  /** A cycle for the simplified modes, or a list of the exact levels of the model. */
  reasoning?: ChoiceControl | CycleControl;
  verbosity?: CycleControl;
  thinking?: ToggleControl;
  speed?: CycleControl;
};

/** The model of the next turn, in the composer's action row. Its picker holds the other knobs. */
export function ComposerResponseControls({
  controls,
}: {
  controls: ComposerResponseControlsModel;
}) {
  const modelButton = useRef<HTMLButtonElement>(null);
  const { model } = controls;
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
  // The logo names the provider, so the chip shows only the model. No right padding:
  // the words end on the right edge of the send button above.
  const name = model.value.slice(model.value.lastIndexOf('/') + 1);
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
      className="app-focus-ring inline-flex h-8 min-w-0 shrink items-center gap-1.5 pr-0 pl-1.5 text-ui text-dialog-foreground transition-colors hover:text-white mouse:h-7"
    >
      {model.mark}
      <span className="truncate">{name}</span>
      {reasoning && <span className="shrink-0 italic text-dialog-hint">({reasoning.value})</span>}
    </ButtonBase>
  );
}
