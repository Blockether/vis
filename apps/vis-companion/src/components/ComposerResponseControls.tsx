import { useRef } from 'react';

import { useCommands } from '../lib/commands';
import { keepKeyboard } from '../lib/keyboard';
import { Button } from '@/components/ui/button';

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
    /** Open the picker on this button. */
    choose: (anchor: HTMLElement | null) => void;
  };
  /** A cycle for the simplified modes, or a list of the exact levels of the model. */
  reasoning?: ChoiceControl | CycleControl;
  verbosity?: CycleControl;
  thinking?: ToggleControl;
  speed?: CycleControl;
};

/** A phone shows only the model, so the chips beside it keep their room. */
function ModelName({ value }: { value: string }) {
  const cut = value.lastIndexOf('/') + 1;
  return (
    <span className="truncate">
      {cut > 0 && <span className="hidden sm:inline">{value.slice(0, cut)}</span>}
      {value.slice(cut)}
    </span>
  );
}

/** The model of the next turn. Its picker holds the other knobs. */
export function ComposerResponseControls({
  controls,
}: {
  controls: ComposerResponseControlsModel;
}) {
  const modelButton = useRef<HTMLButtonElement>(null);
  // Only the model shows here. Its picker holds reasoning, verbosity, thinking and
  // speed; the C-x m keys still step them without opening it.
  const reasoning = controls.reasoning;
  useCommands({
    'pick-model': () => controls.model.choose(modelButton.current),
    'pick-reasoning':
      reasoning &&
      !reasoning.busy &&
      ('cycle' in reasoning ? reasoning.cycle : () => controls.model.choose(modelButton.current)),
    'cycle-verbosity': controls.verbosity && !controls.verbosity.busy && controls.verbosity.cycle,
    'toggle-thinking-summary': controls.thinking && !controls.thinking.busy && controls.thinking.toggle,
    'cycle-codex-speed': controls.speed && !controls.speed.busy && controls.speed.cycle,
  });
  return (
    <div
      data-composer-controls
      className="flex w-full items-center gap-2 pt-1 mouse:gap-3 mouse:pt-0.5"
      onPointerDown={keepKeyboard}
      onMouseDown={keepKeyboard}
    >
      <Button
        variant="meta-picker"
        size="sm"
        className="min-w-0 shrink"
        ref={modelButton}
        onClick={(event) => controls.model.choose(event.currentTarget)}
        aria-label="Change provider and model"
        title={controls.model.title}
      >
        <ModelName value={controls.model.value} />
      </Button>

    </div>
  );
}
