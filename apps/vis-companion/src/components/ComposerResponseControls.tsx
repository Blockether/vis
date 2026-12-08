import { useCallback, useEffect, useId, useState, type ReactNode } from 'react';

import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { FastIcon, ReasoningIcon, ThinkingIcon, VerbosityIcon } from './icons';
import { useCommands } from '../lib/commands';
import { keepKeyboard } from '../lib/keyboard';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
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
    choose: () => void;
  };
  /** A cycle for the simplified modes, or a list of the exact levels of the model. */
  reasoning?: ChoiceControl | CycleControl;
  verbosity?: CycleControl;
  thinking?: ToggleControl;
  speed?: CycleControl;
};

/**
 * With simplified thinking modes off, the reasoning chip opens the list of levels,
 * and a tap on a row picks that level. A provider can offer six or more exact levels.
 */
function ReasoningChoice({ control }: { control: ChoiceControl }) {
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const close = useCallback(() => setMenu(null), []);
  // C-x m r opens the same list under the chip.
  const anchor = useId();
  useCommands({
    'pick-reasoning':
      !control.busy &&
      (() => {
        const chip = document.querySelector(`[data-command-anchor="${CSS.escape(anchor)}"]`);
        if (chip) setMenu(menuPosition(chip.getBoundingClientRect(), MENU_WIDTH));
      }),
  });
  // Escape belongs to the open list. The screen under it reads Escape as "cancel
  // the running turn", so the list catches the key first.
  useEffect(() => {
    if (!menu) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      close();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [menu, close]);

  return (
    <>
      <Button
        variant="meta-picker"
        size="sm"
        className="shrink-0"
        data-command-anchor={anchor}
        onMouseDown={keepKeyboard}
        onClick={(event) =>
          setMenu(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))
        }
        disabled={control.busy}
        aria-busy={control.busy}
        aria-haspopup="dialog"
        aria-expanded={menu !== null}
        aria-live="polite"
        aria-label={`${control.label} — ${control.value}, choose a level`}
        title={`${control.label}: ${control.value} — choose a level`}
      >
        <ReasoningIcon className="size-3" />
        <span
          key={control.value}
          className="inline-block animate-chip-swap motion-reduce:animate-none"
        >
          {control.value}
        </span>
      </Button>
      {menu && (
        <DropdownMenu open onOpenChange={close}><DropdownMenuContent label={control.label} at={menu}>
          {control.choices.map((choice) => (
            <DropdownMenuItem
              key={choice}
              title={choice}
              badge={choice === control.value ? 'current' : undefined}
              onSelect={() => {
                close();
                if (choice !== control.value) void control.choose(choice);
              }}
            />
          ))}
        </DropdownMenuContent></DropdownMenu>
      )}
    </>
  );
}

/** The simplified modes have three levels, so a tap on the chip steps to the next one. */
function ReasoningCycle({ control }: { control: CycleControl }) {
  useCommands({ 'pick-reasoning': !control.busy && control.cycle });
  return (
    <Button
      variant="meta"
      size="sm"
      className="shrink-0"
      onMouseDown={keepKeyboard}
      onClick={() => void control.cycle()}
      disabled={control.busy}
      aria-busy={control.busy}
      aria-live="polite"
      aria-label={`${control.label} — ${control.value}, tap for the next level`}
      title={`${control.label}: ${control.value} — tap to cycle`}
    >
      <ReasoningIcon className="size-3" />
      <span
        key={control.value}
        className="inline-block animate-chip-swap motion-reduce:animate-none"
      >
        {control.value}
      </span>
    </Button>
  );
}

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

/** Provider and response knobs that apply to the next submitted turn. */
export function ComposerResponseControls({
  controls,
  trailing,
}: {
  controls: ComposerResponseControlsModel;
  trailing?: ReactNode;
}) {
  // The C-x m keys run the same controls as the chips.
  useCommands({
    'pick-model': controls.model.choose,
    'cycle-verbosity': controls.verbosity && !controls.verbosity.busy && controls.verbosity.cycle,
    'toggle-thinking-summary': controls.thinking && !controls.thinking.busy && controls.thinking.toggle,
    'cycle-codex-speed': controls.speed && !controls.speed.busy && controls.speed.cycle,
  });
  return (
    <div data-composer-controls className="flex w-full items-center gap-2 pt-1 mouse:gap-3 mouse:pt-0.5">
      <Button
        variant="meta-picker"
        size="sm"
        className="min-w-0 shrink"
        onClick={controls.model.choose}
        aria-label="Change provider and model"
        title={controls.model.title}
      >
        <ModelName value={controls.model.value} />
      </Button>

      {controls.reasoning && (
        <>
          {'cycle' in controls.reasoning ? (
            <ReasoningCycle control={controls.reasoning} />
          ) : (
            <ReasoningChoice control={controls.reasoning} />
          )}
        </>
      )}

      {controls.verbosity && (
        <>
          <Button
            variant="meta"
            size="sm"
            className="shrink-0"
            onMouseDown={keepKeyboard}
            onClick={() => void controls.verbosity?.cycle()}
            disabled={controls.verbosity.busy}
            aria-busy={controls.verbosity.busy}
            aria-live="polite"
            aria-label={`${controls.verbosity.label} — ${controls.verbosity.value}, tap for the next level`}
            title={`${controls.verbosity.label}: ${controls.verbosity.value} — tap to cycle`}
          >
            <VerbosityIcon className="size-3" />
            {controls.verbosity.value}
          </Button>
        </>
      )}

      {controls.thinking && (
        <>
          <Button
            variant="meta"
            size="sm"
            className="shrink-0"
            onMouseDown={keepKeyboard}
            onClick={() => void controls.thinking?.toggle()}
            disabled={controls.thinking.busy}
            aria-busy={controls.thinking.busy}
            aria-pressed={controls.thinking.enabled}
            aria-label={`Thinking summary — ${controls.thinking.enabled ? 'on' : 'off'}`}
            title={`Thinking summary: ${controls.thinking.enabled ? 'on' : 'off'}`}
          >
            <ThinkingIcon className="size-3" />
            {controls.thinking.enabled ? 'summarized' : 'omitted'}
          </Button>
        </>
      )}

      {controls.speed && (
        <>
          <Button
            variant="meta"
            size="sm"
            className="shrink-0"
            onMouseDown={keepKeyboard}
            onClick={() => void controls.speed?.cycle()}
            disabled={controls.speed.busy}
            aria-busy={controls.speed.busy}
            aria-live="polite"
            aria-label={`${controls.speed.label} — ${controls.speed.value}`}
            title={`${controls.speed.label}: ${controls.speed.value} — tap to cycle`}
          >
            <FastIcon className="size-3" />
            {controls.speed.value}
          </Button>
        </>
      )}

      {trailing && <div className="ml-auto flex shrink-0 items-center empty:hidden">{trailing}</div>}
    </div>
  );
}
