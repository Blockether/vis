import { useCallback, useEffect, useId, useState, type ReactNode } from 'react';

import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { BranchIcon, FastIcon, ReasoningIcon, ThinkingIcon, VerbosityIcon } from './icons';
import { useCommands } from '../lib/commands';
import { keepKeyboard } from '../lib/keyboard';
import { Menu, MENU_WIDTH, MenuItem, MenuNote } from './Menu';
import { MetaButton } from './ui';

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
  /** The git branch of the workspace; absent outside git. */
  branch?: BranchControl;
};

type BranchControl = {
  /** The checked-out branch; `null` on a detached HEAD. */
  value: string | null;
  /** The local branches, newest commit first. */
  choices: readonly string[];
  /** A turn runs or a switch is in flight; the gateway refuses a switch then. */
  busy: boolean;
  /** Reads the list again, so the menu shows branches made since the last read. */
  refresh: () => void | Promise<void>;
  choose: (branch: string) => void | Promise<void>;
};

function Divider({ className = '' }: { className?: string }) {
  return <span aria-hidden="true" className={`h-2.5 w-px shrink-0 bg-edge-strong mouse:h-2 ${className}`} />;
}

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
      <MetaButton
        isPicker
        density="compact"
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
      </MetaButton>
      {menu && (
        <Menu label={control.label} at={menu} onDismiss={close}>
          {control.choices.map((choice) => (
            <MenuItem
              key={choice}
              title={choice}
              badge={choice === control.value ? 'current' : undefined}
              onSelect={() => {
                close();
                if (choice !== control.value) void control.choose(choice);
              }}
            />
          ))}
        </Menu>
      )}
    </>
  );
}

/** The branch chip opens the local branches, and a tap on a row switches the workspace to it. */
function BranchChoice({ control }: { control: BranchControl }) {
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const close = useCallback(() => setMenu(null), []);
  // Escape closes the list before the screen reads it as "cancel the turn".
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
  const value = control.value ?? 'detached';

  return (
    <>
      <MetaButton
        isPicker
        density="compact"
        className="min-w-0 shrink"
        onMouseDown={keepKeyboard}
        onClick={(event) => {
          void control.refresh();
          setMenu(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH));
        }}
        disabled={control.busy}
        aria-busy={control.busy}
        aria-haspopup="dialog"
        aria-expanded={menu !== null}
        aria-label={`Branch — ${value}, choose a branch`}
        title={`Branch: ${value} — choose a branch`}
      >
        <BranchIcon className="size-3 shrink-0" />
        <span className="truncate">{value}</span>
      </MetaButton>
      {menu && (
        <Menu label="Branch" at={menu} onDismiss={close}>
          {control.choices.length === 0 && <MenuNote>No local branches.</MenuNote>}
          {control.choices.map((choice) => (
            <MenuItem
              key={choice}
              title={choice}
              badge={choice === control.value ? 'current' : undefined}
              onSelect={() => {
                close();
                if (choice !== control.value) void control.choose(choice);
              }}
            />
          ))}
        </Menu>
      )}
    </>
  );
}

/** The simplified modes have three levels, so a tap on the chip steps to the next one. */
function ReasoningCycle({ control }: { control: CycleControl }) {
  useCommands({ 'pick-reasoning': !control.busy && control.cycle });
  return (
    <MetaButton
      density="compact"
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
    </MetaButton>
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
    <div data-composer-controls className="flex w-full items-center gap-1 pt-1 mouse:gap-1.5 mouse:pt-0.5">
      <MetaButton
        isPicker
        density="compact"
        className="min-w-0 shrink"
        onClick={controls.model.choose}
        aria-label="Change provider and model"
        title={controls.model.title}
      >
        <span className="truncate">{controls.model.value}</span>
      </MetaButton>

      {controls.reasoning && (
        <>
          <Divider />
          {'cycle' in controls.reasoning ? (
            <ReasoningCycle control={controls.reasoning} />
          ) : (
            <ReasoningChoice control={controls.reasoning} />
          )}
        </>
      )}

      {controls.verbosity && (
        <>
          <Divider />
          <MetaButton
            density="compact"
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
          </MetaButton>
        </>
      )}

      {controls.thinking && (
        <>
          <Divider />
          <MetaButton
            density="compact"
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
          </MetaButton>
        </>
      )}

      {controls.speed && (
        <>
          <Divider />
          <MetaButton
            density="compact"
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
          </MetaButton>
        </>
      )}

      {(controls.branch || trailing) && (
        <div className="ml-auto flex min-w-0 shrink items-center gap-1 mouse:gap-1.5">
          {trailing && <div className="peer flex empty:hidden">{trailing}</div>}
          {trailing && controls.branch && <Divider className="peer-empty:hidden" />}
          {controls.branch && <BranchChoice control={controls.branch} />}
        </div>
      )}
    </div>
  );
}
