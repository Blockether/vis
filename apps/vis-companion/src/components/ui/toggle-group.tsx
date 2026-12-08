import { useState, type HTMLAttributes, type ReactNode } from 'react';

/**
 * A short exclusive choice as one strip of joined cells. The amber fill marks the chosen
 * cell, so a cell needs no mark. The caller owns the value. On a narrow screen the cells
 * wrap and still share their frame lines.
 */
export function ChoiceSegments({
  options,
  value,
  onValueChange,
  disabled = false,
  ...props
}: Pick<HTMLAttributes<HTMLDivElement>, 'aria-label' | 'aria-labelledby' | 'aria-describedby'> & {
  options: readonly { value: string; label: string }[];
  value: string | undefined;
  onValueChange: (value: string) => void;
  disabled?: boolean;
}) {
  return (
    <div role="radiogroup" className="flex max-w-full flex-wrap pl-px pt-px" {...props}>
      {options.map((option) => {
        const isOn = option.value === value;
        return (
          <button
            key={option.value}
            type="button"
            role="radio"
            aria-checked={isOn}
            disabled={disabled}
            className={`relative -ml-px -mt-px flex min-h-11 min-w-16 items-center justify-center border px-3 font-mono text-ui transition-colors duration-150 focus-visible:z-[2] focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:opacity-45 motion-reduce:transition-none mouse:min-h-7 ${
              isOn
                ? 'z-[1] border-accent bg-accent text-accent-foreground'
                : 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover'
            }`}
            onClick={() => onValueChange(option.value)}
          >
            {option.label}
          </button>
        );
      })}
    </div>
  );
}

export function ToggleGroup({ options, value, isMultiple, disabled, onToggle, ...props }: {
  options: readonly { value: string; label: string; icon?: ReactNode }[];
  value: string | string[] | undefined;
  isMultiple?: boolean;
  disabled?: boolean;
  onToggle: (value: string) => void;
} & Pick<HTMLAttributes<HTMLDivElement>, 'id' | 'aria-label' | 'aria-labelledby' | 'aria-describedby' | 'aria-invalid' | 'aria-required'>) {
  const selected = (option: string) => Array.isArray(value) ? value.includes(option) : value === option;
  const [tabStop, setTabStop] = useState<string>();
  const selectedOption = options.find((option) => selected(option.value));
  const current = options.find((option) => option.value === tabStop) ?? selectedOption ?? options[0];
  return (
    <div
      {...props}
      role={isMultiple ? 'group' : 'radiogroup'}
      className="flex min-w-0 max-w-full flex-wrap pl-px [&>*]:max-w-full"
      onKeyDown={(event) => {
        if (disabled || !(event.target instanceof HTMLButtonElement)) return;
        const buttons = [...event.currentTarget.querySelectorAll('button')];
        const at = buttons.indexOf(event.target);
        const step = event.key === 'ArrowRight' || event.key === 'ArrowDown' ? 1 : event.key === 'ArrowLeft' || event.key === 'ArrowUp' ? -1 : 0;
        const next = step ? (at + step + buttons.length) % buttons.length : event.key === 'Home' ? 0 : event.key === 'End' ? buttons.length - 1 : -1;
        if (next < 0) return;
        event.preventDefault();
        event.stopPropagation();
        buttons[next]?.focus();
      }}
    >
      {options.map((option) => {
        const on = selected(option.value);
        return (
          <button
            key={option.value}
            type="button"
            role={isMultiple ? undefined : 'radio'}
            aria-checked={isMultiple ? undefined : on}
            aria-pressed={isMultiple ? on : undefined}
            aria-label={option.icon ? option.label : undefined}
            title={option.icon ? option.label : undefined}
            tabIndex={isMultiple || option === current ? undefined : -1}
            onFocus={isMultiple ? undefined : () => setTabStop(option.value)}
            disabled={disabled}
            onClick={() => onToggle(option.value)}
            className={`relative -ml-px inline-flex h-8 min-w-0 items-center justify-center border px-2.5 font-mono text-ui rounded-none focus-visible:z-[2] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:opacity-45 mouse:h-7 ${on ? 'z-[1] border-accent bg-accent text-accent-foreground' : 'border-field-edge bg-input text-white enabled:hover:text-accent-ink'}`}
          >
            {option.icon ?? <span className="truncate">{option.label}</span>}
          </button>
        );
      })}
    </div>
  );
}
