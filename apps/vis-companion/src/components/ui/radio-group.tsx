import { cn } from '@/lib/utils';

type Option = { value: string; label: string };

export function RadioGroup({ id, label, options, value, disabled, describedBy, onChange }: {
  id: string;
  label: string;
  options: readonly Option[];
  value: string | string[];
  disabled: boolean;
  describedBy?: string;
  onChange: (value: string | string[]) => void;
}) {
  const selected = Array.isArray(value) ? new Set(value) : undefined;
  return (
    <div data-slot="radio-group" role={selected ? 'group' : 'radiogroup'} aria-label={label} aria-describedby={describedBy} className="grid gap-(--layout-xs)">
      {options.map((option, index) => (
        <label key={option.value} className={cn('flex min-h-(--vis-radio-row-height) items-center gap-(--layout-gap) px-(--layout-sm) face-app type-control-detail hover:bg-hover', disabled && 'opacity-(--vis-disabled-item-opacity)')}>
          <input
            id={index === 0 ? id : undefined}
            type={selected ? 'checkbox' : 'radio'}
            name={id}
            checked={selected?.has(option.value) ?? value === option.value}
            disabled={disabled}
            className="size-(--vis-choice-mark-size) accent-accent"
            onChange={(event) => {
              if (!selected) return onChange(option.value);
              const next = new Set(selected);
              if (event.target.checked) next.add(option.value);
              else next.delete(option.value);
              onChange(options.map((row) => row.value).filter((key) => next.has(key)));
            }}
          />
          {option.label}
        </label>
      ))}
    </div>
  );
}
