import { Item } from '@/components/Item/Item';
import { updateSelection } from '@/lib/ui/choice';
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
        <Item as="label" inset="sm" key={option.value} className={cn('flex min-h-(--height-lg) items-center gap-(--layout-gap) face-app type-ui hover:bg-hover', disabled && 'opacity-(--disabled-item-opacity)')} leading={
          <input
            id={index === 0 ? id : undefined}
            type={selected ? 'checkbox' : 'radio'}
            name={id}
            checked={selected?.has(option.value) ?? value === option.value}
            disabled={disabled}
            className="size-(--choice-mark-size) accent-accent"
            onChange={(event) => {
              if (!selected) return onChange(option.value);
              onChange(updateSelection(options, selected, option.value, event.target.checked));
            }}
          />
        }>
          {option.label}
        </Item>
      ))}
    </div>
  );
}
