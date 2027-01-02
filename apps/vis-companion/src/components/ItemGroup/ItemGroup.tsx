import { Slot } from '@radix-ui/react-slot';
import type { ComponentPropsWithRef, KeyboardEvent } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Item } from '@/components/Item';
import { Switch } from '@/components/Switch';
import { IsGroupedItem } from '@/components/Item/item-context';
import { updateSelection } from '@/lib/ui/choice';
import { cn } from '@/lib/utils';

type FrameProps = ComponentPropsWithRef<'div'> & { asChild?: boolean };
type Option = { value: string; label: string; disabled?: boolean };
type Choices = {
  options: readonly Option[];
  position?: 'leading' | 'trailing';
  disabled?: boolean;
  children?: never;
} & (
  | { type: 'single'; control?: never; value: string | undefined; onValueChange: (value: string) => void }
  | { type: 'multiple'; control?: 'checkbox' | 'switch'; value: readonly string[]; onValueChange: (value: string[]) => void }
);

export type ItemGroupProps = (FrameProps & { type?: never }) | (ComponentPropsWithRef<'div'> & Choices);

function ItemGroupFrame({ asChild, className, ...props }: FrameProps) {
  const Component = asChild ? Slot : 'div';
  return (
    <IsGroupedItem.Provider value>
      <Component data-slot="item-group" {...props}
        className={cn('isolate flex min-w-0 flex-col text-dialog-foreground [&>*:not(:first-child)]:-mt-(--layout-pixel)', className)} />
    </IsGroupedItem.Provider>
  );
}

// Radio rows share a tab stop. An arrow both moves focus and chooses its destination.
function moveChoice(event: KeyboardEvent<HTMLDivElement>) {
  if (event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey) return;
  const step = event.key === 'ArrowRight' || event.key === 'ArrowDown' ? 1
    : event.key === 'ArrowLeft' || event.key === 'ArrowUp' ? -1 : 0;
  if (!step && event.key !== 'Home' && event.key !== 'End') return;
  const rows = [...event.currentTarget.querySelectorAll<HTMLButtonElement>(':scope > [role="radio"]:enabled')];
  const current = rows.findIndex(row => row === event.target);
  if (current < 0) return;
  event.preventDefault();
  event.stopPropagation();
  const next = step ? (current + step + rows.length) % rows.length : event.key === 'Home' ? 0 : rows.length - 1;
  rows[next].focus();
  rows[next].click();
}

/** Join custom rows, or supply options for one radio choice or multiple checkboxes or switches. */
export function ItemGroup(props: ItemGroupProps) {
  if (!props.type) return <ItemGroupFrame {...props} />;
  const { type, control, options, value, onValueChange, position = 'leading', disabled, onKeyDown, ...frame } = props;
  if (type === 'multiple') {
    const selected = new Set(value);
    return (
      <ItemGroupFrame {...frame} role="group" onKeyDown={onKeyDown}>
        {options.map(option => {
          const input = {
            disabled: disabled || option.disabled,
            checked: selected.has(option.value),
            onCheckedChange: (checked: boolean) => onValueChange(updateSelection(options, selected, option.value, checked)),
          };
          const mark = control === 'switch' ? <Switch {...input} label={option.label} /> : <Checkbox {...input} />;
          return (
            <Item key={option.value} {...{ [position]: mark }}>
              {control === 'switch'
                ? <span className="min-w-0 flex-1 whitespace-normal [overflow-wrap:anywhere]">{option.label}</span>
                : option.label}
            </Item>
          );
        })}
      </ItemGroupFrame>
    );
  }
  const tabStop = options.find(option => !option.disabled && option.value === value)
    ?? options.find(option => !option.disabled);
  return (
    <ItemGroupFrame {...frame} role="radiogroup" onKeyDown={event => {
      onKeyDown?.(event);
      moveChoice(event);
    }}>
      {options.map(option => {
        const checked = option.value === value;
        const mark = <span aria-hidden="true" className="w-(--choice-mark-size) shrink-0 self-start text-center">{checked ? '●' : '○'}</span>;
        return (
          <Item key={option.value} role="radio" aria-checked={checked} selected={checked}
            tabIndex={option === tabStop ? 0 : -1} disabled={disabled || option.disabled}
            onClick={() => { if (!checked) onValueChange(option.value); }} {...{ [position]: mark }}>
            <span className="min-w-0 flex-1 whitespace-normal [overflow-wrap:anywhere]">{option.label}</span>
          </Item>
        );
      })}
    </ItemGroupFrame>
  );
}
