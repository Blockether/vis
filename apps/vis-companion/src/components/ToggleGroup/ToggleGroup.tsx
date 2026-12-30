import { Slot } from '@radix-ui/react-slot';
import {
  Children,
  forwardRef,
  isValidElement,
  useContext,
  useState,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from '@/components/Button/Button';
import { toggleVariants } from '@/components/Toggle/toggle-variants';
import { ToggleGroupContext, type ToggleGroupVariant } from './toggle-group-context';
import { toggleGroupItemVariants, toggleGroupVariants } from './toggle-group-variants';

type ToggleGroupProps = HTMLAttributes<HTMLDivElement> & {
  asChild?: boolean;
  variant?: ToggleGroupVariant;
  disabled?: boolean;
} & (
  | { type: 'single'; value: string | undefined; onValueChange: (value: string) => void }
  | { type: 'multiple'; value: readonly string[]; onValueChange: (value: string[]) => void }
);

type ToggleGroupItemProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  value: string;
};

function moveFocus(event: KeyboardEvent<HTMLDivElement>) {
  const items = [...event.currentTarget.querySelectorAll<HTMLElement>('[data-toggle-item]:not(:disabled)')];
  const current = items.findIndex((item) => item === event.target);
  if (current < 0) return;
  const step = event.key === 'ArrowRight' || event.key === 'ArrowDown' ? 1
    : event.key === 'ArrowLeft' || event.key === 'ArrowUp' ? -1 : 0;
  const next = step ? (current + step + items.length) % items.length
    : event.key === 'Home' ? 0 : event.key === 'End' ? items.length - 1 : -1;
  if (next < 0) return;
  event.preventDefault();
  event.stopPropagation();
  items[next]?.focus();
}

/**
 * The default group moves focus with arrow keys.
 * The segments layout keeps each cell in the tab order.
 */
export const ToggleGroup = forwardRef<HTMLDivElement, ToggleGroupProps>(function ToggleGroup({
  asChild = false,
  variant = 'default',
  disabled = false,
  className,
  children,
  onKeyDown,
  type,
  value,
  onValueChange,
  ...props
}, ref) {
  const [focused, setFocused] = useState<string>();
  const values = new Set(type === 'multiple' ? value : value === undefined ? [] : [value]);
  const groupChildren = asChild && isValidElement<{ children?: ReactNode }>(children)
    ? children.props.children : children;
  const items = Children.toArray(groupChildren).flatMap((child) =>
    isValidElement<ToggleGroupItemProps>(child) && typeof child.props.value === 'string'
      ? [child.props] : [],
  );
  const enabled = items.filter((item) => !item.disabled);
  const tabStop = enabled.find((item) => item.value === focused)
    ?? enabled.find((item) => values.has(item.value)) ?? enabled[0];

  const Component = asChild ? Slot : 'div';
  return (
    <ToggleGroupContext.Provider value={{
      type,
      variant,
      disabled,
      values,
      tabStop: tabStop?.value,
      onFocus: setFocused,
      onPress: (item) => {
        if (type === 'single') {
          onValueChange(item);
        } else {
          const selected = new Set(values);
          if (selected.has(item)) selected.delete(item);
          else selected.add(item);
          onValueChange(items.map(({ value }) => value).filter((value) => selected.has(value)));
        }
      },
    }}>
      <Component
        ref={ref}
        data-slot="toggle-group"
        role={type === 'multiple' ? 'group' : 'radiogroup'}
        className={cn(toggleGroupVariants({ variant }), className)}
        onKeyDown={(event) => {
          onKeyDown?.(event);
          if (!event.defaultPrevented && !disabled && variant !== 'segments') moveFocus(event);
        }}
        {...props}
      >
        {children}
      </Component>
    </ToggleGroupContext.Provider>
  );
});
ToggleGroup.displayName = 'ToggleGroup';

export const ToggleGroupItem = forwardRef<HTMLButtonElement, ToggleGroupItemProps>(function ToggleGroupItem({
  asChild = false,
  value,
  disabled,
  className,
  children,
  onClick,
  onFocus,
  ...props
}, ref) {
  const group = useContext(ToggleGroupContext);
  if (!group) throw new Error('ToggleGroupItem requires a ToggleGroup.');
  const pressed = group.values.has(value);
  const single = group.type === 'single';
  const roving = single && group.variant !== 'segments';
  const isDisabled = disabled || group.disabled;
  const { className: itemClass, ...slot } = group.variant === 'spaced'
    ? { 'data-slot': 'toggle', className: toggleVariants({ pressed }) }
    : {
        'data-slot': 'toggle-group-item',
        className: group.variant === 'plain' ? 'app-focus-ring' : toggleGroupItemVariants({ variant: group.variant, pressed }),
      };
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-toggle-item=""
      {...slot}
      role={single ? 'radio' : undefined}
      aria-checked={single ? pressed : undefined}
      aria-pressed={single ? undefined : pressed}
      tabIndex={roving && value !== group.tabStop ? -1 : undefined}
      onFocus={(event) => {
        onFocus?.(event);
        if (roving) group.onFocus(value);
      }}
      disabled={isDisabled}
      onClick={(event) => {
        onClick?.(event);
        if (!event.defaultPrevented && !isDisabled) group.onPress(value);
      }}
      className={cn(itemClass, className)}
      {...props}
    >
      {group.variant === 'picker' && typeof children === 'string' ? (
        <span className="grid place-items-center">
          {/* Measure the bold label in the same cell without adding a second text node. */}
          <span aria-hidden="true" data-label={children}
            className="invisible col-start-1 row-start-1 emphasis-strong after:content-[attr(data-label)]" />
          <span className="col-start-1 row-start-1">{children}</span>
        </span>
      ) : children}
    </ButtonBase>
  );
});
ToggleGroupItem.displayName = 'ToggleGroupItem';
