import { Slot } from '@radix-ui/react-slot';
import {
  forwardRef,
  isValidElement,
  useContext,
  useRef,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from '@/components/Button/Button';
import { iconControlClass } from '@/lib/ui/classes';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { Radio } from '@/components/Radio/Radio';
import { Switch } from '@/components/Switch/Switch';
import { ChoiceLayout, IsNestedChoice } from './item-context';
import { Text } from '@/components/Text/Text';
import { itemInsets, itemChoiceVariants, itemOptionVariants, itemVariants } from './item-variants';

/**
 * The page row uses an open frame. A card adds a border. Selection uses raised paper.
 * The small row extends its 36px face to a 44px touch target.
 * The live-view inset aligns the row with the other cells in that view.
 */
export const Item = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  as?: 'div' | 'label';
  /** Set when an adjacent switch is an independent action. */
  independent?: boolean;
  leading?: ReactNode;
  trailing?: ReactNode;
  selected?: boolean;
  variant?: 'default' | 'outline';
  size?: 'default' | 'sm';
  inset?: keyof typeof itemInsets;
}>(function Item({ as: layout, independent, asChild = false, leading, trailing, children, selected, variant, size, inset, className, ...props }, ref) {
  const controls = [leading, trailing].filter(node =>
    isValidElement(node) && (node.type === Checkbox || node.type === Radio || node.type === Switch));
  const choice = controls.length === 1 ? controls[0] : null;
  if (isValidElement<{ checked: boolean | 'indeterminate' }>(choice) && choice.type !== Switch) {
    const frame = cn(itemChoiceVariants({ checked: choice.props.checked !== false }), className);
    return (
      <ChoiceLayout.Provider value={{ frame, render: mark => (
        <span className={cn('flex min-w-0 items-start gap-(--layout-gap)', trailing != null && 'w-full')}>
          {choice === leading ? mark : leading}
          <span className="min-w-0 flex-1 whitespace-normal [overflow-wrap:anywhere]">{children}</span>
          {choice === trailing ? mark : trailing}
        </span>
      ) }}>
        <Slot ref={ref} {...props}>{choice}</Slot>
      </ChoiceLayout.Provider>
    );
  }
  if (layout === 'label') {
    return <label className={cn(inset && itemInsets[inset], className)}>{leading}{children}{trailing}</label>;
  }
  if (layout === 'div' || controls.length > 0) {
    return (
      <div data-slot="item-layout" className={cn(!layout && 'flex min-w-0 items-center justify-between gap-(--layout-gap)', inset && itemInsets[inset], className)}
        onClick={independent || controls.length > 1 ? undefined : event => {
          if (event.defaultPrevented || !(event.target instanceof Element) || !event.currentTarget.contains(event.target)) return;
          // Adjacent actions and popovers must not change the setting.
          const action = event.target.closest('button, a, input, select, textarea, label, [role="button"], [role="link"], [role="switch"]');
          if (action && event.currentTarget.contains(action)) return;
          const control = event.currentTarget.querySelector<HTMLButtonElement>(':scope > [role="switch"]:enabled');
          if (!control) return;
          event.stopPropagation();
          control.focus({ preventScroll: true });
          control.click();
        }}>
        {leading}{children}{trailing}
      </div>
    );
  }
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="item"
      // SwipeActions uses this marker to extend the press and focus face across trailing cells.
      data-row-surface=""
      className={cn(itemVariants({ variant, size, inset, selected }), className)}
      {...props}
    >
      {leading == null && trailing == null ? children : <>{leading}{children}{trailing}</>}
    </ButtonBase>
  );
});
Item.displayName = 'Item';

/**
 * The answers fill the replaced row. Focus starts on the safe answer.
 * Enter confirms until Tab moves focus to an answer.
 * The overlay extends over the horizontal dividers and stays inside the panel sides.
 */
export const ItemConfirm = forwardRef<HTMLDivElement, Omit<HTMLAttributes<HTMLDivElement>, 'children'> & {
  /** The question also names the group. */
  question: string;
  /** A sentence that explains the cost of confirmation. */
  cost?: ReactNode;
  keepLabel?: string;
  confirmLabel: string;
  /** When false, Enter activates the focused button instead of confirming by default. */
  confirmOnEnter?: boolean;
  isBusy?: boolean;
  /** The height of the replaced row, including its divider. */
  rowHeight?: number;
  onKeep: () => void;
  onConfirm: () => void;
}>(function ItemConfirm({
  question,
  cost,
  keepLabel = 'No, keep',
  confirmLabel,
  confirmOnEnter = true,
  isBusy = false,
  rowHeight,
  onKeep,
  onConfirm,
  onKeyDown,
  className,
  style,
  ...props
}, ref) {
  // Tab means the keyboard chose an answer itself; Enter then presses that one.
  const focusChosenRef = useRef(false);
  const answerOnEnter = (event: KeyboardEvent<HTMLDivElement>) => {
    onKeyDown?.(event);
    if (event.defaultPrevented || !confirmOnEnter) return;
    if (event.key === 'Tab') {
      focusChosenRef.current = true;
      return;
    }
    if (
      event.key !== 'Enter' ||
      event.repeat ||
      event.nativeEvent.isComposing ||
      event.metaKey ||
      event.ctrlKey ||
      event.altKey ||
      event.shiftKey ||
      focusChosenRef.current
    ) {
      return;
    }
    event.preventDefault();
    event.stopPropagation();
    if (!isBusy) onConfirm();
  };
  return (
    // The overlay lies over the neighbours' edges without pixels of its own.
    // `z-[1]` keeps it over the divider that the next row paints.
    <div
      ref={ref}
      data-slot="item-confirm"
      role="group"
      aria-label={question}
      onKeyDown={answerOnEnter}
      className={cn('relative flex flex-col after:pointer-events-none after:absolute after:inset-x-0 after:-inset-y-px after:z-[1] after:border after:border-err-edge', className)}
      style={rowHeight === undefined ? style : { minHeight: rowHeight, ...style }}
      {...props}
    >
      {cost !== undefined && (
        // Put the divider on the sentence to preserve the answers' 48px touch height.
        <p className="border-b border-err-edge px-(--layout-gutter) py-(--layout-sm) face-app type-control-badge text-dialog-hint">
          {cost}
        </p>
      )}
      <div
        className={cn('flex flex-1 items-stretch', (rowHeight === undefined || cost !== undefined) && 'min-h-(--layout-confirm) mouse:min-h-(--layout-confirm)')}
      >
        <ButtonBase
          type="button"
          autoFocus
          className="flex flex-1 items-center justify-center bg-panel-2 face-app type-ui emphasis-strong text-dialog-hint transition-colors enabled:hover:text-fg enabled:active:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none"
          onClick={onKeep}
        >
          {keepLabel}
        </ButtonBase>
        <ButtonBase
          type="button"
          disabled={isBusy}
          className="flex flex-1 items-center justify-center border-l border-err-edge bg-err-surface face-app type-ui emphasis-strong text-err-ink transition-colors active:bg-err active:text-white focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-err/70 disabled:opacity-(--disabled-action-opacity) motion-reduce:transition-none"
          onClick={onConfirm}
        >
          {confirmLabel}
        </ButtonBase>
      </div>
    </div>
  );
});
ItemConfirm.displayName = 'ItemConfirm';

/** Join the row borders. A class selector limits restyling when a turn mounts. */
export const ItemGroup = forwardRef<HTMLDivElement, HTMLAttributes<HTMLDivElement> & {
  asChild?: boolean;
}>(function ItemGroup({ asChild = false, className, ...props }, ref) {
  const Component = asChild ? Slot : 'div';
  return (
    <Component
      ref={ref}
      data-slot="item-group"
      className={cn('flex min-w-0 flex-col [&>*:not(:first-child)]:-mt-(--layout-pixel)', className)}
      {...props}
    />
  );
});
ItemGroup.displayName = 'ItemGroup';

/** Amber marks the keyboard position. Cancel mousedown to keep the composer caret. */
export const ItemOption = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  selected?: boolean;
}>(function ItemOption({ asChild = false, selected = false, className, ...props }, ref) {
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="item-option"
      role="option"
      aria-selected={selected}
      onMouseDown={(event) => event.preventDefault()}
      className={cn(itemOptionVariants({ selected }), className)}
      {...props}
    />
  );
});
ItemOption.displayName = 'ItemOption';

/**
 * The grid draws the lines around each cell. The selected cell has an amber fill and a mark.
 * A leaf keeps its name and metadata on one line. A parent or a narrow grid cell stacks them.
 * Nesting indents the label and keeps the full row available to press.
 */
export const ItemChoiceCell = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  title: string;
  /** Optional metadata beside or below the name. */
  sub?: string;
  selected: boolean;
  isLeaf?: boolean;
  /** An adjacent action can occupy the space for the choice mark. */
  showSelectionMark?: boolean;
  /** An independent action in a fixed cell before the name. */
  leadingAction?: {
    label: string;
    icon: ReactNode;
    disabled?: boolean;
    onClick: () => void;
  };
}>(function ItemChoiceCell({
  title,
  sub,
  selected,
  isLeaf = false,
  showSelectionMark = true,
  leadingAction,
  className,
  ...props
}, ref) {
  const isNested = useContext(IsNestedChoice);
  const inset = leadingAction ? 'px-(--layout-gutter)'
    : isNested ? 'pl-(--layout-nested) pr-(--layout-gutter)'
      : 'px-(--layout-md)';
  const choice = (
    <ButtonBase
      ref={ref}
      type="button"
      data-slot="item-choice-cell"
      aria-pressed={selected}
      className={cn(
        'flex min-h-(--layout-touch-target) min-w-0 items-center gap-(--layout-md) text-left transition-[background-color,color,transform,translate,scale,rotate] focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge active:scale-[0.99] disabled:opacity-(--disabled-choice-opacity) motion-reduce:transition-none',
        inset,
        isLeaf ? 'mouse:min-h-(--layout-touch-target)' : 'justify-between py-(--layout-sm) mouse:min-h-(--height-lg)',
        selected ? 'bg-accent text-accent-foreground' : 'bg-input text-white enabled:hover:text-accent-ink',
        className,
      )}
      {...props}
    >
      <ChoiceLabel {...{ isLeaf, title, sub, selected, showSelectionMark }} />
    </ButtonBase>
  );
  if (!leadingAction) return choice;

  return (
    <div data-slot="item-choice-cell-layout" className="grid min-w-0 grid-cols-[2.5rem_minmax(0,1fr)]">
      <ButtonBase
        type="button"
        aria-label={leadingAction.label}
        disabled={leadingAction.disabled}
        onClick={leadingAction.onClick}
        className={cn(iconControlClass, 'grid min-h-(--layout-touch-target) place-items-center transition-colors disabled:opacity-(--disabled-choice-opacity) motion-reduce:transition-none mouse:min-h-(--layout-touch-target)', selected ? 'text-accent-ink hover:text-white' : 'text-dialog-hint hover:text-accent-ink')}
      >
        {leadingAction.icon}
      </ButtonBase>
      {choice}
    </div>
  );
});
ItemChoiceCell.displayName = 'ItemChoiceCell';

function ChoiceLabel({ isLeaf, title, sub, selected, showSelectionMark }: {
  isLeaf: boolean;
  title: string;
  sub: string | undefined;
  selected: boolean;
  showSelectionMark: boolean;
}) {
  return (
    <>
      {isLeaf ? (
        <>
          <Text variant="option" ink="inherit" className="min-w-0 truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              ink={selected ? 'inherit' : 'default'}
              className="ml-auto min-w-0 truncate"
            >
              {sub}
            </Text>
          )}
        </>
      ) : (
        <span className="min-w-0">
          <Text variant="option" ink="inherit" className="block truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              ink={selected ? 'inherit' : 'default'}
              className="block truncate"
            >
              {sub}
            </Text>
          )}
        </span>
      )}
      {showSelectionMark && (
        <span className={cn('shrink-0 face-app type-ui', !sub && 'ml-auto')} aria-hidden="true">
          {selected ? '●' : '○'}
        </span>
      )}
    </>
  );
}
