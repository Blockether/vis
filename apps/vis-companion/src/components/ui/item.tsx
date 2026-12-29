import { Slot, Slottable } from '@radix-ui/react-slot';
import {
  forwardRef,
  useContext,
  useRef,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from './button';
import { iconControlClass } from './classes';
import { IsNestedChoice } from './item-context';
import { Text } from '@/components/ui/text';
import { itemChoiceCellFill, itemChoiceVariants, itemOptionVariants, itemVariants } from './item-variants';

/**
 * The page row uses an open frame. A card adds a border. Selection uses raised paper.
 * The small row extends its 36px face to a 44px touch target.
 * The live-view inset aligns the row with the other cells in that view.
 */
export const Item = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  selected?: boolean;
  variant?: 'default' | 'outline';
  size?: 'default' | 'sm';
  inset?: 'regular' | 'live-view';
}>(function Item({ asChild = false, selected, variant, size, inset, className, ...props }, ref) {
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
    />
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
          className="flex flex-1 items-center justify-center bg-panel-2 face-app type-control-detail emphasis-strong text-dialog-hint transition-colors enabled:hover:text-fg enabled:active:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none"
          onClick={onKeep}
        >
          {keepLabel}
        </ButtonBase>
        <ButtonBase
          type="button"
          disabled={isBusy}
          className="flex flex-1 items-center justify-center border-l border-err-edge bg-err-surface face-app type-control-detail emphasis-strong text-err-ink transition-colors active:bg-err active:text-white focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-err/70 disabled:opacity-(--vis-disabled-action-opacity) motion-reduce:transition-none"
          onClick={onConfirm}
        >
          {confirmLabel}
        </ButtonBase>
      </div>
    </div>
  );
});
ItemConfirm.displayName = 'ItemConfirm';

/**
 * Long labels wrap inside the touch target. The decorative mark aligns with the first line.
 * The caller supplies the role and ARIA state.
 */
export const ItemChoice = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  checked: boolean;
  mark: ReactNode;
  variant?: 'row' | 'card' | 'bare';
}>(function ItemChoice({ asChild = false, checked, mark, variant, className, children, ...props }, ref) {
  // An empty mark takes no space so the labels keep their alignment.
  const glyph = mark == null ? null : (
    <span aria-hidden="true" className="flex h-[1lh] shrink-0 items-center">
      {mark}
    </span>
  );
  const label = (content: ReactNode) => (
    <span className="flex min-w-0 items-start gap-(--layout-gap)">
      {glyph}
      <span className="min-w-0 whitespace-normal [overflow-wrap:anywhere]">{content}</span>
    </span>
  );
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="item-choice"
      className={cn(itemChoiceVariants({ variant, checked }), className)}
      {...props}
    >
      {asChild ? <Slottable child={children}>{label}</Slottable> : label(children)}
    </ButtonBase>
  );
});
ItemChoice.displayName = 'ItemChoice';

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
  /** List cells share the panel surface and heading inset. */
  variant?: 'cell' | 'list';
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
  variant = 'cell',
  leadingAction,
  className,
  ...props
}, ref) {
  const isNested = useContext(IsNestedChoice);
  const fill = itemChoiceCellFill({ variant, selected });
  const inset = leadingAction ? 'px-(--layout-gutter)'
    : isNested ? 'pl-(--layout-nested) pr-(--layout-gutter)'
      : variant === 'list' ? 'px-(--layout-gutter)' : 'px-(--layout-md)';
  const choice = (
    <ButtonBase
      ref={ref}
      type="button"
      data-slot="item-choice-cell"
      aria-pressed={selected}
      className={cn(
        'flex min-h-(--vis-touch-target) min-w-0 items-center gap-(--layout-md) text-left transition-[background-color,color,transform,translate,scale,rotate] focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge active:scale-[0.99] disabled:opacity-(--vis-disabled-choice-opacity) motion-reduce:transition-none',
        inset,
        isLeaf ? 'mouse:min-h-(--vis-touch-target)' : 'justify-between py-(--layout-sm) mouse:min-h-(--vis-row-height)',
        fill,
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
        className={cn(iconControlClass, 'grid min-h-(--vis-touch-target) place-items-center transition-colors disabled:opacity-(--vis-disabled-choice-opacity) motion-reduce:transition-none mouse:min-h-(--vis-touch-target)', selected ? 'text-accent-ink hover:text-white' : 'text-dialog-hint hover:text-accent-ink')}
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
        <span className={cn('shrink-0 face-app type-control-detail', !sub && 'ml-auto')} aria-hidden="true">
          {selected ? '●' : '○'}
        </span>
      )}
    </>
  );
}
