import { Slot } from '@radix-ui/react-slot';
import {
  forwardRef,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type CSSProperties,
  type HTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
  type Ref,
  type RefObject,
} from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import { EDGE_MARGIN, type MenuPosition } from '../../lib/anchored-menu';
import { useBackLayer } from '../../lib/edge-back';
import { CheckIcon, ChevronIcon } from '../icons';
import { Button, ButtonBase, CloseButton } from './button';
import {
  dropdownSurface,
  dropdownTrigger,
  dropdownMenuContentVariants,
  dropdownMenuItemIconVariants,
  dropdownMenuItemTitleVariants,
  dropdownMenuItemVariants,
  dropdownMenuLabelText,
  dropdownMenuLabelVariants,
} from './dropdown-menu-variants';
import { Popover, PopoverContent } from './popover';
import { panelLimit, useAnchoredLayer, visibleFrame } from './use-anchored-layer';

const MENU_HEIGHT = 320;

export type DropdownMenuEntry = {
  id: string;
  label: string;
  icon?: ReactNode;
  disabled?: boolean;
  checked?: boolean;
  /** Show a trailing check instead of filling the selected row. */
  indicator?: 'radio' | 'checkbox';
  variant?: 'default' | 'destructive';
  shortcut?: string;
  hint?: string;
  children?: readonly DropdownMenuEntry[];
  isSeparator?: boolean;
  /** Inline actions keep the menu open. Their buttons participate in arrow navigation. */
  controls?: ReactNode;
};

type DropdownLevel = { item: DropdownMenuEntry; trigger: HTMLElement };

type DropdownMenuContentProps = HTMLAttributes<HTMLDivElement> & (
  | { size?: 'default'; label: string; at: MenuPosition }
  | { size: 'sm'; label: string; at?: never }
);

/** Only move between commands. Fields and secondary actions keep their own keys. */
function moveThroughMenu(event: KeyboardEvent<HTMLDivElement>) {
  if (event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
  const menu = event.currentTarget;
  const selector = 'button[data-slot="dropdown-menu-item"]:not(:disabled)';
  if (event.target !== menu && !(event.target instanceof Element && event.target.matches(selector))) return;
  const step = event.key === 'ArrowDown' ? 1 : event.key === 'ArrowUp' ? -1 : 0;
  if (!step && event.key !== 'Home' && event.key !== 'End') return;
  const rows = [...menu.querySelectorAll<HTMLButtonElement>(selector)];
  if (!rows.length) return;
  const at = rows.indexOf(document.activeElement as HTMLButtonElement);
  const next = event.key === 'Home' ? 0 : event.key === 'End' ? rows.length - 1
    : at < 0 ? step > 0 ? 0 : rows.length - 1 : (at + step + rows.length) % rows.length;
  event.preventDefault();
  event.stopPropagation();
  rows[next].focus();
}

export const DropdownMenuContent = forwardRef<HTMLDivElement, DropdownMenuContentProps>(
  function DropdownMenuContent({ size = 'default', at, label, className, children, onKeyDown, ...props }, ref) {
    const handleKey = (event: KeyboardEvent<HTMLDivElement>) => {
      onKeyDown?.(event);
      moveThroughMenu(event);
    };
    if (size === 'sm') {
      return (
        <div
          {...props}
          ref={ref}
          data-slot="dropdown-menu-content"
          role="menu"
          onKeyDown={handleKey}
          aria-label={label}
          className={cn(dropdownMenuContentVariants({ size }), className)}
        >
          {children}
        </div>
      );
    }
    return (
      <PopoverContent
        {...props}
        ref={ref}
        data-slot="dropdown-menu-content"
        onKeyDown={handleKey}
        size="menu"
        label={label}
        at={at ?? null}
        className={cn(dropdownSurface, className)}
      >
        {/* The dialog keeps the browser's Tab order for its actions and can hold a form or a note. */}
        <div className={cn(dropdownMenuContentVariants({ size }))}>{children}</div>
      </PopoverContent>
    );
  },
);
DropdownMenuContent.displayName = 'DropdownMenuContent';

function DropdownPanel({ id, label, items, branch, onSubmenu, onChoose, onBack, onDismiss, panelRef, style, spacious }: {
  id?: string;
  label: string;
  items: readonly DropdownMenuEntry[];
  branch?: string;
  onSubmenu: (item: DropdownMenuEntry, trigger: HTMLElement) => void;
  onChoose: (id: string) => void;
  onBack?: () => void;
  onDismiss: () => void;
  panelRef: RefObject<HTMLDivElement | null>;
  style?: CSSProperties;
  spacious?: boolean;
}) {
  return (
    <DropdownMenuContent
      size="sm"
      ref={panelRef}
      id={id}
      tabIndex={-1}
      label={label}
      className={cn(style ? 'fixed' : 'absolute', spacious && 'w-[min(17rem,calc(100vw-1.5rem))] py-(--layout-xs)')}
      style={style}
      onKeyDown={(event) => {
        if (event.key === 'Escape' || event.key === 'Tab' || (event.key === 'ArrowLeft' && onBack)) {
          event.preventDefault();
          event.stopPropagation();
          if (event.key !== 'Tab' && onBack) onBack();
          else onDismiss();
          return;
        }
      }}
    >
      {onBack && <DropdownMenuBack menuItem onSelect={onBack} />}
      {items.map((item) => item.isSeparator ? (
        <DropdownMenuSeparator key={item.id} title={item.hint} />
      ) : item.controls ? (
        <div key={item.id} role="group" aria-label={item.label}
          className="flex min-h-(--layout-menu-row) items-center justify-between gap-(--layout-gap) px-(--layout-menu-inset) py-(--layout-sm)">
          <span>{item.label}</span>
          {item.controls}
        </div>
      ) : (
        <DropdownMenuItem
          key={item.id}
          size="sm"
          variant={item.variant}
          role={item.checked === undefined ? 'menuitem' : item.indicator === 'checkbox' ? 'menuitemcheckbox' : 'menuitemradio'}
          className={cn(item.indicator && 'aria-checked:bg-transparent aria-checked:text-white', spacious && 'min-h-(--layout-choice-height)')}
          tabIndex={-1}
          data-node-id={item.id}
          disabled={item.disabled}
          aria-checked={item.checked}
          aria-haspopup={item.children ? 'menu' : undefined}
          aria-expanded={item.children ? branch === item.id : undefined}
          aria-keyshortcuts={item.shortcut}
          tooltip={item.hint}
          onClick={(event) => item.children ? onSubmenu(item, event.currentTarget) : onChoose(item.id)}
          onKeyDown={(event) => {
            if (event.key !== 'ArrowRight' || !item.children) return;
            event.preventDefault();
            event.stopPropagation();
            onSubmenu(item, event.currentTarget);
          }}
        >
          {item.icon}
          <span className="min-w-0 flex-1 break-words">{item.label}</span>
          {item.indicator && item.checked && <CheckIcon className="size-(--vis-icon-row) shrink-0 text-accent-ink" />}
          {item.children && <ChevronIcon className="size-(--vis-icon-mark) shrink-0" />}
        </DropdownMenuItem>
      ))}
    </DropdownMenuContent>
  );
}

function DropdownSub({ level, ...props }: Omit<Parameters<typeof DropdownPanel>[0], 'panelRef' | 'style' | 'label' | 'items'> & {
  level: DropdownLevel;
}) {
  const panel = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const node = panel.current;
    if (!node) return;
    const place = () => {
      const box = level.trigger.getBoundingClientRect();
      const frame = visibleFrame(node.parentElement!.getBoundingClientRect());
      const innerWidth = frame.width;
      const margin = EDGE_MARGIN;
      const width = node.offsetWidth;
      const roomRight = innerWidth - margin - box.right;
      const roomLeft = box.left - margin;
      const beside = roomRight >= width + 4 || roomLeft >= width + 4;
      const left = beside ? roomRight >= width + 4 ? box.right + 4 : box.left - width - 4 : box.left;
      node.style.left = `${Math.max(margin, Math.min(left, innerWidth - width - margin))}px`;
      node.style.maxHeight = `${panelLimit(frame.height, MENU_HEIGHT)}px`;
      node.style.top = `${Math.max(frame.top + margin, Math.min(box.top, frame.bottom - node.offsetHeight - margin))}px`;
    };
    place();
    (node.querySelector<HTMLButtonElement>('[data-node-id]:not(:disabled)') ?? node).focus({ preventScroll: true });
    window.addEventListener('resize', place);
    const viewport = window.visualViewport;
    viewport?.addEventListener('resize', place);
    viewport?.addEventListener('scroll', place);
    const parent = level.trigger.closest('[role=menu]');
    parent?.addEventListener('scroll', place);
    return () => {
      window.removeEventListener('resize', place);
      viewport?.removeEventListener('resize', place);
      viewport?.removeEventListener('scroll', place);
      parent?.removeEventListener('scroll', place);
    };
  }, [level.trigger]);
  return <DropdownPanel {...props} label={level.item.label} items={level.item.children ?? []} panelRef={panel} style={{}} />;
}

type DropdownMenuWithItemsProps = {
  label: string;
  icon?: ReactNode;
  /** The look of the trigger, such as `band` on a title band. */
  variant?: 'outline' | 'band';
  /** Classes of the trigger that belong to the call site. */
  className?: string;
  /** `end` ends the panel under the trigger's right edge. */
  align?: 'start' | 'end';
  items: readonly DropdownMenuEntry[];
  /** A long command list can use the available height up to the viewport limit. */
  spacious?: boolean;
  disabled?: boolean;
  onSelect: (id: string) => void;
  nodeId?: string;
  hint?: string;
};

type DropdownMenuProps = DropdownMenuWithItemsProps | {
  items?: never;
  open: boolean;
  onOpenChange: (open: boolean) => void;
  children: ReactNode;
};

export function DropdownMenu(props: DropdownMenuProps) {
  if (props.items !== undefined) return <DropdownMenuWithItems {...props} />;
  return <Popover open={props.open} onOpenChange={props.onOpenChange}>{props.children}</Popover>;
}

/** A command menu with nested levels and keyboard focus. */
function DropdownMenuWithItems({
  label, icon, items, disabled, onSelect, nodeId, hint, variant = 'outline', className, align = 'start', spacious,
}: DropdownMenuWithItemsProps) {
  const menuId = useId();
  const [open, setOpen] = useState(false);
  const [levels, setLevels] = useState<DropdownLevel[]>([]);
  const trigger = useRef<HTMLButtonElement>(null);
  const layer = useRef<HTMLDivElement>(null);
  const panel = useRef<HTMLDivElement>(null);
  const restoreFocus = useRef(false);
  const isOpen = open && !disabled;
  const dismiss = (restore = true) => {
    restoreFocus.current = restore;
    setOpen(false);
    setLevels([]);
  };
  const goBack = (index: number, anchor: HTMLElement) => {
    setLevels((held) => held.slice(0, index));
    anchor.focus({ preventScroll: true });
  };
  useBackLayer(isOpen ? () => {
    const last = levels.at(-1);
    if (last) goBack(levels.length - 1, last.trigger);
    else dismiss();
  } : null);
  useAnchoredLayer({
    isOpen,
    layerRef: layer,
    panelRef: panel,
    triggerRef: trigger,
    maxHeight: spacious ? window.innerHeight : MENU_HEIGHT,
    isTriggerWide: false,
    align,
    onOpen: (menu) => (menu.querySelector<HTMLButtonElement>('button:not(:disabled)') ?? menu).focus({ preventScroll: true }),
    onOutsidePress: () => dismiss(false),
    onClose: (button) => { if (restoreFocus.current) button.focus({ preventScroll: true }); },
  });
  const openSubmenu = (at: number, item: DropdownMenuEntry, anchor: HTMLElement) => {
    setLevels((held) => [...held.slice(0, at), { item, trigger: anchor }]);
  };
  const choose = (id: string) => {
    dismiss();
    onSelect(id);
  };
  const activeLevels: DropdownLevel[] = [];
  let children = items;
  for (const level of levels) {
    const item = children.find((candidate) => candidate.id === level.item.id);
    if (!item?.children) break;
    activeLevels.push({ item, trigger: level.trigger });
    children = item.children;
  }
  return (
    <>
      <Button
        ref={trigger}
        data-slot="dropdown-menu-trigger"
        data-node-id={nodeId}
        variant={variant}
        size={icon || variant === 'band' ? 'icon' : undefined}
        pressEffect="none"
        className={cn('inline-flex min-w-0 max-w-full items-center gap-(--layout-gap) align-middle',
          !icon && variant === 'outline' && [dropdownTrigger, 'min-h-(--layout-picker-height)'], className)}
        aria-haspopup="menu"
        aria-controls={isOpen ? menuId : undefined}
        aria-expanded={isOpen}
        aria-label={icon ? label : undefined}
        title={hint ?? (icon ? label : undefined)}
        disabled={disabled}
        onClick={() => isOpen ? dismiss() : setOpen(true)}
        onKeyDown={(event) => {
          if (event.key !== 'ArrowDown' && event.key !== 'ArrowUp') return;
          event.preventDefault();
          event.stopPropagation();
          setOpen(true);
        }}
      >
        {icon ?? <><span className="truncate">{label}</span><ChevronIcon open className="size-(--vis-icon-mark) shrink-0 opacity-(--vis-secondary-opacity)" /></>}
      </Button>
      {isOpen && createPortal(
        <div
          ref={layer}
          role="presentation"
          className="fixed inset-0 z-[60]"
          onClick={(event) => { if (event.target === event.currentTarget) dismiss(); }}
        >
          <DropdownPanel id={menuId} spacious={spacious} panelRef={panel} label={label} items={items} branch={activeLevels[0]?.item.id} onChoose={choose} onDismiss={dismiss} onSubmenu={(item, anchor) => openSubmenu(0, item, anchor)} />
          {activeLevels.map((level, i) => (
            <DropdownSub key={level.item.id} level={level} branch={activeLevels[i + 1]?.item.id} onChoose={choose} onDismiss={dismiss} onBack={() => goBack(i, level.trigger)} onSubmenu={(item, anchor) => openSubmenu(i + 1, item, anchor)} />
          ))}
        </div>, document.body,
      )}
    </>
  );
}

type DropdownMenuLabelProps = HTMLAttributes<HTMLElement> & {
  variant?: 'default' | 'muted' | 'accent';
  /** Use band controls so their ink has contrast on the title band. */
  cells?: ReactNode;
  /** Controls next to the title, before the free space. */
  titleCells?: ReactNode;
} & (
  | {
      /** Give tasks such as folder browsing a close control within reach. */
      onClose: () => void;
      closeLabel: string;
      asChild?: never;
    }
  | { onClose?: undefined; closeLabel?: undefined; asChild?: boolean }
);

export const DropdownMenuLabel = forwardRef<HTMLElement, DropdownMenuLabelProps>(
  function DropdownMenuLabel({ variant, cells, titleCells, onClose, closeLabel, asChild, children, className, ...props }, ref) {
    if (!onClose || !closeLabel) {
      const Label = asChild ? Slot : 'p';
      return (
        <Label {...props} ref={ref as Ref<HTMLParagraphElement>} data-slot="dropdown-menu-label"
          className={cn(dropdownMenuLabelVariants({ variant }), className)}>
          {children}
        </Label>
      );
    }

    // Match the dialog band height so the same close control stays square.
    return (
      <header {...props} ref={ref} data-slot="dropdown-menu-label"
        className={cn(dropdownMenuLabelVariants({ variant, hasClose: true }), className)}>
        {titleCells ? (
          <div className="flex min-w-0 flex-1 items-stretch">
            <p className={cn(dropdownMenuLabelText, 'min-w-0 self-center truncate')}>{children}</p>
            {titleCells}
          </div>
        ) : (
          <p className={cn(dropdownMenuLabelText, 'min-w-0 flex-1 self-center truncate')}>{children}</p>
        )}
        {cells}
        <CloseButton size="band" aria-label={closeLabel} onClick={onClose} />
      </header>
    );
  },
);
DropdownMenuLabel.displayName = 'DropdownMenuLabel';

type DropdownMenuItemTextProps = {
  title?: string;
  meta?: string;
  note?: string;
  hint?: string;
  badge?: string;
  icon?: ReactNode;
  isNavigation?: boolean;
  variant?: 'default' | 'destructive' | 'back';
};

function DropdownMenuItemText({ title, meta, note, hint, badge, icon, isNavigation, variant }: DropdownMenuItemTextProps) {
  // Center a one-line row. Align the icon and badge with the title when a hint adds a line.
  const titleLine = hint && 'self-start mt-(--layout-hairline)';
  return (
    <>
      {icon && <span className={cn(dropdownMenuItemIconVariants({ variant }), titleLine)}>{icon}</span>}
      <span className="min-w-0 flex-1">
        <span className="flex min-w-0 items-baseline gap-(--layout-gap)">
          <span className={cn(dropdownMenuItemTitleVariants({ variant, hasNote: Boolean(note) }))}>{title}</span>
          {note && <span className="min-w-0 flex-1 truncate face-app type-control-caption slant-aside text-dialog-hint">{note}</span>}
          {meta && <span className="shrink-0 face-app type-control-caption text-dialog-hint">{meta}</span>}
        </span>
        {hint && <span className="mt-(--layout-hairline) block face-app type-control-caption text-dialog-hint">{hint}</span>}
      </span>
      {badge && (
        <span className={cn('shrink-0 px-(--layout-xs) face-app type-control-badge casing-heading spacing-group text-dialog-hint', titleLine)}>
          {badge}
        </span>
      )}
      {isNavigation && (
        <ChevronIcon className="size-(--vis-icon-mark) shrink-0 text-dialog-hint mouse:group-hover/menu-item:text-accent-ink" />
      )}
    </>
  );
}

type DropdownMenuItemProps = Omit<ButtonHTMLAttributes<HTMLElement>, 'onSelect'> & DropdownMenuItemTextProps & {
  size?: 'default' | 'sm';
  asChild?: boolean;
  tooltip?: string;
  /** Place a second action beside the row so the controls are siblings. */
  action?: ReactNode;
  /** Show the keyboard selection. */
  isCurrent?: boolean;
  /** Receive the row as the anchor. Omit for a text row. */
  onSelect?: (anchor: HTMLElement) => void;
};

export const DropdownMenuItem = forwardRef<HTMLElement, DropdownMenuItemProps>(
  function DropdownMenuItem({
    title, meta, note, hint, badge, icon, isNavigation, variant, size, asChild, children,
    action, isCurrent, onSelect, onClick, disabled, className, tooltip, type = 'button', ...props
  }, ref) {
    const isButton = size === 'sm' || Boolean(onClick || onSelect);
    const Row = asChild ? Slot : isButton ? ButtonBase : 'div';
    const row = (
      <Row
        {...props}
        {...(isButton && { type, disabled })}
        ref={ref as Ref<HTMLButtonElement> & Ref<HTMLDivElement>}
        data-slot="dropdown-menu-item"
        aria-current={isCurrent || props['aria-current']}
        title={tooltip}
        className={cn(dropdownMenuItemVariants({ variant, hasAction: Boolean(action) }), className)}
        onClick={onSelect ? (event) => {
          onClick?.(event);
          if (!event.defaultPrevented) onSelect(event.currentTarget);
        } : onClick}
      >
        {children ?? <DropdownMenuItemText {...{ title, meta, note, hint, badge, icon, isNavigation, variant }} />}
      </Row>
    );
    if (!action) return row;
    return (
      // Align the second action with the close control and keep its hit area inside the panel.
      <div data-slot="dropdown-menu-item-actions" aria-current={isCurrent || undefined}
        className="flex items-center gap-(--layout-gap) pr-(--layout-fixed-3) sm:pr-(--layout-fixed-7) mouse:pr-(--layout-fixed-9)">
        {row}
        {action}
      </div>
    );
  },
);
DropdownMenuItem.displayName = 'DropdownMenuItem';

export function DropdownMenuBack({ onSelect, disabled, menuItem }: {
  onSelect: () => void;
  disabled?: boolean;
  menuItem?: boolean;
}) {
  return (
    <>
      <DropdownMenuItem
        size="sm"
        role={menuItem ? 'menuitem' : undefined}
        tabIndex={menuItem ? -1 : undefined}
        variant="back"
        title="Back"
        icon={<ChevronIcon back className="size-(--vis-icon-mark)" />}
        disabled={disabled}
        onSelect={onSelect}
      />
      <DropdownMenuSeparator />
    </>
  );
}

export const DropdownMenuSeparator = forwardRef<HTMLHRElement, HTMLAttributes<HTMLHRElement>>(
  function DropdownMenuSeparator({ className, ...props }, ref) {
    return <hr {...props} ref={ref} data-slot="dropdown-menu-separator" className={cn('my-0 shrink-0 border-0 border-t border-edge-strong', className)} />;
  },
);
DropdownMenuSeparator.displayName = 'DropdownMenuSeparator';

/** Show progress, an empty state, or an error in the menu. */
export const DropdownMenuNote = forwardRef<HTMLParagraphElement, HTMLAttributes<HTMLParagraphElement> & { asChild?: boolean }>(
  function DropdownMenuNote({ asChild, className, ...props }, ref) {
    const Note = asChild ? Slot : 'p';
    return <Note {...props} ref={ref} data-slot="dropdown-menu-note" className={cn('flex items-center gap-(--layout-gap) px-(--layout-gutter) py-(--layout-md) face-app type-control-caption text-dialog-hint', className)} />;
  },
);
DropdownMenuNote.displayName = 'DropdownMenuNote';
