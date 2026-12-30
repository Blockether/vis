import {
  forwardRef,
  useId,
  useImperativeHandle,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import { ButtonBase } from '@/components/Button/Button';
import { useBackLayer } from '@/lib/edge-back';
import { DropdownChevronIcon } from '@/components/Icons/Icons';
import { dropdownRow, dropdownSurface } from '@/components/DropdownMenu/dropdown-menu-variants';
import { selectVariants } from './select-variants';
import { showOption, useAnchoredLayer } from '@/lib/ui/use-anchored-layer';

/** The tallest an open list grows, in CSS pixels, before it scrolls inside itself. */
const SELECT_LIST_HEIGHT = 320;

/** One row of an open list. A `null` value is the filter's none row, which clears every choice. */
type SelectOption = { value: string; label: string; content?: ReactNode; menuContent?: ReactNode; disabled?: boolean };
type SelectRow = { key: string; value: string | null; label: string; content: ReactNode; disabled: boolean; isChosen: boolean };

/** The row that takes the focus when a list opens: the first chosen row, else the first available row. */
function openingOption(list: HTMLElement) {
  return (
    list.querySelector<HTMLElement>('[role="option"][aria-selected="true"]:not([aria-disabled])') ??
    list.querySelector<HTMLElement>('[role="option"]:not([aria-disabled])')
  );
}

/**
 * A choice with app-owned faces and a listbox anchored to its trigger.
 *
 * The list opens in the frame of the press. It does not lock the scroll, the body
 * pointer events or the focus of the page behind it: the old primitive did all three,
 * each one restyled the whole page, and on a phone the list came seconds after the
 * tap. A scrim over the app takes the press that closes the list, so that press never
 * reaches the page, and `aria-hidden` keeps assistive tools inside the open list. The
 * layer mounts on `document.body`: a child added to the app shell lays out the whole app.
 *
 * Arrows explore; Enter/Space commits; Escape and Tab cancel without dismissing a
 * parent; the phone's back closes the list first. Callers own the saved value;
 * rejected saves never replace it optimistically here.
 *
 * With an array value, it is a filter that holds any number of choices:
 * Enter, Space or a tap toggles one and the list stays open for the next, and the
 * `noneLabel` row at the top clears them all and closes it.
 */
export const Select = forwardRef<
  HTMLButtonElement,
  Omit<ButtonHTMLAttributes<HTMLButtonElement>, 'value'> & {
    options: readonly SelectOption[];
    variant?: 'default';
    size?: 'default';
    asChild?: boolean;
  } & (
    | {
        value: string;
        onValueChange: (value: string) => void;
        /** The trigger text when the value has no matching option. */
        placeholder?: string;
        noneLabel?: never;
      }
    | {
        value: readonly string[];
        onValueChange: (values: string[]) => void;
        /** The trigger text when the selection is empty and the row that clears it. */
        noneLabel: string;
        placeholder?: never;
      }
  )
>(function Select(
  {
    value,
    onValueChange,
    noneLabel,
    placeholder = '',
    options,
    disabled = false,
    className,
    variant,
    size,
    asChild,
    children,
    onPointerDown,
    onClick,
    onKeyDown,
    type = 'button',
    ...props
  },
  ref,
) {
  const [open, setOpen] = useState(false);
  const triggerRef = useRef<HTMLButtonElement>(null);
  const layerRef = useRef<HTMLDivElement>(null);
  const listRef = useRef<HTMLDivElement>(null);
  // The gesture in progress. None of it is rendered.
  const gestureRef = useRef({
    // iOS can send a click after a press closed the list. Ignore that same gesture.
    dismissedPress: false,
    // A mouse opens the list on press. The click that ends that press must not close it.
    pressOpened: false,
    // Only a close that the reader asked for gives the focus back to the trigger.
    returnFocus: false,
    typed: '',
    typedTimer: 0,
  });
  useImperativeHandle(ref, () => triggerRef.current as HTMLButtonElement, []);
  const generatedId = useId();
  const triggerId = props.id ?? generatedId;
  const listboxId = `${generatedId}-listbox`;
  const unavailable = disabled || options.length === 0;
  const multiple = noneLabel !== undefined;
  const { label, content, rows } = selectOptions({ value, options, placeholder, noneLabel });
  if (unavailable && open) setOpen(false);
  const isOpen = open && !unavailable;

  const dismiss = () => {
    gestureRef.current.returnFocus = true;
    setOpen(false);
  };
  // The phone's back closes the open list before the screen under it.
  useBackLayer(isOpen ? dismiss : null);

  useAnchoredLayer({
    isOpen,
    layerRef,
    panelRef: listRef,
    triggerRef,
    maxHeight: SELECT_LIST_HEIGHT,
    isTriggerWide: true,
    onOpen: (list) => {
      const start = openingOption(list);
      if (start) showOption(list, start);
      else list.focus({ preventScroll: true });
    },
    onOutsidePress: () => {
      gestureRef.current.dismissedPress = true;
      setOpen(false);
    },
    onClose: (trigger) => {
      const gesture = gestureRef.current;
      window.clearTimeout(gesture.typedTimer);
      gesture.typed = '';
      if (gesture.returnFocus) {
        gesture.returnFocus = false;
        trigger.focus({ preventScroll: true });
      }
    },
  });

  const commit = (row: SelectRow, element: HTMLElement) => {
    if (row.disabled) return;
    if (multiple) {
      const option = row.value;
      if (option !== null) {
        onValueChange(value.includes(option) ? value.filter((entry) => entry !== option) : [...value, option]);
        element.focus({ preventScroll: true });
        return;
      }
      onValueChange([]);
    } else if (row.value !== null && row.value !== value) onValueChange(row.value);
    dismiss();
  };

  const onListKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    // Do not let the surrounding dialog interpret a picker key as its own.
    event.stopPropagation();
    const list = event.currentTarget;
    const items = [...list.querySelectorAll<HTMLElement>('[role="option"]:not([aria-disabled])')];
    const at = items.indexOf(event.target as HTMLElement);
    const gesture = gestureRef.current;
    const steps: Record<string, number> = {
      ArrowDown: at + 1,
      ArrowUp: at < 0 ? items.length - 1 : at - 1,
      Home: 0,
      PageUp: 0,
      End: items.length - 1,
      PageDown: items.length - 1,
    };
    const step = steps[event.key];
    if (event.key === 'Escape' || event.key === 'Tab') {
      event.preventDefault();
      dismiss();
    } else if (step !== undefined) {
      event.preventDefault();
      const item = items[Math.min(Math.max(step, 0), items.length - 1)];
      if (item) showOption(list, item);
    } else if (event.key === 'Enter' || (event.key === ' ' && gesture.typed === '')) {
      event.preventDefault();
      const item = items[at];
      const row = item ? rows[Number(item.dataset.index)] : undefined;
      if (item && row) commit(row, item);
    } else if (event.key.length === 1 && !event.ctrlKey && !event.metaKey && !event.altKey) {
      // Typeahead: the typed letters move to the next row that starts with them.
      event.preventDefault();
      window.clearTimeout(gesture.typedTimer);
      gesture.typed += event.key.toLowerCase();
      gesture.typedTimer = window.setTimeout(() => {
        gesture.typed = '';
      }, 1000);
      const typed = gesture.typed;
      const repeated = [...typed].every((char) => char === typed[0]);
      const needle = repeated ? typed.slice(0, 1) : typed;
      const from = repeated ? at + 1 : Math.max(at, 0);
      const match = [...items.slice(from), ...items.slice(0, from)].find((item) =>
        (rows[Number(item.dataset.index)]?.label ?? '').toLowerCase().startsWith(needle),
      );
      if (match) showOption(list, match);
    }
  };

  return (
    <>
      <ButtonBase
        asChild={asChild}
        {...props}
        ref={triggerRef}
        type={type}
        data-slot="select-trigger"
        role="combobox"
        id={triggerId}
        title={label}
        disabled={unavailable}
        aria-autocomplete="none"
        aria-expanded={isOpen}
        aria-controls={isOpen ? listboxId : undefined}
        data-state={isOpen ? 'open' : 'closed'}
        onPointerDown={(event) => {
          onPointerDown?.(event);
          if (event.defaultPrevented) return;
          const gesture = gestureRef.current;
          if (unavailable || event.button !== 0 || event.ctrlKey) return;
          if (isOpen) {
            // A press on the trigger of an open list closes it. Its click must not open the list again.
            gesture.dismissedPress = true;
            dismiss();
            return;
          }
          gesture.dismissedPress = false;
          gesture.pressOpened = event.pointerType === 'mouse';
          if (gesture.pressOpened) {
            // A mouse opens on press, like a native select. Keep the focus that the list takes.
            event.preventDefault();
            setOpen(true);
          }
        }}
        onClick={(event) => {
          onClick?.(event);
          if (event.defaultPrevented) return;
          const gesture = gestureRef.current;
          // A click with `detail` 0 comes from a keyboard or an assistive tool, never from the press above.
          const isPressEnd = event.detail > 0 && (gesture.dismissedPress || gesture.pressOpened);
          gesture.dismissedPress = false;
          gesture.pressOpened = false;
          if (isPressEnd) return;
          if (isOpen) dismiss();
          else setOpen(true);
        }}
        onKeyDown={(event) => {
          onKeyDown?.(event);
          if (event.defaultPrevented) return;
          if (isOpen) {
            // The open list owns the keys, also before the focus reaches it.
            event.stopPropagation();
            if (event.key === 'Escape') {
              event.preventDefault();
              dismiss();
            }
            return;
          }
          if (!['ArrowDown', 'ArrowUp', 'Enter', ' '].includes(event.key)) return;
          event.preventDefault();
          setOpen(true);
        }}
        className={cn(selectVariants({ variant, size }), className)}
      >
        {asChild ? children : (
          <>
            <span className="min-w-0 truncate text-left">{content}</span>
            <DropdownChevronIcon className={cn('size-(--icon-row) shrink-0 text-dialog-hint transition-transform motion-reduce:transition-none', isOpen && 'rotate-180')} />
          </>
        )}
      </ButtonBase>
      {isOpen &&
        createPortal(
          <div
            ref={layerRef}
            role="presentation"
            className="fixed inset-0 z-[60] touch-none"
            onClick={(event) => {
              if (event.target === event.currentTarget) dismiss();
            }}
          >
            <div
              ref={listRef}
              id={listboxId}
              data-slot="select-content"
              role="listbox"
              tabIndex={-1}
              aria-label={props['aria-label']}
              aria-labelledby={props['aria-labelledby'] ?? (props['aria-label'] ? undefined : triggerId)}
              aria-multiselectable={multiple ? true : undefined}
              className={cn(dropdownSurface, 'absolute max-w-[min(24rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain transition-opacity starting:opacity-0 motion-reduce:transition-none')}
              onKeyDown={onListKeyDown}
            >
              {rows.map((row, index) => (
                <div
                  key={row.key}
                  data-slot="select-item"
                  role="option"
                  data-index={index}
                  tabIndex={row.disabled ? undefined : -1}
                  aria-selected={row.isChosen}
                  aria-disabled={row.disabled || undefined}
                  data-disabled={row.disabled ? '' : undefined}
                  onClick={(event) => commit(row, event.currentTarget)}
                  className={cn(dropdownRow, 'aria-selected:bg-accent aria-selected:text-accent-foreground data-[disabled]:pointer-events-none data-[disabled]:text-muted [&:not([data-disabled],[aria-selected=true])]:hover:text-accent-ink')}
                >
                  <span title={row.label} className="min-w-0 flex-1 truncate">{row.content}</span>
                </div>
              ))}
            </div>
          </div>,
          document.body,
        )}
    </>
  );
});
Select.displayName = 'Select';

function selectOptions({ value, options, placeholder, noneLabel }: {
  value: string | readonly string[];
  options: readonly SelectOption[];
  placeholder: string;
  noneLabel: string | undefined;
}) {
  const multiple = noneLabel !== undefined;
  const isChosen = (option: string) => (multiple ? value.includes(option) : option === value);
  const chosen = options.filter((option) => isChosen(option.value));
  const label = !multiple
    ? options.length === 0
      ? 'No options available'
      : (chosen[0]?.label ?? (value || placeholder))
    : value.length === 0
      ? noneLabel
      : chosen.length > 0
        ? chosen.map((option) => option.label).join(', ')
        : `${value.length} selected`;
  const rows: SelectRow[] = [
    ...(multiple ? [{ key: 'none', value: null, label: noneLabel, content: noneLabel, disabled: false, isChosen: value.length === 0 }] : []),
    ...options.map((option) => ({
      key: `option:${option.value}`,
      value: option.value,
      label: option.label,
      content: option.menuContent ?? option.content ?? option.label,
      disabled: option.disabled ?? false,
      isChosen: isChosen(option.value),
    })),
  ];
  return { label, content: multiple ? label : (chosen[0]?.content ?? label), rows };
}
