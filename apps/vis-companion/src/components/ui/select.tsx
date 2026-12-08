import {
  forwardRef,
  useId,
  useImperativeHandle,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type KeyboardEvent,
} from 'react';
import { createPortal } from 'react-dom';
import { useBackLayer } from '../../lib/edge-back';
import { CheckIcon, ChevronIcon } from '../icons';
import { showOption, useAnchoredLayer } from './use-anchored-layer';

/** The tallest an open list grows, in CSS pixels, before it scrolls inside itself. */
const SELECT_LIST_HEIGHT = 320;

/** One row of an open list. A `null` value is the filter's none row, which clears every choice. */
type SelectRow = { key: string; value: string | null; label: string; disabled: boolean; isChosen: boolean };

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
 * Given `values` instead of `value`, it is a filter that holds any number of choices:
 * Enter, Space or a tap toggles one and the list stays open for the next, and the
 * `noneLabel` row at the top clears them all and closes it.
 */
export const Select = forwardRef<
  HTMLButtonElement,
  Pick<
    ButtonHTMLAttributes<HTMLButtonElement>,
    'id' | 'aria-label' | 'aria-labelledby' | 'aria-describedby' | 'aria-busy' | 'disabled' | 'className'
  > & {
    options: readonly { value: string; label: string; disabled?: boolean }[];
  } & (
      | {
          value: string;
          onValueChange: (value: string) => void;
          /** What the trigger says while the value names no option. */
          placeholder?: string;
          values?: never;
          onValuesChange?: never;
          noneLabel?: never;
        }
      | {
          values: readonly string[];
          onValuesChange: (values: string[]) => void;
          /** What the trigger says while nothing is chosen, and the row that clears the choices. */
          noneLabel: string;
          value?: never;
          onValueChange?: never;
          placeholder?: never;
        }
    )
>(function Select(
  {
    value,
    onValueChange,
    values,
    onValuesChange,
    noneLabel = '',
    placeholder = '',
    options,
    disabled = false,
    className = '',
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
  const isChosen = (option: string) => (values ? values.includes(option) : option === value);
  const chosen = options.filter((option) => isChosen(option.value));
  const label = !values
    ? options.length === 0
      ? 'No options available'
      : (chosen[0]?.label ?? (value || placeholder))
    : values.length === 0
      ? noneLabel
      : chosen.length > 0
        ? chosen.map((option) => option.label).join(', ')
        : `${values.length} selected`;
  const rows: SelectRow[] = [
    ...(values ? [{ key: 'none', value: null, label: noneLabel, disabled: false, isChosen: values.length === 0 }] : []),
    ...options.map((option) => ({
      key: `option:${option.value}`,
      value: option.value,
      label: option.label,
      disabled: option.disabled ?? false,
      isChosen: isChosen(option.value),
    })),
  ];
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
    if (values && row.value !== null) {
      const option = row.value;
      onValuesChange?.(values.includes(option) ? values.filter((entry) => entry !== option) : [...values, option]);
      element.focus({ preventScroll: true });
      return;
    }
    if (values) onValuesChange?.([]);
    else if (row.value !== null && row.value !== value) onValueChange?.(row.value);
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
      <button
        {...props}
        ref={triggerRef}
        type="button"
        role="combobox"
        id={triggerId}
        title={label}
        disabled={unavailable}
        aria-autocomplete="none"
        aria-expanded={isOpen}
        aria-controls={isOpen ? listboxId : undefined}
        data-state={isOpen ? 'open' : 'closed'}
        onPointerDown={(event) => {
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
        className={`relative inline-flex h-8 min-w-11 max-w-full items-center justify-between gap-2 self-center rounded-none border border-field-edge bg-input px-2.5 font-mono text-ui text-white after:absolute after:inset-x-0 after:-inset-y-1.5 sm:px-3 after:content-[''] enabled:hover:text-accent-ink focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:text-muted data-[state=open]:border-accent mouse:h-7 mouse:after:content-none ${className}`}
      >
        <span className="min-w-0 truncate text-left">{label}</span>
        <ChevronIcon open className={`size-3 shrink-0 ${isOpen ? 'rotate-180' : ''}`} />
      </button>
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
              role="listbox"
              tabIndex={-1}
              aria-label={props['aria-label']}
              aria-labelledby={props['aria-labelledby'] ?? (props['aria-label'] ? undefined : triggerId)}
              aria-multiselectable={values ? true : undefined}
              className="absolute max-w-[min(24rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel font-mono text-ui text-white shadow-float"
              onKeyDown={onListKeyDown}
            >
              {rows.map((row, index) => (
                <div
                  key={row.key}
                  role="option"
                  data-index={index}
                  tabIndex={row.disabled ? undefined : -1}
                  aria-selected={row.isChosen}
                  aria-disabled={row.disabled || undefined}
                  data-disabled={row.disabled ? '' : undefined}
                  onClick={(event) => commit(row, event.currentTarget)}
                  className="flex min-h-11 select-none items-center gap-2 border-b border-edge px-2.5 py-1.5 outline-none last:border-b-0 aria-selected:bg-panel-2 data-[disabled]:pointer-events-none data-[disabled]:text-muted [&:not([data-disabled])]:hover:text-accent-ink focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent mouse:min-h-7"
                >
                  <span className="min-w-0 flex-1 break-words">{row.label}</span>
                  <span aria-hidden="true" className="ml-auto flex size-3 shrink-0 items-center justify-center">
                    {row.isChosen && <CheckIcon className="size-3" />}
                  </span>
                </div>
              ))}
            </div>
          </div>,
          document.body,
        )}
    </>
  );
});
