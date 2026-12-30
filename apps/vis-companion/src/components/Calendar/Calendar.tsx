/**
 * The app's own calendar: a month grid, a time field and the field that opens both.
 *
 * A native date picker draws another control on each platform, in the platform's type,
 * line height and palette. These parts keep the app's face: the mono type, square
 * corners and day rows of one fixed height.
 *
 * A day is a `YYYY-MM-DD` string in the calendar of this device. A moment is the
 * `YYYY-MM-DDTHH:mm` value that a `datetime-local` input gives. Day arithmetic runs in
 * UTC, so a daylight-saving change never moves a day.
 */
import { useId, useLayoutEffect, useRef, useState, type AriaAttributes, type KeyboardEvent, type RefObject } from 'react';
import { createPortal } from 'react-dom';
import { useBackLayer } from '@/lib/edge-back';
import { HUMAN_INPUT_DATETIME_FORMS } from '@/lib/human-input';
import type { ViewDatetimeMode } from '@/lib/wire.generated';
import { CalendarIcon, ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { useAnchoredLayer } from '@/lib/ui/use-anchored-layer';
import { cn } from '@/lib/utils';
import { pad, localDay } from './calendar-day';

/** Use the platform picker for forms with native date, time or local datetime bounds. */
export function NativeDateTimeField({ mode, onValueChange, ...props }: AriaAttributes & {
  id?: string;
  mode: ViewDatetimeMode;
  className?: string;
  value: string;
  min?: string;
  max?: string;
  disabled?: boolean;
  onValueChange: (value: string) => void;
}) {
  return (
    <Input
      {...props}
      type={mode === 'datetime' ? 'datetime-local' : mode}
      onChange={event => onValueChange(event.target.value.slice(0, HUMAN_INPUT_DATETIME_FORMS[mode].length))}
    />
  );
}

// Each day fills its cell and keeps the focus ring inside it.
const CALENDAR_DAY_CLASS =
  'relative grid h-(--layout-calendar-day) place-items-center type-calendar figures-table outline-none transition-colors focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset motion-reduce:transition-none';

// The date and time field keeps its frame marked while the panel is open.
const DATE_TIME_TRIGGER_CLASS =
  "relative flex h-(--layout-control-height) w-full min-w-0 items-center gap-(--layout-gap) rounded-none border border-field-edge bg-input px-(--layout-control) text-left face-app type-ui text-white after:absolute after:inset-x-0 after:-inset-y-1.5 after:content-[''] enabled:hover:text-accent-ink focus-visible:border-accent-edge focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-accent-edge disabled:text-muted data-[state=open]:border-accent sm:px-(--layout-md) mouse:after:content-none";

// Center two digits in a fixed box with no side padding.
const TIME_SEGMENT_CLASS =
  'h-(--layout-control-height) w-9 rounded-none border border-field-edge bg-input text-center face-app type-calendar figures-table text-white transition-[border-color,box-shadow] focus:border-accent-edge focus:outline-none focus:ring-(length:--focus-thin-width) focus:ring-accent-edge disabled:text-muted motion-reduce:transition-none';

const DAY_MS = 86_400_000;

/** The tallest that the open panel grows before it scrolls inside itself, in CSS pixels. */
const PANEL_HEIGHT = 480;

/** A `YYYY-MM-DD` day as epoch ms at UTC midnight, or NaN. */
function dayMillis(day: string): number {
  const match = /^(\d{4})-(\d{2})-(\d{2})$/.exec(day);
  return match ? Date.UTC(+match[1], +match[2] - 1, +match[3]) : Number.NaN;
}

/** The UTC day of epoch ms. */
function utcDay(millis: number): string {
  const date = new Date(millis);
  return `${date.getUTCFullYear()}-${pad(date.getUTCMonth() + 1)}-${pad(date.getUTCDate())}`;
}

const addDays = (day: string, count: number) => utcDay(dayMillis(day) + count * DAY_MS);

/** The same day `count` months away, or the last day of a shorter month. */
function addMonths(day: string, count: number): string {
  const date = new Date(dayMillis(day));
  const year = date.getUTCFullYear();
  const month = date.getUTCMonth() + count;
  const last = new Date(Date.UTC(year, month + 1, 0)).getUTCDate();
  return utcDay(Date.UTC(year, month, Math.min(date.getUTCDate(), last)));
}

const monthOf = (day: string) => day.slice(0, 7);

/** The column of a day in a week that starts on Monday: 0 for Monday, 6 for Sunday. */
const weekday = (day: string) => (new Date(dayMillis(day)).getUTCDay() + 6) % 7;

/**
 * The weeks of a month, Monday first. A cell before the first day or after the last day
 * is an empty string: the grid shows the days of one month only.
 */
function monthWeeks(month: string): string[][] {
  const first = `${month}-01`;
  const lead = weekday(first);
  const length = new Date(dayMillis(addMonths(first, 1)) - DAY_MS).getUTCDate();
  const cells = [
    ...Array.from({ length: lead }, () => ''),
    ...Array.from({ length }, (_, index) => `${month}-${pad(index + 1)}`),
  ];
  while (cells.length % 7 !== 0) cells.push('');
  return Array.from({ length: cells.length / 7 }, (_, week) => cells.slice(week * 7, week * 7 + 7));
}

// Each list renders many labels on each render. Build each format once, in the device locale.
const formats = new Map<string, Intl.DateTimeFormat>();

function format(key: string, options: Intl.DateTimeFormatOptions): Intl.DateTimeFormat {
  let found = formats.get(key);
  if (!found) {
    found = new Intl.DateTimeFormat(undefined, { ...options, timeZone: 'UTC' });
    formats.set(key, found);
  }
  return found;
}

const monthTitle = (month: string) =>
  format('month', { month: 'long', year: 'numeric' }).format(dayMillis(`${month}-01`));

const dayName = (day: string) =>
  format('day', { weekday: 'long', day: 'numeric', month: 'long', year: 'numeric' }).format(dayMillis(day));

const dayLabel = (day: string) =>
  format('label', { weekday: 'short', day: 'numeric', month: 'short', year: 'numeric' }).format(dayMillis(day));

/** The column heads, Monday first: a two-letter head and the full name for assistive tools. */
const WEEKDAYS = Array.from({ length: 7 }, (_, index) => {
  // 1 January 2024 is a Monday.
  const millis = Date.UTC(2024, 0, 1 + index);
  return {
    short: format('weekday', { weekday: 'short' }).format(millis).slice(0, 2),
    long: format('weekday-long', { weekday: 'long' }).format(millis),
  };
});

/** The day and the time of a `YYYY-MM-DDTHH:mm` moment. An unreadable value has no day. */
function splitMoment(value: string): { day: string; hour: number; minute: number } {
  const match = /^(\d{4}-\d{2}-\d{2})T(\d{2}):(\d{2})/.exec(value);
  return match && !Number.isNaN(dayMillis(match[1]))
    ? { day: match[1], hour: Math.min(+match[2], 23), minute: Math.min(+match[3], 59) }
    : { day: '', hour: 9, minute: 0 };
}

/**
 * One month as a grid of days. A press or Enter chooses a day; the arrows move a day
 * or a week, Home and End go to the ends of the week, and Page Up and Page Down move a
 * month (a year with Shift). Days before `min` show but cannot be chosen.
 */
export function Calendar({
  value,
  onValueChange,
  today,
  min,
}: {
  /** The chosen `YYYY-MM-DD` day, or an empty string. */
  value: string;
  onValueChange: (day: string) => void;
  /** Today on the reader's clock. A fixture gives a fixed day. */
  today: string;
  /** The first day that can be chosen. */
  min?: string;
}) {
  const [focus, setFocus] = useState(value || today);
  const [seenValue, setSeenValue] = useState(value);
  // A new value from outside shows its own month.
  if (value !== seenValue) {
    setSeenValue(value);
    if (value) setFocus(value);
  }
  const month = monthOf(focus);
  const weeks = monthWeeks(month);
  const titleId = useId();
  const gridRef = useRef<HTMLDivElement>(null);
  // Only a move from the keyboard takes the focus with it. A press on an arrow keeps its own.
  const movedRef = useRef(false);

  useLayoutEffect(() => {
    if (!movedRef.current) return;
    movedRef.current = false;
    gridRef.current?.querySelector<HTMLElement>(`[data-day="${focus}"]`)?.focus({ preventScroll: true });
  }, [focus]);

  const isBefore = (day: string) => min !== undefined && day < min;
  const move = (day: string) => {
    movedRef.current = true;
    setFocus(day);
  };
  const choose = (day: string) => {
    if (isBefore(day)) return;
    setFocus(day);
    onValueChange(day);
  };

  const onGridKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    const years = event.shiftKey ? 12 : 1;
    const steps: Record<string, () => string> = {
      ArrowLeft: () => addDays(focus, -1),
      ArrowRight: () => addDays(focus, 1),
      ArrowUp: () => addDays(focus, -7),
      ArrowDown: () => addDays(focus, 7),
      Home: () => addDays(focus, -weekday(focus)),
      End: () => addDays(focus, 6 - weekday(focus)),
      PageUp: () => addMonths(focus, -years),
      PageDown: () => addMonths(focus, years),
    };
    const step = steps[event.key];
    if (!step) return;
    event.preventDefault();
    event.stopPropagation();
    move(step());
  };

  return (
    <div className="flex select-none flex-col face-app text-white">
      <div className="flex items-center gap-(--layout-xs) pb-(--layout-xs)">
        <span id={titleId} aria-live="polite" className="min-w-0 flex-1 truncate pl-(--layout-compact) type-title emphasis-strong">
          {monthTitle(month)}
        </span>
        {month !== monthOf(today) && (
          <Button variant="calendar-nav" className="px-(--layout-compact) type-control-caption emphasis-strong casing-heading" onClick={() => move(today)}>
            Today
          </Button>
        )}
        <Button
          variant="calendar-nav"
          aria-label="Previous month"
          onClick={() => setFocus(addMonths(focus, -1))}
        >
          <ChevronIcon back className="size-(--icon-action)" />
        </Button>
        <Button variant="calendar-nav" aria-label="Next month" onClick={() => setFocus(addMonths(focus, 1))}>
          <ChevronIcon className="size-(--icon-action)" />
        </Button>
      </div>
      <div ref={gridRef} role="grid" aria-labelledby={titleId} onKeyDown={onGridKeyDown}>
        <div role="row" className="grid grid-cols-7">
          {WEEKDAYS.map((name) => (
            <span
              key={name.long}
              role="columnheader"
              aria-label={name.long}
              className="grid h-7 place-items-center type-control-caption emphasis-strong casing-heading text-dialog-hint mouse:h-6"
            >
              {name.short}
            </span>
          ))}
        </div>
        {weeks.map((days) => (
          <div key={days.find(Boolean)} role="row" className="grid grid-cols-7">
            {days.map((day, column) => {
              if (!day) return <span key={column} role="gridcell" aria-label="Outside this month" className="h-(--layout-calendar-day)" />;
              const isChosen = day === value;
              const isToday = day === today;
              const isUnavailable = isBefore(day);
              const dayFace = isChosen
                ? 'bg-accent text-accent-foreground'
                : isUnavailable
                  ? 'text-muted opacity-(--disabled-item-opacity)'
                  : isToday
                    ? 'text-accent-ink'
                    : 'text-white hover:text-accent-ink';
              return (
                <span key={day} role="gridcell" aria-selected={isChosen} className="grid">
                  <Button
                    variant="plain"
                    nativeClick
                    data-day={day}
                    tabIndex={day === focus ? 0 : -1}
                    aria-label={dayName(day)}
                    aria-current={isToday ? 'date' : undefined}
                    aria-disabled={isUnavailable || undefined}
                    onClick={() => choose(day)}
                    className={cn(CALENDAR_DAY_CLASS, isChosen ? 'focus-visible:ring-accent-foreground' : 'focus-visible:ring-accent-edge', dayFace)}
                  >
                    {Number(day.slice(8))}
                    {isToday && !isChosen && <span aria-hidden className="absolute bottom-1 left-1/2 size-1 -translate-x-1/2 bg-accent" />}
                  </Button>
                </span>
              );
            })}
          </div>
        ))}
      </div>
    </div>
  );
}

/** One two-digit part of a time: type the digits, or step it with the arrows. */
function TimeSegment({
  label,
  value,
  max,
  disabled,
  inputRef,
  nextRef,
  onValueChange,
  onDone,
}: {
  label: string;
  value: number;
  max: number;
  disabled: boolean;
  inputRef?: RefObject<HTMLInputElement | null>;
  /** The segment that takes the focus when this one is full. */
  nextRef?: RefObject<HTMLInputElement | null>;
  onValueChange: (value: number) => void;
  onDone?: () => void;
}) {
  // The digits that the reader types. `null` shows the value itself.
  const [typed, setTyped] = useState<string | null>(null);
  const set = (next: number) => {
    setTyped(null);
    onValueChange(next);
  };
  const onKeyDown = (event: KeyboardEvent<HTMLInputElement>) => {
    const steps: Record<string, number> = {
      ArrowUp: value + 1,
      ArrowDown: value - 1,
      PageUp: value + 10,
      PageDown: value - 10,
      Home: 0,
      End: max,
    };
    const step = steps[event.key];
    if (step !== undefined) {
      event.preventDefault();
      event.stopPropagation();
      set((step + max + 1) % (max + 1));
    } else if (event.key === 'Enter') {
      event.preventDefault();
      onDone?.();
    }
  };
  return (
    <Input
      ref={inputRef}
      size="none"
      className="contents before:content-none after:content-none"
      inputClassName={TIME_SEGMENT_CLASS}
      type="text"
      role="spinbutton"
      inputMode="numeric"
      autoComplete="off"
      enterKeyHint="done"
      aria-label={label}
      aria-valuemin={0}
      aria-valuemax={max}
      aria-valuenow={value}
      aria-valuetext={pad(value)}
      disabled={disabled}
      value={typed ?? pad(value)}
      onFocus={(event) => {
        setTyped(null);
        event.currentTarget.select();
      }}
      onBlur={() => setTyped(null)}
      onKeyDown={onKeyDown}
      onChange={(event) => {
        // Read the typed digits, not the whole text: the caret can sit anywhere in it.
        const input = event.nativeEvent as InputEvent;
        if (input.inputType?.startsWith('delete')) {
          setTyped('');
          return;
        }
        const added = (input.data ?? event.target.value).replace(/\D/g, '');
        if (added === '') return;
        // A new entry starts after a full one, as in a native time field.
        const kept = typed === null || typed.length >= 2 ? '' : typed;
        let digits = `${kept}${added}`.slice(-2);
        if (Number(digits) > max) digits = added.slice(-1);
        setTyped(digits);
        onValueChange(Number(digits));
        // A full segment, or a digit that no second digit can follow, moves on.
        if (digits.length === 2 || Number(digits) * 10 > max) nextRef?.current?.focus();
      }}
    />
  );
}

/** A 24-hour time as two segments, hours and minutes. */
export function TimeField({
  hour,
  minute,
  onTimeChange,
  onDone,
  disabled = false,
}: {
  hour: number;
  minute: number;
  onTimeChange: (hour: number, minute: number) => void;
  /** Enter in a segment. */
  onDone?: () => void;
  disabled?: boolean;
}) {
  const minuteRef = useRef<HTMLInputElement>(null);
  return (
    <span role="group" aria-label="Time" className="inline-flex items-center gap-(--layout-xs) face-app type-body text-dialog-hint">
      <TimeSegment
        label="Hours"
        value={hour}
        max={23}
        disabled={disabled}
        nextRef={minuteRef}
        onValueChange={(next) => onTimeChange(next, minute)}
        onDone={onDone}
      />
      <span aria-hidden="true">:</span>
      <TimeSegment
        label="Minutes"
        value={minute}
        max={59}
        disabled={disabled}
        inputRef={minuteRef}
        onValueChange={(next) => onTimeChange(hour, next)}
        onDone={onDone}
      />
    </span>
  );
}

/** Every control in the panel that Tab can reach, in order. */
const tabStops = (panel: HTMLElement) => [
  ...panel.querySelectorAll<HTMLElement>('button:not([tabindex="-1"]):not(:disabled), input:not(:disabled)'),
];

/**
 * A date and a time in one field. The field shows the moment; a press opens a calendar
 * and a time field beside it. A change commits at once, so Done, Escape or a press
 * outside only closes the panel. The value is a `YYYY-MM-DDTHH:mm` moment.
 */
export function DateTimeField({
  value,
  onValueChange,
  today: fixedToday,
  isFutureOnly = false,
  disabled = false,
  id,
  'aria-label': label,
}: {
  value: string;
  onValueChange: (value: string) => void;
  /** A fixed today for a fixture. Without it, the field reads the device clock when it opens. */
  today?: string;
  /** Days before today cannot be chosen. */
  isFutureOnly?: boolean;
  disabled?: boolean;
  id?: string;
  'aria-label'?: string;
}) {
  const [open, setOpen] = useState(false);
  const [today, setToday] = useState(fixedToday ?? '');
  const triggerRef = useRef<HTMLButtonElement>(null);
  const layerRef = useRef<HTMLDivElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  // Only a close that the reader asked for gives the focus back to the field.
  const returnFocusRef = useRef(false);
  const panelId = useId();
  const { day, hour, minute } = splitMoment(value);
  const isOpen = open && !disabled;

  const dismiss = () => {
    returnFocusRef.current = true;
    setOpen(false);
  };
  const commit = (nextDay: string, nextHour: number, nextMinute: number) =>
    onValueChange(`${nextDay}T${pad(nextHour)}:${pad(nextMinute)}`);

  // The phone's back closes the open panel before the screen under it.
  useBackLayer(isOpen ? dismiss : null);
  useAnchoredLayer({
    isOpen,
    layerRef,
    panelRef,
    triggerRef,
    maxHeight: PANEL_HEIGHT,
    isTriggerWide: false,
    onOpen: (panel) => panel.querySelector<HTMLElement>('[data-day][tabindex="0"]')?.focus({ preventScroll: true }),
    onOutsidePress: () => setOpen(false),
    onClose: (trigger) => {
      if (!returnFocusRef.current) return;
      returnFocusRef.current = false;
      trigger.focus({ preventScroll: true });
    },
  });

  const onPanelKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    // Do not let the surrounding dialog read a key of the open panel.
    event.stopPropagation();
    if (event.key === 'Escape') {
      event.preventDefault();
      dismiss();
    } else if (event.key === 'Tab') {
      // Keep Tab inside the panel, as in a dialog.
      const stops = tabStops(event.currentTarget);
      const at = stops.indexOf(event.target as HTMLElement);
      const next = event.shiftKey ? (at <= 0 ? stops.length - 1 : at - 1) : (at + 1) % stops.length;
      event.preventDefault();
      stops[next]?.focus();
    }
  };

  return (
    <>
      <Button
        ref={triggerRef}
        id={id}
        variant="plain"
        nativeClick
        className={DATE_TIME_TRIGGER_CLASS}
        data-date-picker
        aria-label={label}
        aria-haspopup="dialog"
        aria-expanded={isOpen}
        aria-controls={isOpen ? panelId : undefined}
        data-state={isOpen ? 'open' : 'closed'}
        disabled={disabled}
        onClick={() => {
          if (isOpen) {
            dismiss();
            return;
          }
          setToday(fixedToday ?? localDay(Date.now()));
          setOpen(true);
        }}
      >
        <CalendarIcon className="size-(--icon-row) shrink-0 text-dialog-hint" />
        <span className={`min-w-0 flex-1 truncate ${day ? '' : 'text-dialog-hint'}`}>
          {day ? (
            <>
              {dayLabel(day)}
              <span className="px-(--layout-compact) text-dialog-hint">·</span>
              <span className="figures-table">
                {pad(hour)}:{pad(minute)}
              </span>
            </>
          ) : (
            'Choose a date and time'
          )}
        </span>
        <ChevronIcon open className={`size-(--icon-mark) shrink-0 ${isOpen ? 'rotate-180' : ''}`} />
      </Button>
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
              ref={panelRef}
              id={panelId}
              data-shadow="popover"
              role="dialog"
              aria-label={label ?? 'Choose a date and time'}
              className="absolute w-[18.5rem] max-w-[calc(100vw-1.5rem)] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel p-(--layout-sm) shadow-float mouse:w-[16.5rem]"
              onKeyDown={onPanelKeyDown}
            >
              <Calendar
                value={day}
                today={today}
                min={isFutureOnly ? today : undefined}
                onValueChange={(next) => commit(next, hour, minute)}
              />
              <div className="mt-(--layout-sm) flex items-center gap-(--layout-gap) border-t border-edge pt-(--layout-sm)">
                <span className="pl-(--layout-compact) face-app type-control-caption emphasis-strong casing-heading text-dialog-hint">Time</span>
                <TimeField
                  hour={hour}
                  minute={minute}
                  onTimeChange={(nextHour, nextMinute) => commit(day || today, nextHour, nextMinute)}
                  onDone={dismiss}
                />
                <span className="flex-1" />
                <Button variant="default" size="sm" onClick={dismiss}>
                  Done
                </Button>
              </div>
            </div>
          </div>,
          document.body,
        )}
    </>
  );
}
