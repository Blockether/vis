import { useId, type ButtonHTMLAttributes, type HTMLAttributes, type ReactNode } from 'react';
import { ChevronIcon } from '../../components/icons';
import { Button } from '@/components/ui/button';
import { iconControlClass, settingsRowHeight } from '@/components/ui/classes';
import { ItemChoiceCell } from '@/components/ui/item';
import { IsNestedChoice } from '@/components/ui/item-context';
import { Text } from '@/components/ui/text';
import { cn } from '@/lib/utils';

// The settings chevron shares the selected fill of the adjacent engine cell.
const SETTINGS_CHOICE_DISCLOSURE_CLASS =
  `${settingsRowHeight} grid w-11 place-items-center transition-[background-color,color] duration-150 active:bg-accent-2 motion-reduce:transition-none mouse:w-10`;

// With no separate action, the full settings header is the fold target.
const SETTINGS_HEADER_CLASS =
  'w-full text-left transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none motion-reduce:transition-none';

// The settings choice list opens from the row that shows the current value.
const SETTINGS_DISCLOSURE_CLASS =
  'flex min-h-12 w-full min-w-0 items-center gap-3 px-3 py-2 text-left sm:px-4 transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent motion-reduce:transition-none mouse:min-h-10';

export function SettingsItemList({ className, ...props }: HTMLAttributes<HTMLDivElement>) {
  return <div className={cn('min-w-0 divide-y divide-edge', className)} {...props} />;
}

/** A compact engine row. Without selection, the whole row opens its actions. */
export function SettingsChoiceDisclosure({
  title,
  sub,
  isSelected = false,
  isOpen,
  controls,
  onSelect,
  onToggle,
}: {
  title: string;
  sub: string;
  isSelected?: boolean;
  isOpen: boolean;
  controls: string;
  onSelect?: () => void;
  onToggle: () => void;
}) {
  if (!onSelect) {
    return (
      <Button
        variant="plain"
        nativeClick
        aria-label={`${title} ${sub}`}
        aria-expanded={isOpen}
        aria-controls={controls}
        onClick={onToggle}
        className="grid w-full min-w-0 grid-cols-[minmax(0,1fr)_2.75rem] bg-input text-left text-white enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent mouse:grid-cols-[minmax(0,1fr)_2.5rem]"
      >
        <span className="flex min-w-0 items-center gap-3 px-3">
          <Text variant="option" ink="inherit" className="min-w-0 truncate">{title}</Text>
          <Text variant="meta" className="ml-auto min-w-0 truncate" aria-live="polite">{sub}</Text>
        </span>
        <span className={cn(SETTINGS_CHOICE_DISCLOSURE_CLASS, 'text-dialog-hint')}>
          <ChevronIcon open={isOpen} className="size-3 shrink-0" />
        </span>
      </Button>
    );
  }
  return (
    <div className="grid grid-cols-[minmax(0,1fr)_2.75rem] mouse:grid-cols-[minmax(0,1fr)_2.5rem]">
      <ItemChoiceCell
        title={title}
        sub={sub}
        aria-label={`${title} ${sub}`}
        selected={isSelected}
        isLeaf
        showSelectionMark={false}
        onClick={onSelect}
      />
      <Button
        variant="plain"
        nativeClick
        aria-label={`Settings for ${title}`}
        aria-expanded={isOpen}
        aria-controls={controls}
        onClick={onToggle}
        className={cn(
          iconControlClass,
          SETTINGS_CHOICE_DISCLOSURE_CLASS,
          isSelected ? 'bg-accent text-accent-foreground' : 'bg-input text-dialog-hint enabled:hover:text-white',
        )}
      >
        <ChevronIcon open={isOpen} className="size-3 shrink-0" />
      </Button>
    </div>
  );
}

/**
 * A NAMED CLUSTER OF SETTINGS CHOICES, distinct from its neighbouring clusters.
 *
 * Depth is DRAWN, never spent as empty space. A nested cluster used to indent its whole
 * body, so its rows stood a step in from the left while still reaching the right edge: a
 * pale gutter down one side that nothing closed at the bottom. Rows stay full-bleed because
 * the hairlines belong to the parent grid. The heading and, through `IsNestedChoice`, every
 * cell's content move one notch right while the rows remain full-width thumb targets.
 *
 * The heading stays on the panel's paper rather than becoming a filled band. Its lower
 * hairline separates the name from the controls, while the nested cluster's top rule, left
 * rail and full-width foot make every boundary explicit. Nested groups use the panel's structural ink.
 * A framed top-level group uses a soft grey border and heading separator instead.
 */
export function SettingsChoiceGroup({
  label,
  isNested = false,
  isFramed = false,
  children,
}: {
  label: string;
  isNested?: boolean;
  /** Give a top-level group a soft grey frame and a heading divider. */
  isFramed?: boolean;
  children: ReactNode;
}) {
  const headingId = useId();
  return (
    <section
      role="group"
      aria-labelledby={headingId}
      className={`min-w-0 ${
        isNested
          ? 'border-l border-t border-edge-strong bg-panel'
          : isFramed
            ? 'overflow-hidden rounded-lg border border-edge'
            : ''
      }`}
    >
      <header
        className={`flex min-h-6 items-center bg-panel pb-1.5 pt-3 ${
          isNested
            ? 'border-b border-edge-strong pl-6 pr-3'
            : isFramed
              ? 'border-b border-edge px-3'
              : 'px-3'
        }`}
      >
        <Text as="h4" variant="section" id={headingId}>
          {label}
        </Text>
      </header>
      <IsNestedChoice.Provider value={isNested}>{children}</IsNestedChoice.Provider>
      {isNested && <div className="h-px w-full bg-edge-strong" />}
    </section>
  );
}

/**
 * One centered row for a settings heading and its trailing control.
 *
 * THE BAND ENDS ON THE GUTTER. Its switch and disclosure chevron stop at
 * the same edge as the row chevrons below. An add mark keeps a 32px action
 * box for touch but uses `align="trailing"` to place its glyph over the
 * chevrons without narrowing long row names or their values.
 *
 * A disclosure makes the whole header the button. With an action as well, the fold
 * button lies under the whole band and the action stands above it, so a press on the
 * switch or add mark never folds the band. The chevron then follows the action.
 */
export function SettingsHeader({
  children,
  action,
  disclosure,
}: {
  children: ReactNode;
  action?: ReactNode;
  disclosure?: {
    isOpen: boolean;
    onToggle: () => void;
    label: string;
  } | null;
}) {
  const layout = 'flex min-h-11 min-w-0 items-center gap-3 px-3 py-1 sm:px-4 mouse:min-h-10';
  const content = (
    <>
      {children}
      {/* The band's full height keeps a switch's cell tall. Switches and bare
          chevrons end on the gutter; icon actions move their glyphs onto the
          chevron rail while retaining the full touch box. */}
      <span className="-my-1 flex shrink-0 items-center justify-end self-stretch empty:hidden">
        {disclosure ? <ChevronIcon open={disclosure.isOpen} className="size-3" /> : action}
      </span>
    </>
  );
  if (disclosure && action) {
    return (
      <div className={cn(layout, 'relative')}>
        <Button
          variant="plain"
          nativeClick
          // The fold target sits below the separate action in a settings header.
          className="peer absolute inset-0 focus-visible:bg-hover focus-visible:outline-none"
          aria-label={disclosure.label}
          aria-expanded={disclosure.isOpen}
          onClick={disclosure.onToggle}
        />
        <span className="pointer-events-none flex min-w-0 flex-auto items-center transition-colors duration-150 peer-hover:text-accent-ink motion-reduce:transition-none">
          {children}
        </span>
        <span className="relative -my-1 flex shrink-0 items-center justify-end self-stretch">{action}</span>
        <span className="pointer-events-none flex shrink-0 items-center transition-colors duration-150 peer-hover:text-accent-ink motion-reduce:transition-none">
          <ChevronIcon open={disclosure.isOpen} className="size-3" />
        </span>
      </div>
    );
  }
  return disclosure ? (
    <Button
      variant="plain"
      nativeClick
      aria-label={disclosure.label}
      aria-expanded={disclosure.isOpen}
      onClick={disclosure.onToggle}
      className={cn(SETTINGS_HEADER_CLASS, layout)}
    >
      {content}
    </Button>
  ) : (
    <div className={layout}>{content}</div>
  );
}

/**
 * A SETTINGS DIRECTION THAT OPENS its concrete choices.
 *
 * The row keeps the setting name and current value visible while closed, and the one
 * trailing chevron names the hidden list. It is a whole-row target because ASR and TTS
 * are destinations, not tiny icon actions beside inert copy.
 */
export function SettingsDisclosure({
  label,
  value,
  isOpen,
  className,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  label: string;
  value: string;
  isOpen: boolean;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      className={cn(SETTINGS_DISCLOSURE_CLASS, className)}
      aria-expanded={isOpen}
      {...props}
    >
      <span className="min-w-0 flex-1">
        <Text variant="label" ink="inherit" className="block">
          {label}
        </Text>
        <Text variant="meta" className="block truncate">
          {value}
        </Text>
      </span>
      <ChevronIcon open={isOpen} className="size-3 shrink-0 text-dialog-hint" />
    </Button>
  );
}
