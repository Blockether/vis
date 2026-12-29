import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import { useId, type ButtonHTMLAttributes, type HTMLAttributes, type ReactNode } from 'react';
import { ChevronIcon } from '../../components/icons';
import { Button } from '@/components/ui/button';
import { iconControlClass } from '@/components/ui/classes';
import { ItemChoiceCell } from '@/components/ui/item';
import { IsNestedChoice } from '@/components/ui/item-context';
import { Text } from '@/components/ui/text';
import { cn } from '@/lib/utils';

const SETTINGS_CHOICE_DISCLOSURE_CLASS =
  `min-h-(--layout-row) grid w-full place-items-center transition-colors motion-reduce:transition-none`;

// With no separate action, the full settings header is the fold target.
const SETTINGS_HEADER_CLASS =
  'w-full text-left transition-colors enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none';

// The settings choice list opens from the row that shows the current value.
const SETTINGS_DISCLOSURE_CLASS =
  'flex min-h-(--layout-row) w-full min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter) text-left transition-colors enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none';

export function SettingsItemList({ className, ...props }: HTMLAttributes<HTMLDivElement>) {
  return <div className={cn('min-w-0', className)} {...props} />;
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
        className="grid w-full min-w-0 grid-cols-[minmax(0,1fr)_2.5rem] text-left text-white enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge sm:grid-cols-[minmax(0,1fr)_3rem]"
      >
        <span className="flex min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter)">
          <Text variant="option" ink="inherit" className="min-w-0 truncate">{title}</Text>
          <Text variant="setting-value" className="ml-auto min-w-0 truncate" aria-live="polite">{sub}</Text>
        </span>
        <span className={cn(SETTINGS_CHOICE_DISCLOSURE_CLASS, 'text-dialog-hint')}>
          <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--vis-icon-row) shrink-0" />
        </span>
      </Button>
    );
  }
  return (
    <div className="grid grid-cols-[minmax(0,1fr)_2.5rem] sm:grid-cols-[minmax(0,1fr)_3rem]">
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
          isSelected ? 'text-accent-ink enabled:hover:text-white' : 'text-dialog-hint enabled:hover:text-accent-ink',
        )}
      >
        <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--vis-icon-action) shrink-0" />
      </Button>
    </div>
  );
}

export function SettingsChoiceGroup({
  label,
  status,
  isNested = false,
  children,
}: {
  label: string;
  status?: SaveStatus;
  isNested?: boolean;
  children: ReactNode;
}) {
  const headingId = useId();
  return (
    <section
      role="group"
      aria-labelledby={headingId}
      className="min-w-0"
    >
      <header className={cn('flex min-h-(--layout-row) items-center px-(--layout-gutter)', isNested && 'pl-(--layout-nested)')}>
        <Text as="h4" variant="section" id={headingId}>
          {label}
        </Text>
        <SaveIndicator label={label} status={status} />
      </header>
      <IsNestedChoice.Provider value={isNested}>{children}</IsNestedChoice.Provider>
    </section>
  );
}

/**
 * One centered row for a settings heading and its trailing control.
 *
 * Action icons end at the same inset as switches and row chevrons.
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
  const layout = 'flex min-h-(--layout-row) min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter)';
  const content = (
    <>
      {children}
      {/* The band's full height keeps a switch's cell tall. Switches and bare
          chevrons end on the gutter; icon actions move their glyphs onto the
          chevron rail while retaining the full touch box. */}
      <span className="-my-(--layout-xs) flex shrink-0 items-center justify-end self-stretch empty:hidden">
        {disclosure ? <ChevronIcon open={disclosure.isOpen} className="mx-(--layout-pixel) size-(--vis-icon-row)" /> : action}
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
          className="peer absolute inset-0 focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge"
          aria-label={disclosure.label}
          aria-expanded={disclosure.isOpen}
          onClick={disclosure.onToggle}
        />
        <span className="pointer-events-none flex min-w-0 flex-auto items-center transition-colors peer-hover:text-accent-ink motion-reduce:transition-none">
          {children}
        </span>
        <span className="relative -my-(--layout-xs) flex shrink-0 items-center justify-end self-stretch">{action}</span>
        <span className="pointer-events-none flex shrink-0 items-center transition-colors peer-hover:text-accent-ink motion-reduce:transition-none">
          <ChevronIcon open={disclosure.isOpen} className="mx-(--layout-pixel) size-(--vis-icon-row)" />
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

export function SettingsDisclosure({
  status,
  icon,
  label,
  value,
  isOpen,
  className,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  status?: SaveStatus;
  icon: ReactNode;
  label: string;
  value: string;
  isOpen: boolean;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      className={cn(SETTINGS_DISCLOSURE_CLASS, className)}
      aria-label={`${label} ${value}`}
      aria-expanded={isOpen}
      {...props}
    >
      <span className="mr-(--layout-hairline) shrink-0 text-dialog-hint">{icon}</span>
      <span className="flex min-w-0 flex-1 items-center justify-between gap-(--layout-gap)">
        <Text variant="label" ink="inherit" className="block">
          {label}<SaveIndicator status={status} label={label} />
        </Text>
        <Text variant="setting-value" className="block truncate">
          {value}
        </Text>
      </span>
      <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--vis-icon-row) shrink-0 text-dialog-hint" />
    </Button>
  );
}

export function SettingsGroup({ title, children }: { title: string; children: ReactNode }) {
  return (
    <section aria-label={title}>
      <Text as="h3" variant="group" className="flex min-h-(--layout-row) items-center px-(--layout-gutter)">{title}</Text>
      {children}
    </section>
  );
}

function modelCount(count: number | undefined, failed: boolean) {
  if (failed) return 'Unavailable';
  if (count === undefined) return 'Checking…';
  return count === 1 ? '1 model' : `${count} models`;
}

export function ModelDisclosure({ count, failed, ...props }: Omit<Parameters<typeof SettingsDisclosure>[0], 'value'> & {
  count?: number;
  failed: boolean;
}) {
  return <SettingsDisclosure {...props} value={modelCount(count, failed)} />;
}
