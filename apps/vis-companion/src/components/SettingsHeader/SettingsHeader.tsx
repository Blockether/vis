import { type ReactNode } from 'react';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';

// With no separate action, the full settings header is the fold target.
const SETTINGS_HEADER_CLASS =
  'w-full text-left transition-colors enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none';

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
        {disclosure ? <ChevronIcon open={disclosure.isOpen} className="mx-(--layout-pixel) size-(--icon-row)" /> : action}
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
          className="peer absolute inset-0 focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge"
          aria-label={disclosure.label}
          aria-expanded={disclosure.isOpen}
          onClick={disclosure.onToggle}
        />
        <span className="pointer-events-none flex min-w-0 flex-auto items-center transition-colors peer-hover:text-accent-ink motion-reduce:transition-none">
          {children}
        </span>
        <span className="relative -my-(--layout-xs) flex shrink-0 items-center justify-end self-stretch">{action}</span>
        <span className="pointer-events-none flex shrink-0 items-center transition-colors peer-hover:text-accent-ink motion-reduce:transition-none">
          <ChevronIcon open={disclosure.isOpen} className="mx-(--layout-pixel) size-(--icon-row)" />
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
