import { useState } from 'react';
import { logErrorCount } from '@/lib/app-log';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import type { ViewLogEntry } from '@/lib/wire.generated';
import { FullScreenIcon, LogIcon, MoreIcon } from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { Button } from '@/components/Button/Button';

/**
 * The ⋯ control of an app band: Log and Full screen, in a menu. Nothing when the
 * app has neither. The control counts the errors of the log.
 */
export function AppBandMenu({
  variant,
  log,
  title,
  isLogOpen,
  onToggleLog,
  onFullScreen,
}: {
  /** A pane header spaces bare icons; a title band gives each action a cell. */
  variant: 'outline' | 'band';
  log: readonly ViewLogEntry[] | undefined;
  title: string;
  isLogOpen: boolean;
  onToggleLog: () => void;
  onFullScreen?: () => void;
}) {
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const hasLog = log !== undefined && log.length > 0;
  if (!hasLog && !onFullScreen) return null;
  const errors = logErrorCount(log);
  const name = `More for ${title}${errors > 0 ? `, ${errors} log ${errors === 1 ? 'error' : 'errors'}` : ''}`;
  const pick = (act: () => void) => {
    setMenu(null);
    act();
  };
  return (
    <>
      {errors > 0 && (
        <span
          aria-hidden
          data-log-errors
          className="grid h-4 min-w-4 shrink-0 place-items-center self-center border border-err-edge bg-err-surface px-(--layout-hairline) face-app type-caption emphasis-strong rhythm-icon figures-table text-err-ink"
        >
          {errors > 99 ? '99+' : errors}
        </span>
      )}
      <Button
        variant={variant}
        size="icon"
        title={name}
        aria-label={name}
        aria-haspopup="dialog"
        aria-expanded={menu !== null}
        onClick={(event) => setMenu(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}
        data-app-log-button
      >
        <MoreIcon className="size-(--icon-row)" />
      </Button>
      {menu && (
        <DropdownMenu open onOpenChange={() => setMenu(null)}><DropdownMenuContent label={`${title} actions`} at={menu}>
          {hasLog && (
            <DropdownMenuItem
              title={isLogOpen ? 'Hide log' : 'Show log'}
              badge={errors > 0 ? `${errors} ${errors === 1 ? 'error' : 'errors'}` : undefined}
              icon={<LogIcon className="size-(--icon-row)" />}
              onSelect={() => pick(onToggleLog)}
            />
          )}
          {onFullScreen && (
            <DropdownMenuItem
              title="Full screen"
              icon={<FullScreenIcon className="size-(--icon-row)" />}
              onSelect={() => pick(onFullScreen)}
            />
          )}
        </DropdownMenuContent></DropdownMenu>
      )}
    </>
  );
}
