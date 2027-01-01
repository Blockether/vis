import { useRef, useState } from 'react';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { EditableNameField } from '@/components/EditableName/EditableName';

/**
 * Compact navigation over ONE set — a project's sessions, or its wall of bands:
 * previous, current / total, next.
 * Edit the current number to jump; Enter or blur commits, Escape restores it.
 * Under a pointer the whole cluster steps onto the band's 24px rhythm and its
 * metadata type, so it reads as header chrome; touch keeps its 44px targets.
 * The counter reserves its final width and centers its ink so neither arrow moves.
 * Disabled navigation keeps its place and its width, so a set that cannot move right
 * now does not move its steps.
 */
export function Pager({
  page,
  pageCount,
  onPage,
  label,
  disabled = false,
}: {
  /** 1-based, so it reads the way it is printed. */
  page: number;
  pageCount: number;
  onPage: (page: number) => void;
  /** What is being paged, for the screen reader: "vis sessions". */
  label: string;
  disabled?: boolean;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  const cancelled = useRef(false);
  if (disabled && draft !== null) setDraft(null);
  if (pageCount <= 1) return null;
  const step = (target: number, isBack: boolean) => (
    <Button
      variant="plain"
      size="icon-band"
      aria-label={isBack ? 'Previous page' : 'Next page'}
      onClick={() => onPage(target)}
      disabled={disabled || target < 1 || target > pageCount}
    >
      <ChevronIcon back={isBack} className="mx-auto size-(--icon-action)" />
    </Button>
  );
  return (
    <nav
      aria-label={`Pages of ${label}`}
      aria-disabled={disabled || undefined}
      className="flex shrink-0 items-center justify-end icon-row whitespace-nowrap"
    >
      <span aria-live="polite" className="sr-only">
        Page {page} of {pageCount}
      </span>
      {step(page - 1, true)}
      <label
        className={`group grid project-row-height min-w-(--layout-project-row) items-center face-app type-compact-control figures-table ${disabled ? 'cursor-not-allowed text-muted' : 'cursor-text text-white'}`}
      >
        <span aria-hidden="true" className="invisible col-start-1 row-start-1">
          {pageCount}/{pageCount}
        </span>
        <span className="col-start-1 row-start-1 flex min-w-0 items-center justify-center">
          <span className="relative">
            <span aria-hidden="true" className="invisible">
              {(draft ?? String(page)).slice(0, String(pageCount).length) || '0'}
            </span>
            <EditableNameField
              aria-label="Current page"
              aria-description={`Enter a page from 1 to ${pageCount}`}
              inputMode="numeric"
              enterKeyHint="go"
              autoComplete="off"
              spellCheck={false}
              fit="track"
              disabled={disabled}
              value={draft ?? String(page)}
              onFocus={(event) => event.currentTarget.select()}
              onClick={(event) => event.currentTarget.select()}
              onChange={(event) => setDraft(event.currentTarget.value)}
              onBlur={(event) => {
                const value = event.currentTarget.value.trim();
                setDraft(null);
                if (disabled || cancelled.current) {
                  cancelled.current = false;
                  return;
                }
                if (!/^\d+$/.test(value)) return;
                const target = Math.min(pageCount, Math.max(1, Number(value)));
                if (target !== page) onPage(target);
              }}
              onKeyDown={(event) => {
                if (event.nativeEvent.isComposing) return;
                if (event.key === 'Enter' || event.key === 'Escape') {
                  event.preventDefault();
                  event.stopPropagation();
                  cancelled.current = event.key === 'Escape';
                  event.currentTarget.blur();
                }
              }}
              face="absolute inset-0 text-center focus:underline focus:underline-offset-2 disabled:cursor-not-allowed mouse:group-hover:enabled:not-focus:text-accent-ink"
            />
          </span>
          <span aria-hidden="true">/{pageCount}</span>
        </span>
      </label>
      {step(page + 1, false)}
    </nav>
  );
}
