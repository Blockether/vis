import { Input } from '@/components/Input/Input';
import { useRef, useImperativeHandle, type ComponentPropsWithRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { ClearIcon, CloseIcon, SearchIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

const searchRow = 'picker-height search-band rail-list-row m-(--layout-search-margin) border border-field-edge focus-within:border-accent-edge min-w-0 shrink-0 rounded-none text-dialog-hint';

function SearchMark() {
  return (
    <span className="rail-icon pointer-events-none">
      <SearchIcon className="size-(--icon-row) text-current" />
    </span>
  );
}

type SearchTriggerProps = Pick<ComponentPropsWithRef<'button'>, 'ref' | 'aria-controls' | 'aria-expanded'> & {
  onPress: (() => void) | null;
  label: string;
  iconOnly?: boolean;
};

export function SearchTrigger({ onPress, label, iconOnly, ...props }: SearchTriggerProps) {
  if (iconOnly) return (
    <Button {...props} nativeClick variant="ghost" size="icon" aria-label={label} disabled={!onPress} onClick={() => onPress?.()}>
      <SearchIcon />
    </Button>
  );
  return (
    <Button
      {...props}
      variant="plain"
      nativeClick
      type="button"
      disabled={!onPress}
      aria-label={label}
      aria-keyshortcuts="/"
      title={label}
      onClick={() => onPress?.()}
      className={cn(searchRow, 'w-[calc(100%-2*var(--layout-search-margin))] text-left face-app type-field active:bg-hover pointer-fine:hover:bg-hover')}
    >
      <SearchMark />
      Search
    </Button>
  );
}

type SearchInputProps = Omit<ComponentPropsWithRef<'input'>, 'size' | 'value'> & {
  value: string;
  onClear: () => void;
  clearLabel?: string;
  clearOnEscape?: boolean;
  shortcut?: string;
  breadcrumbs?: ReactNode;
  actions?: ReactNode;
  onCloseSearch?: () => void;
  closeLabel?: string;
};

/** Keep the query, optional path and actions on one focus line. */
export function SearchInput({
  ref, value, onClear, clearOnEscape, shortcut, onKeyDown, clearLabel = 'Clear query', className, breadcrumbs, actions, onCloseSearch, closeLabel = 'Close search', children, ...props
}: SearchInputProps) {
  const field = useRef<HTMLInputElement>(null);
  useImperativeHandle(ref, () => field.current!, []);
  return (
    <div data-slot="search-input" className={cn(
      searchRow,
      breadcrumbs && '[&_input]:min-w-16',
      className,
    )}>
      <SearchMark />
      {breadcrumbs && (
        <span className="-mr-(--layout-xs) flex min-w-0 items-center justify-end overflow-hidden face-app type-field">
          {breadcrumbs}
        </span>
      )}
      <Input bare
        ref={field}
        type="search"
        aria-keyshortcuts={shortcut}
        enterKeyHint="search"
        autoCorrect="off"
        autoCapitalize="none"
        spellCheck={false}
        className="h-full min-w-0 flex-1 appearance-none rounded-none border-0 bg-transparent p-0 face-app type-field text-dialog-foreground caret-accent-ink outline-none placeholder:text-dialog-hint [&::-webkit-search-cancel-button]:hidden"
        value={value}
        onKeyDown={event => {
          onKeyDown?.(event);
          if (!event.defaultPrevented && clearOnEscape && event.key === 'Escape' && value) {
            event.preventDefault();
            event.stopPropagation();
            onClear();
          }
        }}
        {...props}
      />
      {(value || onCloseSearch || actions) && (
        <div className="search-actions">
          {value && (
            <Button variant="ghost" size="icon" className="[&_svg]:size-(--icon-mark)" aria-label={clearLabel} title={clearLabel} onClick={() => {
              onClear();
              field.current?.focus();
            }}>
              <ClearIcon />
            </Button>
          )}
          {actions}
          {onCloseSearch && (
            // Closing on pointerup would send the tap's click to Search underneath.
            <Button nativeClick variant="ghost" size="icon" aria-label={closeLabel} title={closeLabel} onClick={onCloseSearch}>
              <CloseIcon />
            </Button>
          )}
        </div>
      )}
      {shortcut && !value && <kbd aria-hidden="true" className="hidden mouse:inline">{shortcut}</kbd>}
      {children}
    </div>
  );
}
