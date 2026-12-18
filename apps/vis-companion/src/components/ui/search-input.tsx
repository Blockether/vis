import { useRef, useImperativeHandle, type ComponentPropsWithRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { SearchIcon } from '../icons';
import { CloseButton } from './button';

type SearchInputProps = Omit<ComponentPropsWithRef<'input'>, 'size' | 'value'> & {
  value: string;
  onClear: () => void;
  clearLabel?: string;
  breadcrumbs?: ReactNode;
  onBack?: () => void;
};

/** Keep the query, optional path and actions on one focus line. */
export function SearchInput({
  ref, value, onClear, clearLabel = 'Clear query', className, breadcrumbs, onBack, children, ...props
}: SearchInputProps) {
  const field = useRef<HTMLInputElement>(null);
  useImperativeHandle(ref, () => field.current!, []);
  return (
    <div data-slot="search-input" className={cn(
      'flex h-10 pointer-fine:h-7 min-w-0 shrink-0 items-center gap-2 rounded-none pl-4 pr-2 text-dialog-hint focus-within:text-accent-ink',
      onBack && 'pl-0 pointer-fine:pl-4',
      breadcrumbs && '[&_input]:min-w-16',
      className,
    )}>
      {onBack && (
        <CloseButton size="band-leading" aria-label="Close search" onClick={onBack} className="rounded-none pointer-fine:hidden" />
      )}
      <SearchIcon className={cn('pointer-events-none size-4 shrink-0 text-current', onBack && 'hidden pointer-fine:block')} />
      {breadcrumbs}
      <input
        ref={field}
        type="search"
        enterKeyHint="search"
        autoCorrect="off"
        autoCapitalize="none"
        spellCheck={false}
        className="h-full min-w-0 flex-1 appearance-none rounded-none border-0 bg-transparent p-0 font-mono text-base pointer-fine:text-body text-dialog-foreground caret-accent-ink outline-none placeholder:text-dialog-hint [&::-webkit-search-cancel-button]:hidden"
        value={value}
        {...props}
      />
      {value && (
        <CloseButton
          aria-label={clearLabel}
          className="size-10 rounded-none pointer-fine:size-7 pointer-fine:after:hidden"
          onClick={() => {
            onClear();
            field.current?.focus();
          }}
        />
      )}
      {children}
    </div>
  );
}
