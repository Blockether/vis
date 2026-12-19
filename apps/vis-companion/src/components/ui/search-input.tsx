import { useRef, useImperativeHandle, type ComponentPropsWithRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { ClearIcon, SearchIcon } from '../icons';
import { Button, CloseButton } from './button';

type SearchInputProps = Omit<ComponentPropsWithRef<'input'>, 'size' | 'value'> & {
  value: string;
  onClear: () => void;
  clearLabel?: string;
  breadcrumbs?: ReactNode;
  onCloseSearch?: () => void;
};

/** Keep the query, optional path and actions on one focus line. */
export function SearchInput({
  ref, value, onClear, clearLabel = 'Clear query', className, breadcrumbs, onCloseSearch, children, ...props
}: SearchInputProps) {
  const field = useRef<HTMLInputElement>(null);
  useImperativeHandle(ref, () => field.current!, []);
  const clearProps = {
    'aria-label': clearLabel,
    className: 'size-10 rounded-none pointer-fine:size-7 pointer-fine:after:hidden',
    onClick: () => {
      onClear();
      field.current?.focus();
    },
  };
  return (
    <div data-slot="search-input" className={cn(
      'flex h-10 pointer-fine:h-7 min-w-0 shrink-0 items-center gap-(--layout-gap) rounded-none pl-(--layout-lg) pr-(--layout-sm) text-dialog-hint focus-within:text-accent-ink',
      breadcrumbs && '[&_input]:min-w-16',
      className,
    )}>
      <SearchIcon className="pointer-events-none size-4 shrink-0 text-current" />
      {breadcrumbs}
      <input
        ref={field}
        type="search"
        enterKeyHint="search"
        autoCorrect="off"
        autoCapitalize="none"
        spellCheck={false}
        className="h-full min-w-0 flex-1 appearance-none rounded-none border-0 bg-transparent p-0 face-app type-search text-dialog-foreground caret-accent-ink outline-none placeholder:text-dialog-hint [&::-webkit-search-cancel-button]:hidden"
        value={value}
        {...props}
      />
      {value && (onCloseSearch ? (
        <Button {...clearProps} variant="close" size="icon" title={clearLabel}>
          <ClearIcon />
        </Button>
      ) : <CloseButton {...clearProps} />)}
      {onCloseSearch && (
        <CloseButton
          aria-label="Close search"
          className="size-10 pointer-fine:size-7 pointer-fine:after:hidden"
          onClick={onCloseSearch}
        />
      )}
      {children}
    </div>
  );
}
