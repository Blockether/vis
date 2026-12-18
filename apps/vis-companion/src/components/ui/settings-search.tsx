import type { Ref } from 'react';
import { SearchIcon } from '../icons';
import { CloseButton } from './button';
import { Input } from './input';

export function SettingsSearch({ inputRef, value, onChange, onClear, shortcut }: {
  inputRef: Ref<HTMLInputElement>;
  value: string;
  onChange: (value: string) => void;
  onClear: () => void;
  shortcut?: boolean;
}) {
  return (
    <div className="flex h-9 items-center gap-3 text-dialog-hint focus-within:text-foreground">
      <SearchIcon className="size-4 shrink-0" />
      <Input
        ref={inputRef}
        size="none"
        type="search"
        className="flex-1"
        aria-label="Search settings"
        aria-keyshortcuts={shortcut ? '/' : undefined}
        placeholder="Search settings"
        inputClassName="block h-9 w-full bg-transparent p-0 text-ui text-foreground outline-none placeholder:text-dialog-hint [&::-webkit-search-cancel-button]:hidden"
        value={value}
        onChange={(event) => onChange(event.target.value)}
        onKeyDown={(event) => {
          if (event.key === 'Escape' && value) {
            event.preventDefault();
            event.stopPropagation();
            onClear();
          }
        }}
      />
      {value ? <CloseButton aria-label="Clear settings search" onClick={onClear} /> :
        shortcut && <kbd aria-hidden className="hidden text-meta mouse:block">/</kbd>}
    </div>
  );
}
