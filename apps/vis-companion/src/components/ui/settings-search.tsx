import type { Ref } from 'react';
import { SearchInput } from './search-input';

export function SettingsSearch({ inputRef, value, onChange, onClear, shortcut }: {
  inputRef: Ref<HTMLInputElement>;
  value: string;
  onChange: (value: string) => void;
  onClear: () => void;
  shortcut?: boolean;
}) {
  return (
    <SearchInput
      ref={inputRef}
      className="h-9 px-0 pointer-fine:h-9 [&>button]:-mr-(--layout-control) [&>button]:size-9 max-sm:[&>button]:after:-ml-(--layout-hairline)"
      aria-label="Search settings"
      aria-keyshortcuts={shortcut ? '/' : undefined}
      placeholder="Search settings"
      clearLabel="Clear settings search"
      onClear={onClear}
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
  );
}
