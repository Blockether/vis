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
      className="m-(--layout-sm) border border-field-edge min-h-(--layout-field) focus-within:ring-2 focus-within:ring-inset focus-within:ring-accent-edge"
      actions={shortcut && !value ? <kbd aria-hidden="true" className="hidden mouse:inline">/</kbd> : undefined}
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
