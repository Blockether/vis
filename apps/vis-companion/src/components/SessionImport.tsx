import { SESSION_IMPORT_ACCEPT } from '../lib/session-import';
import type { useSessionImport } from './use-session-import';

export function SessionImport({ field, run }: ReturnType<typeof useSessionImport>['input']) {
  return (
    <input
      ref={field}
      type="file"
      accept={SESSION_IMPORT_ACCEPT}
      aria-label="Session file to import"
      hidden
      onChange={(event) => {
        const file = event.target.files?.[0];
        // The same file can be picked again after a failure.
        event.target.value = '';
        if (file) void run(file);
      }}
    />
  );
}
