import { useCallback, useRef, type ComponentProps } from 'react';

import type { GatewayClient } from '@/lib/gateway';
import type { FileInput } from '@/components/Input/Input';
import { SESSION_IMPORT_ACCEPT, importFailure, type ImportTarget } from '@/lib/session-import';
import type { Session } from '@/lib/wire.generated';
import type { Notices } from '@/lib/use-notices';

function importedName(session: Session): string {
  return session.title?.trim() || 'the session';
}

/**
 * The session import of one screen. `open` shows the file picker of the host. The selected
 * file becomes a new session at `target`. A toast of `notices` says what happened or why it
 * failed, and `onImported` gets the new session. Render `input` one time.
 */
export function useSessionImport(notices: Notices): {
  open: (client: GatewayClient, target: ImportTarget, onImported: (session: Session) => void) => void;
  input: ComponentProps<typeof FileInput>;
} {
  const field = useRef<HTMLInputElement>(null);
  const asked = useRef<{
    client: GatewayClient;
    target: ImportTarget;
    onImported: (session: Session) => void;
  } | null>(null);
  const { push } = notices;
  const open = useCallback(
    (client: GatewayClient, target: ImportTarget, onImported: (session: Session) => void) => {
      asked.current = { client, target, onImported };
      field.current?.click();
    },
    [],
  );
  const run = async (file: File) => {
    const request = asked.current;
    if (!request) return;
    const id = `import:${file.name}:${file.size}`;
    const title = 'Import';
    // The pending toast stays until the result replaces it.
    push({ id, kind: 'neutral', title, text: `Importing ${file.name}…`, durationMs: 120_000 });
    try {
      const session = await request.client.importSession(file, request.target);
      const name = importedName(session);
      push({ id, kind: 'ok', title, text: `Imported ${name} as a new session.`, durationMs: 8_000 });
      request.onImported(session);
    } catch (cause) {
      push({ id, kind: 'err', title, text: importFailure(cause) });
    }
  };
  return { open, input: {
    ref: field,
    accept: SESSION_IMPORT_ACCEPT,
    'aria-label': 'Session file to import',
    onFiles: ([file]) => void run(file),
  } };
}
