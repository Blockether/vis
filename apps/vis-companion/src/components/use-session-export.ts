import { useCallback, useRef, useState, type ComponentProps } from 'react';
import { menuPosition, type AnchorBox, type MenuPosition } from '../lib/anchored-menu';
import type { GatewayClient } from '../lib/gateway';
import { exportFailure, exportWays, keepExport, readExport, type ExportWay, type ExportedSession, type SessionExportFormat } from '../lib/session-export';
import type { Notices } from '../lib/use-notices';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import type { ExportChoices, MadeExport } from './SessionExportMenu';

/**
 * The export choice of one screen. `open` shows the formats under `anchor`. A pick makes
 * the file. When this host can keep it in more than one way, the same menu then asks which
 * one, so the share sheet opens from a press. A toast of `notices` says what happened or why
 * it failed.
 */
export function useSessionExport(notices: Notices): {
  open: (client: GatewayClient, session: ExportedSession, anchor: AnchorBox | null, onBack?: () => void) => void;
  menu: ComponentProps<typeof ExportChoices> | null;
} {
  const [asked, setAsked] = useState<ComponentProps<typeof ExportChoices>['asked']>(
    null,
  );
  const [made, setMade] = useState<(MadeExport & { at: MenuPosition }) | null>(null);
  const running = useRef(new Set<string>());
  const { push, dismiss } = notices;
  const open = useCallback((client: GatewayClient, session: ExportedSession, anchor: AnchorBox | null, onBack?: () => void) => {
    const at = menuPosition(anchor, MENU_WIDTH);
    if (at) setAsked({ client, session, at, onBack });
  }, []);
  const close = useCallback(() => setAsked(null), []);
  const drop = useCallback(() => setMade(null), []);
  const title = 'Export';
  const keep = async ({ session, format, blob }: MadeExport, way: ExportWay) => {
    const id = `export:${session.id}:${format}`;
    try {
      const kept = await keepExport(blob, session, format, way);
      if (kept.text) push({ id, kind: 'ok', title, text: kept.text, path: kept.path, durationMs: 8_000 });
      else dismiss(id);
    } catch (cause) {
      push({ id, kind: 'err', title, text: exportFailure(cause) });
    }
  };
  const run = async (client: GatewayClient, session: ExportedSession, format: SessionExportFormat, at: MenuPosition) => {
    const id = `export:${session.id}:${format}`;
    if (running.current.has(id)) return;
    running.current.add(id);
    try {
      const blob = await readExport(client, session, format);
      const ways = exportWays(session, format);
      if (ways.length > 1) {
        dismiss(id);
        setMade({ session, format, blob, ways, at });
      } else await keep({ session, format, blob, ways }, ways[0]!);
    } catch (cause) {
      push({ id, kind: 'err', title, text: exportFailure(cause) });
    }
    running.current.delete(id);
  };
  const menu = made || asked ? { made, asked, drop, close, onKeep: keep, onPick: run } : null;
  return { open, menu };
}
