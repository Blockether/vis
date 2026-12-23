import { useMemo } from 'react';
import { machineKey } from '../../lib/fleet';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';

/**
 * WHERE A SEARCH LOOKS: the machine the switch picked, or every machine.
 *
 * The search used to offer project and group pickers too. Reported: they cluttered a
 * search that should be one field and one list, so it now asks every project, and the
 * project of each result stands at its right instead.
 */
export function useSessionSearchScope(machineScope: string | null) {
  return useMemo(() => {
    const accepts = (key: string) => machineScope === null || key === machineScope;
    return {
      key: JSON.stringify([machineScope]),
      machine: machineScope,
      accepts,
      request: (_key: string): { projectId?: string; groupIds?: string[] } => ({}),
      includes: (conn: GatewayConn, _session: Session) => accepts(machineKey(conn)),
    };
  }, [machineScope]);
}
