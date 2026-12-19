import { GatewayError } from '../lib/gateway';

/**
 * Why the archive was refused, in the row's own words where it has them. A session that
 * started a turn between the press and the PATCH is refused by the GATEWAY for the reason
 * the row refuses it itself, so both answers read the same.
 */
export function archiveRefusal(cause: unknown, wasAway: boolean): string {
  const busy =
    cause instanceof GatewayError &&
    cause.status === 409 &&
    (cause.body as { error?: { type?: string } } | null)?.error?.type === 'session-busy';
  if (busy) return STILL_WORKING;
  if (cause instanceof Error && cause.message) return cause.message;
  return wasAway ? 'Session could not be unarchived.' : 'Session could not be archived.';
}

// What a row says when the archive is aimed at work a human is still waiting on: an archived
// session takes no new turns, so putting a running one away would bury the turn it is holding.
export const STILL_WORKING = 'This session is still active. Archive it once its turn is done.';
