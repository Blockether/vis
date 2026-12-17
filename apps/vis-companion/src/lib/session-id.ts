/**
 * Session ids in Vis text.
 *
 * Copy affordances write `vis_session_id#<uuid>`, so a reader knows it
 * names a Vis session. Input accepts the marked and the bare UUID: message
 * links and the composer read both, and the gateway strips the marker.
 * The terminal client copies the same form.
 */
export const SESSION_ID_MARKER_PREFIX = 'vis_session_id#';

/** `vis_session_id#<uuid>` to copy, or '' when there is no id worth copying. */
export function copiedSessionId(id: string | null | undefined): string {
  const trimmed = id?.trim();
  return trimmed ? `${SESSION_ID_MARKER_PREFIX}${trimmed}` : '';
}
