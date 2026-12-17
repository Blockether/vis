/**
 * Session ids in Vis text.
 *
 * Copy affordances write the bare UUID. Input still accepts the
 * `vis_session_id#<uuid>` marker: message links and the composer read it,
 * and the gateway strips it.
 */
export const SESSION_ID_MARKER_PREFIX = 'vis_session_id#';

/** The bare session UUID to copy, or '' when there is no id worth copying. */
export function copiedSessionId(id: string | null | undefined): string {
  return id?.trim() ?? '';
}
