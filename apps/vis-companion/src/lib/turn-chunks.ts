/** Stored turns per chunk of the transcript column. */
export const TURN_CHUNK_SIZE = 32;

/**
 * The stored turns cut into runs by their position, so a page of earlier turns that
 * lands above adds chunks and moves no turn to another chunk: a turn that changes its
 * parent remounts. A turn without a position joins the run before it.
 */
export function turnChunks<T extends { position?: number }>(
  turns: readonly T[],
  size = TURN_CHUNK_SIZE,
): { key: string; start: number; turns: T[] }[] {
  const chunks: { key: string; start: number; turns: T[] }[] = [];
  const used = new Set<string>();
  let current: number | null = null;
  turns.forEach((turn, index) => {
    const position = turn.position;
    const id = position != null && Number.isFinite(position) ? Math.floor(position / size) : current;
    const last = chunks.at(-1);
    if (last && (id === current || id === null)) {
      last.turns.push(turn);
      return;
    }
    current = id;
    let key = `chunk-${id ?? 'start'}`;
    while (used.has(key)) key += "'";
    used.add(key);
    chunks.push({ key, start: index, turns: [turn] });
  });
  return chunks;
}
