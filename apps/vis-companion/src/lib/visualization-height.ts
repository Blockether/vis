const KEY = 'vis-visualization-heights';
/** Enough for the previews of many sessions. The oldest measurement leaves first. */
const LIMIT = 300;
let heights: Map<string, number> | undefined;

function stored(): Map<string, number> {
  if (heights) return heights;
  heights = new Map();
  try {
    const rows: unknown = JSON.parse(globalThis.localStorage?.getItem(KEY) ?? '[]');
    if (Array.isArray(rows)) {
      for (const row of rows) {
        if (Array.isArray(row) && typeof row[0] === 'string' && Number.isFinite(row[1])) heights.set(row[0], row[1]);
      }
    }
  } catch {
    // Without storage the heights last as long as the page.
  }
  return heights;
}

/** A preview wraps with the width of the screen, so each width has its own height. */
const at = (key: string) => `${key}@${window.innerWidth}`;

/** The last measured height of an inline preview, so its room is right before it loads. */
export function visualizationHeight(key: string | undefined): number | undefined {
  return key ? stored().get(at(key)) : undefined;
}

export function rememberVisualizationHeight(key: string, height: number) {
  const known = stored();
  if (known.get(at(key)) === height) return;
  known.delete(at(key));
  known.set(at(key), height);
  for (const oldest of known.keys()) {
    if (known.size <= LIMIT) break;
    known.delete(oldest);
  }
  try {
    globalThis.localStorage?.setItem(KEY, JSON.stringify([...known]));
  } catch {
    // Without storage the heights last as long as the page.
  }
}
