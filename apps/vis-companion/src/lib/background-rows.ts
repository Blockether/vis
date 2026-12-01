import type { BackgroundTask } from './gateway';

/** A row of the open Background list. `endedAt` is set when the Task no longer runs. */
export type HeldRow = { task: BackgroundTask; endedAt?: number };

/**
 * The rows of the open list after `running` arrives at `now`. A new Task goes first, so the
 * list grows upward and a row keeps its place. An ended row stays until the list closes.
 */
export function holdRows(held: readonly HeldRow[], running: readonly BackgroundTask[], now: number): HeldRow[] {
  const live = new Map(running.map((task) => [task.id, task]));
  const previous = held.map((row) => {
    const task = live.get(row.task.id);
    if (!task) return row.endedAt === undefined ? { ...row, endedAt: now } : row;
    live.delete(task.id);
    return { task };
  });
  const newestFirst = [...live.values()].sort((a, b) => {
    if (a.started_at === b.started_at) return 0;
    if (a.started_at === undefined) return -1;
    if (b.started_at === undefined) return 1;
    return b.started_at - a.started_at;
  });
  return [...newestFirst.map((task) => ({ task })), ...previous];
}
