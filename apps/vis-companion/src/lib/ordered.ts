/** Run one task at a time when each write depends on the last, or the native
 * bridge must release one file before it reads the next. Stop on failure. */
export async function inOrder<T>(
  items: readonly T[],
  run: (item: T) => Promise<unknown>,
  cancelled?: () => boolean,
): Promise<void> {
  const remaining = items.values();
  async function next(): Promise<void> {
    const entry = remaining.next();
    if (entry.done || cancelled?.()) return;
    await run(entry.value);
    return next();
  }
  await next();
}
