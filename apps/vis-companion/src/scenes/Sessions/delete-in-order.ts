/** Deletes update one machine's list. Keep the order and retry only the refusals. */
export async function deleteInOrder<T>(items: readonly T[], remove: (item: T) => Promise<unknown>) {
  const gone: T[] = [];
  const kept: T[] = [];
  let firstError: unknown;
  let queue = Promise.resolve();
  for (const item of items) {
    queue = queue.then(async () => {
      try {
        await remove(item);
        gone.push(item);
      } catch (error) {
        firstError ??= error;
        kept.push(item);
      }
    });
  }
  await queue;
  return { gone, kept, firstError };
}
