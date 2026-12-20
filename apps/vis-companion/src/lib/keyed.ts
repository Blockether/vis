/** Keep repeated labels distinct without tying them to unrelated siblings. */
export function keyed<T>(items: readonly T[], identity: (item: T) => string) {
  const seen = new Map<string, number>();
  return items.map((item) => {
    const id = identity(item);
    const occurrence = seen.get(id) ?? 0;
    seen.set(id, occurrence + 1);
    return { item, key: `${occurrence}:${id}` };
  });
}
