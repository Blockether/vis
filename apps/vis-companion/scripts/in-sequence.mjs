// Keep store requests in order. A failed operation stops the queue unless the caller handles it.
export const inSequence = (items, run) =>
  items.reduce((pending, item, index) => pending.then(() => run(item, index)), Promise.resolve());
