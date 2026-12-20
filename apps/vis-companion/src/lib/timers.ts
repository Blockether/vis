/** One pending callback. Scheduling another replaces it. */
export function createTimer() {
  let id: number | undefined;
  function cancel() {
    if (id !== undefined) window.clearTimeout(id);
    id = undefined;
  }
  return {
    cancel,
    get pending() {
      return id !== undefined;
    },
    schedule(task: () => void, delay: number) {
      cancel();
      id = window.setTimeout(() => {
        id = undefined;
        task();
      }, delay);
    },
  };
}
