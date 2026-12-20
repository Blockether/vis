import { useState } from 'react';

/** These editors append or remove rows. Values can repeat and change while typing. */
export function useEditableRows<T>(rows: readonly T[]) {
  const [identity, setIdentity] = useState(() => ({
    keys: rows.map((_, index) => index),
    next: rows.length,
  }));
  if (identity.keys.length !== rows.length) {
    const keys = identity.keys.slice(0, rows.length);
    let next = identity.next;
    while (keys.length < rows.length) keys.push(next++);
    setIdentity({ keys, next });
  }

  function remove(index: number) {
    setIdentity((current) => ({
      ...current,
      keys: current.keys.filter((_, position) => position !== index),
    }));
    return rows.filter((_, position) => position !== index);
  }

  return { keys: identity.keys, remove };
}
