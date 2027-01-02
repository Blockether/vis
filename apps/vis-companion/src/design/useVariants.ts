import { useState } from 'react';

/** Keep the selected tab typed as one of the labels supplied by the example. */
export function useVariants<const T extends string>(first: T, ...rest: T[]) {
  const [selected, setSelected] = useState(first);
  const choices = [first, ...rest].map(id => ({ id, label: id }));
  return {
    choices,
    selected,
    onSelect(id: string) {
      const choice = choices.find(option => option.id === id);
      if (choice) setSelected(choice.id);
    },
  };
}
