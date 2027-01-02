import { createContext, type ReactNode } from 'react';

/**
 * WHETHER THE CHOICES AROUND THIS ONE STAND INSIDE A NESTED CLUSTER.
 *
 * `SettingsChoiceGroup` owns the depth of what it holds, so a cell ASKS the cluster it
 * stands in instead of taking a prop every call site would have to keep in step with the
 * group it is already written inside.
 */
export const IsNestedChoice = createContext(false);

// A grouped action shares the border and inset of the neighbouring choices.
export const IsGroupedItem = createContext(false);

// A choice owns the only interactive root. Item supplies its frame and label.
export const ChoiceLayout = createContext<{
  frame: string;
  render: (indicator: ReactNode) => ReactNode;
} | null>(null);
