import { createContext } from 'react';

/**
 * WHETHER THE CHOICES AROUND THIS ONE STAND INSIDE A NESTED CLUSTER.
 *
 * `SettingsChoiceGroup` owns the depth of what it holds, so a cell ASKS the cluster it
 * stands in instead of taking a prop every call site would have to keep in step with the
 * group it is already written inside.
 */
export const IsNestedChoice = createContext(false);
