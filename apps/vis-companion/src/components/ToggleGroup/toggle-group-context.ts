import { createContext } from 'react';

export type ToggleGroupVariant = 'default' | 'segments' | 'picker' | 'spaced' | 'plain';

export const ToggleGroupContext = createContext<{
  type: 'single' | 'multiple';
  variant: ToggleGroupVariant;
  disabled: boolean;
  values: ReadonlySet<string>;
  tabStop: string | undefined;
  onFocus: (value: string) => void;
  onPress: (value: string) => void;
} | null>(null);
