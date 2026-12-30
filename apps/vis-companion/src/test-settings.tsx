import { render, type RenderOptions } from '@testing-library/react';
import type { ReactElement, ReactNode } from 'react';
import { SettingsBandsOpen } from '@/components/SettingsLayout/settings-layout-context';

/** Settings opens with every band folded. */
function OpenBands({ children }: { children: ReactNode }) {
  return <SettingsBandsOpen.Provider value>{children}</SettingsBandsOpen.Provider>;
}

/** `render` with every settings band open, for a test about band content, not the fold. */
export function renderOpenBands(ui: ReactElement, options?: Omit<RenderOptions, 'wrapper'>) {
  return render(ui, { ...options, wrapper: OpenBands });
}
