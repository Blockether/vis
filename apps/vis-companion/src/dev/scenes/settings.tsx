import { useLayoutEffect } from 'react';
import { SettingsDialog } from '@/scenes/Settings/SettingsScreen';
import { paintThemePref } from '@/lib/theme';

export function SettingsScene({ state, ready }: { state: string; ready: () => void }) {
  useLayoutEffect(() => {
    paintThemePref(document.documentElement.dataset.theme ?? 'auto');
    const frame = requestAnimationFrame(() => {
      if (state === 'application') {
        document.querySelector<HTMLButtonElement>('.settings-view nav button[aria-current="page"]')?.click();
      }
      ready();
    });
    return () => cancelAnimationFrame(frame);
  }, [state, ready]);
  return <SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />;
}
