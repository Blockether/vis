import { useLayoutEffect } from 'react';
import { SettingsDialog } from '@/scenes/Settings/SettingsScreen';
import { paintThemePref } from '@/lib/theme';

export function SettingsPage({ ready }: { ready: () => void }) {
  useLayoutEffect(() => {
    paintThemePref(document.documentElement.dataset.theme ?? 'auto');
    const frame = requestAnimationFrame(ready);
    return () => cancelAnimationFrame(frame);
  }, [ready]);
  return <SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />;
}
