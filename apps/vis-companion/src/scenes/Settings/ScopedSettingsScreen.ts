import { createElement } from 'react';
import { splitScreen } from '@/lib/split-screen';
import { ScopedSettingsLoading } from '@/components/ScopedSettingsShell/ScopedSettingsShell';

// The list, transcript and shell share one split for the settings panels.
const scopedSettings = splitScreen(
  async () => (await import('./ScopedSettingsDialog')).ScopedSettingsDialog,
  ({ target, onClose }) => createElement(ScopedSettingsLoading, { target, onClose }),
);

export const ScopedSettingsScreen = scopedSettings.Screen;
export const warmScopedSettings = scopedSettings.warm;
