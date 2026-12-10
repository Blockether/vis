import { splitScreen } from '../../lib/split-screen';

// The list, transcript and shell all open this dialog. None need its settings
// panels until it opens; one shared split keeps those panels out of the list.
export const ScopedSettingsScreen = splitScreen(
  async () => (await import('./ScopedSettingsDialog')).ScopedSettingsDialog,
  null,
).Screen;
