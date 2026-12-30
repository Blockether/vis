import { splitScreen } from '@/lib/split-screen';

// An app draws with the chat engine. The shell shows the list before any app opens,
// so the start chunk must not hold it (`scripts/start-chunk-lint.mjs`).
const globalAppSurface = splitScreen(
  async () => (await import('@/scenes/AppAttachment/AppAttachment')).AppSurface,
  null,
);

export const GlobalAppSurface = globalAppSurface.Screen;
export const warmGlobalAppSurface = globalAppSurface.warm;
