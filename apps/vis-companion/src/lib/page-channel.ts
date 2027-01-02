import type { PageEvent } from '@/components/DesktopPage';

export function pageChannel(handler: (page: PageEvent) => void) {
  type Host = Window & { __TAURI__?: { core: { Channel: new(handler: (page: PageEvent) => void) => unknown } } };
  const Channel = (window as Host).__TAURI__?.core.Channel;
  if (!Channel) throw new Error('Desktop channel unavailable.');
  return new Channel(handler);
}
