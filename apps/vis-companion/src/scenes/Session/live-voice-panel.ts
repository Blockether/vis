import { splitScreen } from '@/lib/split-screen';

// Hands-free voice loads at its first request. A session that never starts it does not load it.
export const liveVoicePanel = splitScreen(
  () => import('@/scenes/LiveVoicePanel/LiveVoicePanel').then((module) => module.LiveVoicePanel),
  null,
);
