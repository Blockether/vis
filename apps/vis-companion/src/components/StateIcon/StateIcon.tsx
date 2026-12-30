import type { ComponentType } from 'react';
import { CirclePause, Clock, Hourglass, LoaderCircle, Lock, TimerOff } from 'lucide-react';
import { CircleCheckIcon, CircleSlashIcon, CircleXIcon } from '@/components/Icons/Icons';
import { iconSize } from '@/lib/ui/classes';

const stateIcons: Record<string, ComponentType<{ className?: string }>> = {
  done: CircleCheckIcon, running: LoaderCircle, failed: CircleXIcon, cancelled: CircleSlashIcon, stopped: CircleSlashIcon,
  blocked: Lock, queued: Clock, paused: CirclePause, limited: TimerOff,
};

/** The icon of a work state, the same for an agent of a team and for a goal. */
export function StateIcon({ state, size = 'row' }: { state: string; size?: 'row' | 'action' }) {
  const Icon = stateIcons[state] ?? Hourglass;
  return <Icon aria-hidden="true" className={state === 'running' ? `${iconSize[size]} motion-safe:animate-spin` : iconSize[size]} />;
}
