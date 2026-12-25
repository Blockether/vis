import type { ComponentType } from 'react';
import { CirclePause, Clock, Hourglass, LoaderCircle, Lock, TimerOff } from 'lucide-react';
import { CircleCheckIcon, CircleSlashIcon, CircleXIcon } from './icons';

const stateIcons: Record<string, ComponentType<{ className?: string }>> = {
  done: CircleCheckIcon, running: LoaderCircle, failed: CircleXIcon, cancelled: CircleSlashIcon, stopped: CircleSlashIcon,
  blocked: Lock, queued: Clock, paused: CirclePause, limited: TimerOff,
};

/** The icon of a work state, the same for an agent of a team and for a goal. A past state does not spin. */
export function StateIcon({ state, isPast }: { state: string; isPast?: boolean }) {
  const Icon = stateIcons[state] ?? Hourglass;
  return <Icon aria-hidden="true" className={state === 'running' && !isPast ? 'size-(--vis-icon-row) motion-safe:animate-spin' : 'size-(--vis-icon-row)'} />;
}
