import { CloseIcon, MicIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { liveVoiceStatus } from '@/lib/live-voice';
import type { LiveVoiceOwner } from '@/lib/live-voice-owner';

const TITLES = {
  connecting: 'Voice connecting',
  listening: 'Voice listening',
  speaking: 'Voice speaking',
  muted: 'Voice muted',
  waiting: 'Voice waiting for you',
} as const;

/** The device voice while its session is not on screen: where it runs, and a way back or out. */
export function LiveVoiceDock({ voice, onOpen }: { voice: LiveVoiceOwner; onOpen: (() => void) | null }) {
  const status = liveVoiceStatus(voice.view);
  if (!status) return null;
  return (
    <section
      aria-label="Hands-free voice in another session"
      className="flex shrink-0 items-center gap-(--layout-gap) border-b border-field-edge px-(--layout-md) py-(--layout-compact) face-app type-detail"
    >
      <MicIcon className="size-(--icon-row) shrink-0" />
      <p role="status" className="min-w-0 flex-1 truncate">
        {TITLES[status.state]} <span className="text-muted">· {voice.title}</span>
      </p>
      {onOpen && (
        <Button variant="outline" size="inline" onClick={onOpen}>
          Open session
        </Button>
      )}
      <Button
        variant="danger"
        size="inline"
        className="gap-(--layout-xs)"
        aria-label="End voice mode"
        onClick={() => void voice.session.stop()}
      >
        <CloseIcon className="size-(--icon-mark)" />
        End
      </Button>
    </section>
  );
}
