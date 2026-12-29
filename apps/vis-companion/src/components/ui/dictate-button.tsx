import { useEffect, useRef, useState } from 'react';

import type { GatewayClient } from '../../lib/gateway';
import { keepKeyboard } from '../../lib/keyboard';
import { startWavRecording, type WavRecording } from '../../lib/voice';
import { MicIcon } from '../icons';
import { Button } from '@/components/ui/button';

/** Where the microphone is during dictation. */
type Phase = 'idle' | 'starting' | 'recording' | 'transcribing';

function isWaiting(phase: Phase) {
  return phase === 'starting' || phase === 'transcribing';
}

export type DictateButtonProps = {
  client: Pick<GatewayClient, 'transcribeVoice'>;
  sid: string;
  onText: (text: string) => void;
  onError: (error: string) => void;
  onBusy: (busy: boolean) => void;
  disabled?: boolean;
  onWaiting?: (waiting: boolean) => void;
};

export function DictateButton({ client, sid, onText, onError, onBusy, onWaiting, disabled }: DictateButtonProps) {
  const mounted = useRef(true);
  const recording = useRef<WavRecording | null>(null);
  const [phase, setPhase] = useState<Phase>('idle');
  // The owner hears about a busy change, not about every phase inside one dictation.
  const busy = useRef(false);

  const enter = (next: Phase) => {
    setPhase(next);
    onWaiting?.(isWaiting(next));
    const now = next !== 'idle';
    if (now === busy.current) return;
    busy.current = now;
    onBusy(now);
  };

  // Closing the popup drops a recording nobody will hear and gives the microphone back.
  useEffect(() => {
    mounted.current = true;
    return () => {
      mounted.current = false;
      const open = recording.current;
      recording.current = null;
      if (open) void open.cancel();
    };
  }, []);

  const fail = (cause: unknown) => {
    if (!mounted.current) return;
    enter('idle');
    onError(cause instanceof Error ? cause.message : String(cause));
  };

  const finish = async () => {
    const open = recording.current;
    if (!open) return;
    recording.current = null;
    enter('transcribing');
    try {
      const wav = await open.stop();
      const transcript = await client.transcribeVoice(sid, wav);
      if (!mounted.current) return;
      onText(transcript.text);
      enter('idle');
    } catch (cause) {
      fail(cause);
    }
  };

  const dictate = async () => {
    if (phase === 'recording') {
      await finish();
      return;
    }
    if (phase !== 'idle') return;
    // The microphone is asked for inside the press's own gesture window: iOS honours
    // getUserMedia there and nowhere else.
    enter('starting');
    let started: WavRecording;
    try {
      started = await startWavRecording({
        // The OS can take the microphone away mid-sentence. Send what was said.
        onInterrupted: () => void finish(),
      });
    } catch (cause) {
      fail(cause);
      return;
    }
    if (!mounted.current) {
      void started.cancel();
      return;
    }
    recording.current = started;
    enter('recording');
  };

  const waiting = isWaiting(phase);
  const active = phase === 'recording';
  const label = active ? 'Finish dictation' : 'Dictate';
  if (window.isSecureContext === false) return null;
  return (
    <Button
      data-dictate=""
      nativeClick
      type="button"
      variant="ghost"
      size="icon"
      onMouseDown={keepKeyboard}
      disabled={disabled || waiting}
      aria-label={label}
      aria-pressed={active}
      className={active ? 'text-err-ink' : undefined}
      title={label}
      onClick={() => void dictate()}
    >
      <MicIcon className="size-(--vis-icon-action)" />
    </Button>
  );
}
