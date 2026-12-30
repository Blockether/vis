import { useLayoutEffect, useRef, useState } from 'react';

import type { GatewayClient } from '@/lib/gateway';
import { keepKeyboard } from '@/lib/keyboard';
import { startWavRecording, type WavRecording } from '@/lib/voice';
import { MicIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

/** Where the microphone is during dictation. */
type Phase = 'idle' | 'starting' | 'recording' | 'transcribing' | 'cancelling';

type Take = {
  request: AbortController;
  opening: boolean;
  interrupted: boolean;
  finishing: boolean;
  recording?: WavRecording;
};

function isWaiting(phase: Phase) {
  return phase === 'starting' || phase === 'transcribing' || phase === 'cancelling';
}

export type DictateButtonProps = {
  client: Pick<GatewayClient, 'transcribeVoice'>;
  sid: string | null;
  onText: (text: string) => void;
  onError: (error: string) => void;
  onBusy: (busy: boolean) => void;
  disabled?: boolean;
  onWaiting?: (waiting: boolean) => void;
};

export function DictateButton({ client, sid, onText, onError, onBusy, onWaiting, disabled }: DictateButtonProps) {
  const mounted = useRef(false);
  const take = useRef<Take | null>(null);
  const [phase, setPhase] = useState<Phase>('idle');
  const callbacks = useRef({ onText, onError, onBusy, onWaiting });
  const busy = useRef(false);

  useLayoutEffect(() => {
    callbacks.current = { onText, onError, onBusy, onWaiting };
  });

  function reportBusy(next: boolean) {
    if (busy.current === next) return;
    busy.current = next;
    callbacks.current.onBusy(next);
  }

  function enter(next: Phase) {
    if (!mounted.current) return;
    setPhase(next);
    callbacks.current.onWaiting?.(isWaiting(next));
    reportBusy(next !== 'idle' && next !== 'cancelling');
  }

  function retire(open: Take) {
    if (take.current !== open) return;
    take.current = null;
    enter('idle');
  }

  function cancel() {
    const open = take.current;
    if (!open || open.request.signal.aborted) return;
    open.request.abort();
    if (mounted.current) enter('cancelling');
    else reportBusy(false);
    // Pending microphone permission cannot be dismissed. Do not start a new take until
    // the old request returns and its microphone is released.
    if (open.recording) {
      void open.recording.cancel().catch(() => undefined).finally(() => retire(open));
    } else if (!open.opening) {
      retire(open);
    }
  }

  useLayoutEffect(() => {
    mounted.current = true;
    if (!take.current) setPhase('idle');
    return () => {
      mounted.current = false;
      cancel();
    };
  }, [client, sid]);

  useLayoutEffect(() => {
    if (disabled) cancel();
  }, [disabled]);

  const fail = (open: Take, cause: unknown) => {
    if (!open.request.signal.aborted) {
      callbacks.current.onError(cause instanceof Error ? cause.message : String(cause));
    }
  };

  const finish = async (open: Take) => {
    const recording = open.recording;
    const { signal } = open.request;
    if (!recording || open.finishing || signal.aborted) return;
    open.finishing = true;
    enter('transcribing');
    try {
      const wav = await recording.stop();
      signal.throwIfAborted();
      open.recording = undefined;
      const transcript = await client.transcribeVoice(sid, wav, { signal });
      signal.throwIfAborted();
      callbacks.current.onText(transcript.text);
    } catch (cause) {
      fail(open, cause);
    }
    if (!signal.aborted) retire(open);
  };

  const dictate = async () => {
    if (disabled) return;
    if (take.current) {
      await finish(take.current);
      return;
    }
    const open: Take = { request: new AbortController(), opening: true, interrupted: false, finishing: false };
    take.current = open;
    enter('starting');
    try {
      const recording = await startWavRecording({
        onInterrupted: () => {
          open.interrupted = true;
          void finish(open);
        },
      });
      open.opening = false;
      if (open.request.signal.aborted) {
        await recording.cancel();
        retire(open);
        return;
      }
      open.recording = recording;
      enter('recording');
      if (open.interrupted) await finish(open);
    } catch (cause) {
      fail(open, cause);
      retire(open);
    }
  };

  return <DictateControl disabled={disabled || isWaiting(phase)} active={phase === 'recording'} onClick={() => void dictate()} />;
}

export function DictateControl({ disabled, active, onClick }: { disabled?: boolean; active: boolean; onClick: () => void }) {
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
      disabled={disabled}
      aria-label={label}
      aria-pressed={active}
      className={active ? 'text-err-ink' : undefined}
      title={label}
      onClick={onClick}
    >
      <MicIcon className="size-(--icon-action)" />
    </Button>
  );
}
