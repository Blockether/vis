import { useEffect, useRef, useState, type ChangeEvent } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { keepKeyboard } from '../lib/keyboard';
import { startWavRecording, type WavRecording } from '../lib/voice';
import { MicIcon, PlusIcon } from './icons';
import { Button } from '@/components/ui/button';

/** Where the microphone is during dictation. */
type QueueEditPhase = 'idle' | 'starting' | 'recording' | 'transcribing';

export type QueueEditToolsProps = {
  client: GatewayClient;
  sid: string;
  /** Files the picker handed over. The owner gates and uploads them with its own row. */
  onFiles: (files: File[]) => void;
  /** Dictated text. The owner inserts it into the message it edits. */
  onText: (text: string) => void;
  onError: (error: string) => void;
  /** True from the first microphone press until the transcript lands or fails. */
  onBusy: (busy: boolean) => void;
};

/**
 * The queue edit popup's own attach and dictate controls. They belong to the row
 * being edited, not to the composer: the files and the words go back to that row
 * through the callbacks, so nothing here writes the main draft. The component
 * shows dictation only on secure pages.
 */
export function QueueEditTools({
  client,
  sid,
  onFiles,
  onText,
  onError,
  onBusy,
}: QueueEditToolsProps) {
  const picker = useRef<HTMLInputElement>(null);
  const mounted = useRef(true);
  const recording = useRef<WavRecording | null>(null);
  const [phase, setPhase] = useState<QueueEditPhase>('idle');
  // The owner hears about a busy change, not about every phase inside one dictation.
  const busy = useRef(false);

  const enter = (next: QueueEditPhase) => {
    setPhase(next);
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

  function receiveFiles(event: ChangeEvent<HTMLInputElement>) {
    const input = event.currentTarget;
    const files = Array.from(input.files ?? []);
    // The input keeps no state of its own: the same file must be pickable twice.
    input.value = '';
    if (files.length) onFiles(files);
  }

  const waiting = phase === 'starting' || phase === 'transcribing';
  const recordingNow = phase === 'recording';

  return (
    <>
      <input
        ref={picker}
        type="file"
        aria-label="Choose files to attach"
        multiple
        className="hidden"
        onChange={receiveFiles}
      />
      <Button
        variant="ghost"
        size="icon"
        onMouseDown={keepKeyboard}
        disabled={waiting}
        aria-label="Attach files"
        title="Attach files"
        onClick={() => picker.current?.click()}
      >
        <PlusIcon className="size-4" />
      </Button>
      {window.isSecureContext !== false && (
        <Button
          variant="ghost"
          size="icon"
          onMouseDown={keepKeyboard}
          disabled={waiting}
          aria-label={recordingNow ? 'Finish dictation' : 'Dictate'}
          title={recordingNow ? 'Finish dictation' : 'Dictate'}
          onClick={() => void dictate()}
        >
          <MicIcon className="size-4" />
        </Button>
      )}
    </>
  );
}
