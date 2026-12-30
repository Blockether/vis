import { useEffect, useRef } from 'react';
import { Button } from '@/components/ui/button';
import { LiveVoiceIcon, MicIcon } from '../../components/icons';
import { keepKeyboard } from '../../lib/keyboard';
import { microphonePermission, opensWithoutPrompt } from '../../lib/voice';
import type { SessionParts } from './model';

/** The microphone grant. `state` stays live, so the press reads it without a round trip. */
function useMicrophoneGrant() {
  const grant = useRef<PermissionStatus | null>(null);
  useEffect(() => {
    void microphonePermission().then((found) => {
      grant.current = found;
    });
  }, []);
  return grant;
}

// A pointer that only crosses the button does not open the microphone.
const HOVER_MS = 80;
// A pointer that rests on the button does not keep it open.
const HOVER_LIMIT_MS = 10_000;

export function VoiceControls({
  route: { sid },
  conversation: { isArchived },
  voiceState: {
    dictationPressRef,
    dictationPressedRef,
    settleDictationPress,
    voicePhase,
    liveVoiceActive,
    voiceStarting,
    recordingRef,
    voiceAcquisitionRef,
  },
  voiceCapabilities: { voiceSupported, voiceModel },
  voiceCapture: { toggleVoice },
  handsFreeVoice: { switchVoiceMode },
}: Pick<SessionParts, 'route' | 'conversation' | 'voiceState' | 'voiceCapabilities' | 'voiceCapture' | 'handsFreeVoice'>) {
  const microphoneGrant = useMicrophoneGrant();
  // A mouse is over the button before it presses. The microphone opens then, so the recording has the second
  // before the press.
  const hoverRef = useRef<{ timer: number; start?: () => void } | null>(null);
  const dropHover = () => {
    if (!hoverRef.current) return;
    window.clearTimeout(hoverRef.current.timer);
    hoverRef.current = null;
  };
  const openPress = () => new Promise<boolean>((resolve) => {
    dictationPressRef.current = resolve;
  });
  const enter = () => {
    dropHover();
    const isBusy = () => recordingRef.current || dictationPressRef.current || voiceAcquisitionRef.current;
    if (voicePhase !== 'idle' || isBusy() || !opensWithoutPrompt(microphoneGrant.current)) return;
    hoverRef.current = { timer: window.setTimeout(() => {
      if (isBusy()) return;
      const start = new Promise<void>((resolve) => {
        hoverRef.current = { start: resolve, timer: window.setTimeout(leave, HOVER_LIMIT_MS) };
      });
      void toggleVoice(openPress(), start);
    }, HOVER_MS) };
  };
  const leave = () => {
    dropHover();
    settleDictationPress(false);
  };
  const leaveRef = useRef(leave);
  useEffect(() => {
    leaveRef.current = leave;
  });
  useEffect(() => () => leaveRef.current(), [sid]);
  return (
    <>
      {voiceSupported && (
        <Button
          variant={voicePhase === 'recording' ? 'composer-recording' : voiceStarting ? 'composer-starting' : 'composer'}
          onMouseDown={keepKeyboard}
          onPointerDown={(event) => {
            dictationPressedRef.current = false;
            const start = hoverRef.current?.start;
            dropHover();
            if (start) {
              if (event.button === 0 && voiceAcquisitionRef.current) {
                start();
                return;
              }
              settleDictationPress(false);
            }
            if (event.button !== 0 || recordingRef.current || dictationPressRef.current || !voiceSupported) return;
            // The prompt takes the pointer and would cancel the press. The click asks instead.
            if (microphoneGrant.current && microphoneGrant.current.state !== 'granted') return;
            void toggleVoice(openPress());
          }}
          onPointerEnter={(event) => {
            if (event.pointerType === 'mouse' && !event.buttons) enter();
          }}
          onPointerUp={() => {
            if (!dictationPressRef.current) return;
            settleDictationPress(true);
            dictationPressedRef.current = true;
          }}
          onPointerLeave={leave}
          onPointerCancel={leave}
          onClick={() => {
            if (dictationPressedRef.current) {
              dictationPressedRef.current = false;
              return;
            }
            // The keyboard can press the button while the pointer rests on it.
            const start = hoverRef.current?.start;
            dropHover();
            if (start && voiceAcquisitionRef.current) {
              start();
              settleDictationPress(true);
              return;
            }
            void toggleVoice();
          }}
          disabled={liveVoiceActive || voicePhase === 'transcribing' || voiceModel?.status === 'downloading'}
          aria-label={
            voiceStarting ? 'Starting microphone' : voicePhase === 'recording' ? 'Finish dictation' : 'Dictate message'
          }
          title="Dictate message"
        >
          <MicIcon />
        </Button>
      )}
      {/* Hands-free voice has its own button; the microphone only dictates. */}
      {voiceSupported && (
        <Button
          variant="composer"
          onMouseDown={keepKeyboard}
          onClick={() => void switchVoiceMode()}
          disabled={isArchived}
          aria-label="Start hands-free voice"
          title="Hands-free voice"
        >
          <LiveVoiceIcon />
        </Button>
      )}
    </>
  );
}
