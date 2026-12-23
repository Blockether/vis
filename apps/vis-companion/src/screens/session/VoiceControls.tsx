import { useEffect, useRef } from 'react';
import { Button } from '@/components/ui/button';
import { LiveVoiceIcon, MicIcon } from '../../components/icons';
import { keepKeyboard } from '../../lib/keyboard';
import { microphonePermission } from '../../lib/voice';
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

export function VoiceControls({
  conversation: { isArchived },
  voiceState: {
    dictationPressRef,
    dictationPressedRef,
    settleDictationPress,
    voicePhase,
    liveVoiceActive,
    voiceStarting,
    recordingRef,
  },
  voiceCapabilities: { voiceSupported, voiceModel },
  voiceCapture: { toggleVoice },
  handsFreeVoice: { switchVoiceMode },
}: Pick<SessionParts, 'conversation' | 'voiceState' | 'voiceCapabilities' | 'voiceCapture' | 'handsFreeVoice'>) {
  const microphoneGrant = useMicrophoneGrant();
  return (
    <>
      {voiceSupported && (
        <Button
          variant={voicePhase === 'recording' ? 'composer-recording' : voiceStarting ? 'composer-starting' : 'composer'}
          onMouseDown={keepKeyboard}
          onPointerDown={(event) => {
            dictationPressedRef.current = false;
            if (event.button !== 0 || recordingRef.current || dictationPressRef.current || !voiceSupported) return;
            // The prompt takes the pointer and would cancel the press. The click asks instead.
            if (microphoneGrant.current && microphoneGrant.current.state !== 'granted') return;
            const press = new Promise<boolean>((resolve) => {
              dictationPressRef.current = resolve;
            });
            void toggleVoice(press);
          }}
          onPointerUp={() => {
            if (!dictationPressRef.current) return;
            settleDictationPress(true);
            dictationPressedRef.current = true;
          }}
          onPointerLeave={() => settleDictationPress(false)}
          onPointerCancel={() => settleDictationPress(false)}
          onClick={() => {
            if (dictationPressedRef.current) {
              dictationPressedRef.current = false;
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
