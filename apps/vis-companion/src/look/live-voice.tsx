import { useEffect } from 'react';
import { LiveVoicePanelContent } from '../components/LiveVoicePanel';
import { LiveVoiceSpeech } from '../components/LiveVoiceSpeech';
import type { LiveVoiceView } from '../lib/live-voice';
import type { VoiceModel } from '../lib/wire.generated';
import { voiceCapabilities } from '../test-live-voice';

const noop = () => undefined;

const MODELS: Partial<Record<string, VoiceModel>> = {
  'no-speech': { status: 'absent', engine: 'pokka-local' },
  downloading: { status: 'downloading', engine: 'pokka-local', progress: 42 },
  'download-failed': { status: 'failed', engine: 'pokka-local', error: 'The disk is full.' },
};

/** A live voice whose gateway has no speech model. */
const SILENT: LiveVoiceView = {
  phase: 'live', muted: false, outputMuted: true, speaks: false, transcript: '', final: false,
  state: {
    voice_session_id: 'v', capture_generation: 1, output_epoch: 0,
    capture: 'live', utterance: 'idle', agent: 'idle', output: 'muted',
  },
  turnId: null, message: null, reconciled: false, receipts: [],
};

function speechClient(model: VoiceModel) {
  return {
    liveVoiceCapabilities: async () => voiceCapabilities(),
    speechModel: async () => model,
  };
}
const CLIENTS = new Map(Object.entries(MODELS).flatMap(([state, model]) => (model ? [[state, speechClient(model)] as const] : [])));

/** The hands-free voice panel above the composer. States: failed, connecting and the three of a missing speech model. */
export function LiveVoiceScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(ready, [ready]);
  const isFailed = state === 'failed';
  const client = CLIENTS.get(state);
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <LiveVoicePanelContent
        view={client ? SILENT : null}
        connecting={!isFailed && !client}
        disabled={false}
        reason={isFailed ? 'Install GigaAM with FireRedVAD for live speech recognition.' : null}
        speechNotice={client && <LiveVoiceSpeech client={client} view={SILENT} onReady={noop} />}
        onStart={noop}
        onMute={noop}
        onOutputMute={noop}
        onStopSpeech={noop}
        onCancelTask={noop}
        onEnd={noop}
        onDismiss={noop}
      />
    </div>
  );
}
