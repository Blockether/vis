import { useEffect } from 'react';
import { LiveVoicePanelContent } from '../components/LiveVoicePanel';

const noop = () => undefined;

/** The hands-free voice panel above the composer. States: failed, connecting, downloading. */
export function LiveVoiceScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(ready, [ready]);
  const isFailed = state === 'failed';
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <LiveVoicePanelContent
        view={null}
        connecting={!isFailed}
        waiting={state === 'downloading' ? 'Downloading voice model · 42%' : null}
        disabled={false}
        reason={isFailed ? 'Install GigaAM with FireRedVAD for live speech recognition.' : null}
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
