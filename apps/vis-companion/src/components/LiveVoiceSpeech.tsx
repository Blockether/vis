import { useEffect, useEffectEvent, useState } from 'react';
import { Button } from '@/components/ui/button';
import type { GatewayClient } from '../lib/gateway';
import type { LiveVoiceGateway, LiveVoiceView } from '../lib/live-voice';
import type { VoiceModel } from '../lib/wire.generated';

export type SpeechModelSource = Pick<GatewayClient, 'speechModel'>;

/** How often a download refreshes its progress. */
const POLL_MS = 1200;

/** A restart of the voice loses speech that is open and answers that are due. */
function isBetweenRequests({ state }: LiveVoiceView): boolean {
  return state !== null
    && (state.agent === 'idle' || state.agent === 'terminal')
    && state.utterance !== 'open' && state.utterance !== 'provisional' && state.utterance !== 'final';
}

/** What the notice says, and the word of its button. No button while there is nothing to do. */
function speechNotice(model: VoiceModel | null, error: string | null, isFresh: boolean): { text: string; action?: string } | null {
  if (error) return { text: `The voice did not download. ${error}`, action: 'Try again' };
  switch (model?.status) {
    case undefined:
      return null;
    case 'absent':
      return { text: 'Vis cannot speak yet. The voice model is not on this gateway.', action: 'Download voice' };
    case 'downloading':
      return {
        text: `Downloading the voice${typeof model.progress === 'number' ? `, ${Math.round(model.progress)}%` : ''}. Answers stay in text until then.`,
      };
    case 'failed':
      return { text: `The voice did not download. ${model.error ?? ''}`.trim(), action: 'Try again' };
    case 'ready':
      return isFresh
        ? { text: 'The voice is ready. Vis speaks after this request.' }
        : { text: 'The voice is ready.', action: 'Turn on speech' };
    case 'unavailable':
      return { text: 'This gateway cannot speak. Answers stay in text.' };
  }
}

/** Why a live voice answers in text, with the download that lets it speak. */
export function LiveVoiceSpeech({ client, view, onReady }: {
  client: Pick<LiveVoiceGateway, 'liveVoiceCapabilities'> & SpeechModelSource;
  view: LiveVoiceView;
  /** Starts the voice again, now with speech. */
  onReady: () => void;
}) {
  const [engine, setEngine] = useState<string | null>(null);
  const [model, setModel] = useState<VoiceModel | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [isAsking, setAsking] = useState(false);
  // Only a model that arrives while this notice is open restarts the voice, so a restart cannot loop.
  const [isAwaited, setAwaited] = useState(false);
  const restart = useEffectEvent(onReady);
  const take = (next: VoiceModel) => {
    setModel(next);
    if (next.status !== 'ready') setAwaited(true);
  };
  const takeModel = useEffectEvent(take);

  useEffect(() => {
    const controller = new AbortController();
    void (async () => {
      const { engines } = await client.liveVoiceCapabilities(controller.signal);
      const next = await client.speechModel({ engine: engines.tts.engine, signal: controller.signal });
      if (controller.signal.aborted) return;
      setEngine(engines.tts.engine);
      takeModel(next);
    })().catch(() => {
      // The voice itself works. Without this answer the notice only stays away.
    });
    return () => controller.abort();
  }, [client]);

  const isDownloading = model?.status === 'downloading';
  useEffect(() => {
    if (!isDownloading || !engine) return;
    const controller = new AbortController();
    const timer = setInterval(() => {
      // A missed reading is no failure of the download. The next one asks again.
      client.speechModel({ engine, signal: controller.signal }).then((next) => {
        if (!controller.signal.aborted) takeModel(next);
      }, () => undefined);
    }, POLL_MS);
    return () => {
      clearInterval(timer);
      controller.abort();
    };
  }, [client, engine, isDownloading]);

  const isFresh = isAwaited && model?.status === 'ready';
  const canRestart = isFresh && isBetweenRequests(view);
  useEffect(() => {
    if (canRestart) restart();
  }, [canRestart]);

  const licenses = model?.licenses ?? [];
  const download = async () => {
    setAsking(true);
    setError(null);
    await client.speechModel({ start: true, engine }).then(take, (cause: unknown) => {
      setError(cause instanceof Error ? cause.message : 'The gateway did not answer.');
    });
    setAsking(false);
  };
  const notice = speechNotice(model, error, isFresh);
  if (!notice) return null;
  const needsTerms = licenses.length > 0 && model?.status !== 'ready';
  return (
    <div className="flex min-h-(--layout-queue-row) items-center gap-(--layout-gap) face-app type-detail">
      <p role="status" className="min-w-0 flex-1">
        {notice.text}{needsTerms && notice.action ? ' Accept its terms in the speech settings.' : ''}
      </p>
      {notice.action && !needsTerms && (
        <Button size="inline" className="shrink-0" disabled={isAsking} onClick={() => (model?.status === 'ready' && !error ? onReady() : void download())}>
          {notice.action}
        </Button>
      )}
    </div>
  );
}
