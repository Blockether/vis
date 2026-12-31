import { useCallback, useEffect, useRef, useState } from 'react';
import { useDictation, useReportDictation } from '@/lib/dictation';
import { DictationSocket } from '@/lib/dictation-socket';
import { isLiveVoiceActive, isLiveVoiceOf, useLiveVoice } from '@/lib/live-voice-owner';
import type { StatusLine } from '@/components/StatusLines/StatusLines';
import type { VoiceDownload } from '@/lib/live-voice-model';
import { speechOutput } from '@/lib/speech';
import type { VoiceProgress } from '@/lib/types';
import type { Capabilities, CapabilitySpeechModel, VoiceModel } from '@/lib/wire.generated';
import type { WavRecording } from '@/lib/voice';
import type { SessionParts } from './model';
import { shelveDictation, trackDictationAudio } from './voice-mailbox';

/** A microphone that opens. `closed` is there while only the pointer is over the button: it settles at the end. */
export type VoiceAcquisition = { cancelled: boolean; closed?: Promise<void> };

export function useVoiceState({
  route: { client, sid },
  draftAttachments: { setComposerNotice },
}: Pick<SessionParts, 'route' | 'draftAttachments'>) {
  // Seeded from the same cached capabilities as the composer above, so the mic
  // button is there on the first frame instead of arriving a round-trip late.
  const securePage = window.isSecureContext !== false;
  // Dictation starts capture on press, so the first word is not lost. The click
  // that follows the release must not stop it again.
  const dictationPressRef = useRef<((tap: boolean) => void) | null>(null);
  const dictationPressedRef = useRef(false);
  const settleDictationPress = (tap: boolean) => {
    dictationPressRef.current?.(tap);
    dictationPressRef.current = null;
  };
  const [voicePhase, setVoicePhase] = useState<'idle' | 'recording' | 'transcribing'>('idle');
  const [dictationPreview, setVoicePreview] = useState('');
  const readingRef = useRef<{ pending?: Promise<void>; words?: string; bytes?: number; rows?: { end: number; words: string }[] } | null>(null);
  const voicePhaseRef = useRef(voicePhase);
  const retryPendingVoiceRef = useRef<(() => Promise<void>) | null>(null);
  const [liveVoiceActive, setLiveVoiceActive] = useState(false);
  // The model that a hands-free start waits for.
  const [speechDownload, setSpeechDownload] = useState<VoiceDownload | null>(null);
  const [voiceFailure, setVoiceFailure] = useState<StatusLine | null>(null);
  const [voiceToolbar, setVoiceToolbar] = useState<HTMLDivElement | null>(null);
  const [voiceEnd, setVoiceEnd] = useState<HTMLDivElement | null>(null);
  const [voiceControlsTarget, setVoiceControlsTarget] = useState<HTMLDivElement | null>(null);
  const [voiceStarting, setVoiceStarting] = useState(false);
  const voiceAcquisitionRef = useRef<VoiceAcquisition | null>(null);
  const voiceHandoffRef = useRef<object | null>(null);
  const voiceVisitRef = useRef(0);
  const voiceMountedRef = useRef(true);
  const [liveVoiceRequest, setLiveVoiceRequest] = useState({ sid, count: 0 });
  // The device voice outlives this screen: it shows here again on return.
  const dictation = useDictation();
  const reportDictation = useReportDictation();
  const dictatingElsewhere = dictation && (dictation.client.base !== client.base || dictation.sid !== sid);
  const deviceVoice = useLiveVoice();
  const isVoiceHere = isLiveVoiceOf(deviceVoice, client.base, sid);
  const isVoiceElsewhere = isLiveVoiceActive(deviceVoice) && !isVoiceHere;
  const isVoicePanelShown = (liveVoiceRequest.sid === sid && liveVoiceRequest.count > 0) || isVoiceHere;
  // Where the transcription IS, straight from the gateway job. Null means the
  // engine has not reported yet (the bytes are still leaving this phone).
  const [voiceProgress, setVoiceProgress] = useState<VoiceProgress | null>(null);
  const [voiceRequested, setVoiceRequested] = useState(false);
  const recordingRef = useRef<(WavRecording & { socket?: DictationSocket }) | null>(null);
  // The outbox of the session that started the recording, not of the one on screen.
  const recordingMailboxRef = useRef('');
  // Leaving the screen used to cancel the recording: the words were lost and the mic went
  // quiet with no notice. A dev Fast Refresh did the same on every edit. Keep the audio in
  // its session's outbox. A screen that stays mounted transcribes it at once.
  const shelveRecording = useCallback((stayed: boolean) => {
    const recording = recordingRef.current;
    recordingRef.current = null;
    if (!recording) return;
    const shelved = shelveDictation(recording, recordingMailboxRef.current);
    trackDictationAudio(shelved.then(() => undefined));
    void shelved.then((saved) => {
      if (!stayed || !voiceMountedRef.current) return;
      voicePhaseRef.current = 'idle';
      setVoicePhase('idle');
      setVoicePreview('');
      if (!saved) return;
      setComposerNotice('Dictation stopped when the screen reloaded — transcribing what was said.');
      void retryPendingVoiceRef.current?.();
    });
  }, [setComposerNotice]);
  // Dictation that was already captured but not yet turned into text. A
  // backgrounded webview loses the network mid-request, and dropping the blob
  // there would throw away a finished sentence.
  const pendingVoiceRef = useRef<Blob | null>(null);
  const [voiceFailures, setVoiceFailures] = useState(0);

  return {
    securePage, dictationPressRef, dictationPressedRef, settleDictationPress, voicePhase, setVoicePhase,
    dictationPreview, setVoicePreview, readingRef, voicePhaseRef, retryPendingVoiceRef, liveVoiceActive,
    voiceFailure, setVoiceFailure, setLiveVoiceActive, speechDownload, setSpeechDownload, voiceToolbar, setVoiceToolbar, voiceEnd, setVoiceEnd, voiceControlsTarget, setVoiceControlsTarget,
    voiceStarting, setVoiceStarting, voiceAcquisitionRef, voiceHandoffRef, voiceVisitRef, voiceMountedRef,
    liveVoiceRequest, setLiveVoiceRequest, reportDictation, dictatingElsewhere, deviceVoice, isVoiceHere,
    isVoiceElsewhere, isVoicePanelShown, voiceProgress, setVoiceProgress, voiceRequested,
    setVoiceRequested, recordingRef, recordingMailboxRef, shelveRecording, pendingVoiceRef, voiceFailures,
    setVoiceFailures,
  };
}

/** The listening model of a machine. Its capabilities do not name the engine. */
type ListeningModel = CapabilitySpeechModel & Partial<Pick<VoiceModel, 'engine'>>;

export function useVoiceCapabilities({
  route: { client, sid },
  turnState: { connected },
  readStatus: { isActive },
  draftAttachments: { setComposerNotice },
  voiceState: { securePage },
}: Pick<SessionParts, 'route' | 'turnState' | 'readStatus' | 'draftAttachments' | 'voiceState'>) {
  // Capabilities are a per-GATEWAY fact (attachment limits, media types, whether
  // voice exists at all) that the composer is built out of. Starting from `null`
  // meant every re-entry painted a composer whose `+` and microphone only
  // appeared once the round-trip landed — the icons visibly popping in on a
  // screen that otherwise restored instantly. Seed from the last payload this
  // gateway answered: same paint-then-revalidate rule as session/transcript.
  const [capabilities, setCapabilities] = useState<Capabilities | null>(() =>
    client.cachedCapabilities(),
  );
  const [voiceEnabled, setVoiceEnabled] = useState(
    () => !client.isMember && (client.cachedCapabilities()?.features.voice.enabled ?? false),
  );
  const voiceSupported = securePage && voiceEnabled;
  const [voiceModel, setVoiceModel] = useState<ListeningModel | null>(
    () => client.isMember ? null : client.cachedCapabilities()?.features.voice.model ?? null,
  );

  const chosenAsrEngine = useCallback(
    async (snapshot?: Capabilities | null): Promise<string | null> => {
      const requested = (await speechOutput.settings()).asrEngine;
      if (!requested) return null;
      const engines = snapshot?.features.voice.engines;
      return engines && !engines.some((engine) => engine.id === requested) ? null : requested;
    },
    [],
  );
  // Capabilities belong to the MACHINE, not this session. The client shares one
  // fresh answer (and one in-flight read) across every composer; reconnecting only
  // gives this mounted screen a chance to consume a refresh from the fleet cache.
  useEffect(() => {
    const controller = new AbortController();
    let active = true;
    if (client.isMember) {
      // Personal sessions need the advertised file limits, not voice services.
      void client.capabilities(controller.signal).then((next) => {
        if (active && next) setCapabilities(next);
      }).catch(() => undefined);
      return () => {
        active = false;
        controller.abort();
      };
    }
    // Probe the live answer first, then a voice-model answer, then the cache.
    const probe = async () => {
      const next = await client.capabilities(controller.signal);
      if (active && next) setCapabilities(next);
      const engine = await chosenAsrEngine(next);
      const model = engine
        ? await client.voiceModel({ signal: controller.signal, engine })
        : next.features.voice.model;
      return { next, model };
    };
    const fallback = async () => {
      const engine = await chosenAsrEngine(client.cachedCapabilities());
      return client.voiceModel({ signal: controller.signal, engine });
    };
    void probe()
      .then(({ next, model }) => {
        if (!active) return;
        setVoiceEnabled(next.features.voice.enabled);
        setVoiceModel(model);
      })
      .catch(() =>
        fallback()
          .then((model) => {
            if (!active) return;
            // An ANSWER of `unavailable` is the gateway saying it has no voice
            // extension — that one is authoritative and does hide the mic.
            setVoiceEnabled(model.status !== 'unavailable');
            setVoiceModel(model);
          })
          .catch(() => {
            if (!active) return;
            // Both probes failed to ARRIVE: that is a transport verdict about the
            // network, not about the gateway's features. Keep the last answer this
            // gateway actually gave instead of inventing "voice is gone".
            const cached = client.cachedCapabilities()?.features.voice;
            setVoiceEnabled(cached?.enabled ?? false);
            setVoiceModel(cached?.model ?? { status: 'unavailable' });
          }),
      );
    return () => {
      active = false;
      controller.abort();
    };
  }, [chosenAsrEngine, client, connected]);

  // WHICH machine speaks, for as long as this session is the one on screen.
  //
  // The router in `speech.ts` is device-global and has no idea which conversation is
  // open, so the screen that does hands it a speaker and takes it back on the way out.
  // Nothing here decides WHETHER the machine speaks - that is the reader's stored
  // choice - and a machine that cannot speak right now falls back to this device, which
  // is why the notice goes to the composer rather than to a thrown error.
  useEffect(() => {
    speechOutput.setGateway(
      {
        speak: (text, voiceId, engineId) =>
          client.speakText(sid, text, { voice: voiceId, engine: engineId }),
      },
      setComposerNotice,
    );
    return () => speechOutput.setGateway(null);
  }, [client, sid, setComposerNotice]);

  useEffect(() => {
    if (!isActive || !voiceSupported || voiceModel?.status !== 'downloading') return;
    let inflight = false;
    const timer = window.setInterval(() => {
      // Same anti-stacking rule as the reconcile poll: one request in flight,
      // and nothing at all while the app is backgrounded.
      if (inflight || document.visibilityState === 'hidden') return;
      inflight = true;
      void chosenAsrEngine(capabilities)
        .then((engine) => client.voiceModel({ engine: engine ?? capabilities?.features.voice.selected }))
        .then(setVoiceModel)
        .catch(() => undefined)
        .finally(() => {
          inflight = false;
        });
    }, 2000);
    return () => window.clearInterval(timer);
  }, [capabilities, chosenAsrEngine, client, isActive, voiceModel?.status, voiceSupported]);

  return { capabilities, voiceSupported, voiceModel, setVoiceModel, chosenAsrEngine };
}
