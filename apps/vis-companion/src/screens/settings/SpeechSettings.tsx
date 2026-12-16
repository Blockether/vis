import { type ReactNode, useCallback, useEffect, useMemo, useRef, useState } from 'react';

import { GatewayClient, GatewayError } from '../../lib/gateway';
import type {
  GatewayCapabilities,
  SpeechPrefs,
  SpeechVoice,
  SpeechVoices,
  VoiceEngineAbsence,
  VoiceModelState,
} from '../../lib/types';
import {
  SPEECH_RATES,
  setSpeechAsrEngine,
  setSpeechDeviceVoice,
  setSpeechGatewayVoice,
  setSpeechRate,
  setSpeechTtsEngine,
} from '../../lib/storage';
import { speechOutput } from '../../lib/speech';
import { startWavRecording, type WavRecording } from '../../lib/voice';
import { DownloadIcon, MicIcon, PlayIcon, StopIcon, TrashIcon } from '../../components/icons';
import {
  bestDeviceVoices,
  deviceVoices,
  iosVoiceDownloadGuidance,
  type DeviceVoice,
} from '../../lib/speech-voices';
import { onWake } from '../../lib/wake';
import { SettingsChoiceDisclosure, SettingsChoiceGroup, SettingsDisclosure, SettingsItemList } from './SettingsSection';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Input } from '@/components/ui/input';
import { ItemChoiceCell, ItemConfirm } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import { SwipeActions } from '../../components/SwipeActions';
import { FormLabel, SettingsPanel } from './SettingsLayout';

function speechVoiceLabel(voice: SpeechVoice): string {
  return voice.label ?? voice.id;
}

/**
 * Voices for one engine, including local recording and file import for cloning engines.
 * A clip is uploaded only after the user confirms its name. Imported voices belong
 * to this machine. Engines without a speaking runtime do not render this panel.
 */
export function VoicesPanel({
  client,
  prefs,
  engine: requestedEngine,
  onChange,
}: {
  client: GatewayClient;
  prefs: SpeechPrefs;
  engine?: string | null;
  onChange: SaveSpeechPrefs;
}) {
  const engine = requestedEngine === undefined ? prefs.ttsEngine : requestedEngine;
  const [catalogue, setCatalogue] = useState<SpeechVoices | null>(null);
  const [isAbsent, setIsAbsent] = useState(false);
  const [err, setErr] = useState<string | null>(null);
  const [note, setNote] = useState<string | null>(null);
  const [clip, setClip] = useState<File | null>(null);
  const [voiceName, setVoiceName] = useState('');
  const [language, setLanguage] = useState('');
  const [says, setSays] = useState('');
  const [pending, setPending] = useState<string | null>(null);
  const [confirming, setConfirming] = useState<string | null>(null);
  const [confirmingInstall, setConfirmingInstall] = useState<string | null>(null);
  const fileRef = useRef<HTMLInputElement>(null);
  const canImport = catalogue?.engine?.is_voice_import === true;
  const [recording, setRecording] = useState<'starting' | 'recording' | 'stopping' | null>(null);
  const [recordingSeconds, setRecordingSeconds] = useState(0);
  const recordingRef = useRef<{ recorder: WavRecording | null } | null>(null);
  const cancelRecording = useCallback(() => {
    const take = recordingRef.current;
    recordingRef.current = null;
    void take?.recorder?.cancel().catch(() => {
      setErr("Could not release the microphone. Check this device's microphone access.");
    });
    setRecording(null);
  }, []);

  useEffect(() => {
    if (!canImport) return;
    return () => cancelRecording();
  }, [cancelRecording, client, engine, canImport]);

  useEffect(() => {
    if (recording !== 'recording') return;
    const started = Date.now();
    const timer = window.setInterval(() => {
      setRecordingSeconds(Math.floor((Date.now() - started) / 1000));
    }, 1000);
    return () => window.clearInterval(timer);
  }, [recording]);
  // Which voice this device is auditioning right now. One at a time on purpose: the
  // player has one output, so a second press replaces the sound instead of layering it.
  const [testText, setTestText] = useState('');
  const [playing, setPlaying] = useState<{
    voice: string | null;
    phase: 'loading' | 'playing';
  } | null>(null);
  const auditionRef = useRef<AbortController | null>(null);
  const cancelAudition = useCallback((resetControl = true) => {
    const controller = auditionRef.current;
    if (!controller) return;
    auditionRef.current = null;
    controller.abort();
    speechOutput.stop();
    if (resetControl) setPlaying(null);
  }, []);
  const load = useCallback(
    async (signal?: AbortSignal) => {
      try {
        const answer = await client.speechVoices({
          signal,
          engine,
        });
        if (signal) {
          if (signal.aborted) return;
        }
        setCatalogue(answer);
        setIsAbsent(false);
        setErr(null);
      } catch (e) {
        if (signal?.aborted) return;
        // A 501 means this gateway's built-in speech runtime is unavailable. That
        // is not worth a red banner because speech is not required to use Vis, so
        // the whole band goes away.
        if (e instanceof GatewayError && e.status === 501) {
          setIsAbsent(true);
          setCatalogue(null);
          setErr(null);
          return;
        }
        setErr((e as Error).message);
      }
    },
    [client, engine],
  );

  useEffect(() => {
    const controller = new AbortController();
    void load(controller.signal);
    return () => controller.abort();
  }, [load]);

  useEffect(() => () => cancelAudition(), [cancelAudition, client, engine]);

  useEffect(() => {
    if (!catalogue?.voices?.some((voice) => voice.model?.status === 'downloading')) return;
    const timer = window.setTimeout(() => void load(), ENGINE_POLL_MS);
    return () => window.clearTimeout(timer);
  }, [catalogue, load]);

  async function chooseVoice(id: string | null) {
    cancelAudition();
    await onChange(() => setSpeechGatewayVoice(id));
  }

  /** Samples and custom text share one cancellable preview; neither saves a preference. */
  async function playSample(voice?: SpeechVoice) {
    if (!voice && !canTest) return;
    cancelAudition();
    const controller = new AbortController();
    auditionRef.current = controller;
    const previewVoice = voice?.id ?? null;
    setPlaying({ voice: previewVoice, phase: 'loading' });
    setErr(null);
    const options = { signal: controller.signal, engine };
    const sample = () => voice
      ? client.speechVoiceSample(voice.id, options)
      : client.speakText(null, testText.trim(), { ...options, voice: selectedVoice?.id ?? null });
    const cancelled = () => controller.signal.aborted || auditionRef.current !== controller;
    await (async () => {
      try {
        const audio = await sample();
        if (cancelled()) return;
        setPlaying({ voice: previewVoice, phase: 'playing' });
        await speechOutput.playSample(audio);
      } catch (e) {
        if (cancelled()) return;
        setErr((e as Error).message);
      }
    })().finally(() => {
      if (auditionRef.current === controller) {
        auditionRef.current = null;
        setPlaying(null);
      }
    });
  }
  function chooseClip(file: File | null) {
    setClip(file);
    setNote(null);
    setErr(null);
    if (fileRef.current && !file) fileRef.current.value = '';
    if (file && !voiceName.trim()) {
      setVoiceName(
        file.name
          .replace(/\.[^.]+$/, '')
          .replace(/[_-]+/g, ' ')
          .trim(),
      );
    }
  }

  async function recordClip() {
    if (recordingRef.current) return;
    cancelAudition();
    const take: { recorder: WavRecording | null } = { recorder: null };
    recordingRef.current = take;
    setRecording('starting');
    setRecordingSeconds(0);
    setErr(null);
    setNote(null);
    try {
      const recorder = await startWavRecording({
        onInterrupted: () => {
          if (recordingRef.current !== take) return;
          cancelRecording();
          setErr('Recording interrupted. Record again or import an audio file.');
        },
      });
      if (recordingRef.current !== take) {
        await recorder.cancel();
        return;
      }
      take.recorder = recorder;
      setRecording('recording');
    } catch (e) {
      if (recordingRef.current !== take) return;
      recordingRef.current = null;
      setRecording(null);
      setErr(
        `${e instanceof Error ? e.message : 'Microphone could not start'}. Record again or import an audio file.`,
      );
    }
  }

  async function stopRecording() {
    const take = recordingRef.current;
    const recorder = take?.recorder;
    if (!recorder) return;
    take.recorder = null;
    setRecording('stopping');
    await (async () => {
      try {
        const audio = await recorder.stop();
        if (recordingRef.current !== take) return;
        chooseClip(new File([audio], 'My voice.wav', { type: 'audio/wav' }));
      } catch (e) {
        if (recordingRef.current !== take) return;
        setErr(
          `${e instanceof Error ? e.message : 'Recording could not be saved'}. Record again or import an audio file.`,
        );
      }
    })().finally(() => {
      if (recordingRef.current === take) {
        recordingRef.current = null;
        setRecording(null);
      }
    });
  }
  async function importClip() {
    if (!clip || !voiceName.trim()) return;
    setPending('import');
    setErr(null);
    const request = {
      name: voiceName.trim(),
      lang: language.trim() || undefined,
      text: says.trim() || undefined,
    };
    try {
      const voice = await client.importSpeechVoice(clip, request, { engine });
      chooseClip(null);
      setNote(`${speechVoiceLabel(voice)} can speak on this machine now.`);
      setVoiceName('');
      setLanguage('');
      setSays('');
      await load();
    } catch (e) {
      setErr((e as Error).message);
    }
    setPending(null);
  }

  async function forget(voice: SpeechVoice) {
    cancelAudition();
    setPending(voice.id);
    try {
      await client.forgetSpeechVoice(voice.id, { engine });
      setConfirming(null);
      setNote(null);
      await load();
    } catch (e) {
      setErr((e as Error).message);
    }
    setPending(null);
  }

  async function prepareVoice(voice: SpeechVoice, isLicenseAccepted: boolean) {
    const label = speechVoiceLabel(voice);
    setPending(`install:${voice.id}`);
    setErr(null);
    try {
      const state = await client.speechModel({
        start: true,
        engine,
        voice: voice.id,
        isLicenseAccepted,
      });
      setConfirmingInstall(null);
      if (state.status === 'failed') {
        if (state.error == null) setErr(`Could not download ${label}.`);
        else setErr(state.error);
        setNote(null);
      } else {
        if (state.status === 'ready') setNote(`${label} is ready.`);
        else setNote(`${label} is downloading.`);
      }
      await load();
    } catch (e) {
      setErr((e as Error).message);
    }
    setPending(null);
  }

  if (isAbsent) return null;

  const voices = catalogue?.voices ?? [];
  const selectedVoice = voices.find((voice) => voice.id === prefs.gatewayVoice);
  const isTesting = playing?.voice === null;
  const canTest =
    !!catalogue &&
    !!testText.trim() &&
    !recording &&
    !pending &&
    (!selectedVoice?.model || selectedVoice.model.status === 'ready');

  return (
    <SettingsChoiceGroup label="Voices" isNested>
      <div className="divide-y divide-edge">
        {(err || note) && (
          <div className="space-y-2 py-3 pl-6 pr-3">
            {err && <Alert variant="destructive">{err}</Alert>}
            {note && <Alert variant="default">{note}</Alert>}
          </div>
        )}

        {catalogue === null && !err && (
          <p className="px-3 py-5 sm:px-4">
            <Text variant="description">Reading this machine's voices…</Text>
          </p>
        )}

        {catalogue && voices.length === 0 && (
          <p className="px-3 py-3 sm:px-4">
            <Text variant="description">
              {canImport ? 'No custom voices yet.' : 'This engine speaks in no named voice.'}
            </Text>
          </p>
        )}

        {voices.length > 0 && (
          <ItemChoiceCell
            className="w-full"
            isLeaf
            title="Engine default"
            sub="whatever this machine picks"
            selected={prefs?.gatewayVoice == null}
            onClick={() => void chooseVoice(null)}
          />
        )}

        {voices.map((voice) => {
          const name = voice.label ?? voice.id;
          const isPlaying = playing?.voice === voice.id;
          const model = voice.model;
          const canPrepare = model?.status === 'absent' || model?.status === 'failed';
          const isDownloading = model?.status === 'downloading';
          const hasDownloadAction = canPrepare || isDownloading;
          const modelWord =
            model?.status === 'downloading'
              ? `${model.phase === 'extracting' ? 'unpacking' : 'downloading'}${
                  typeof model.progress === 'number' ? ` ${Math.round(model.progress)}%` : ''
                }`
              : model?.status === 'absent'
                ? 'not downloaded yet'
                : model?.status === 'failed'
                  ? 'failed'
                  : model?.status === 'ready'
                    ? 'ready'
                    : null;
          // Once the model is local, a ready or cheap-to-prepare sample can be heard without
          // changing the choice. Until then, the model download is the row's leading action.
          const canHear = !!(voice.is_sample_ready || voice.is_sample_preparable);
          const leadingAction = hasDownloadAction
            ? {
                label: isDownloading
                  ? `Downloading ${name}`
                  : model?.status === 'failed'
                    ? `Retry download ${name}`
                    : `Download ${name}`,
                icon: <DownloadIcon className="size-3" />,
                disabled: isDownloading || pending === `install:${voice.id}`,
                onClick: () => {
                  cancelAudition();
                  if (!canPrepare) return;
                  if (voice.is_opt_in) setConfirmingInstall(voice.id);
                  else void prepareVoice(voice, false);
                },
              }
            : canHear
              ? {
                  label: isPlaying ? `Stop the sample of ${name}` : `Play a sample of ${name}`,
                  icon: isPlaying ? (
                    <StopIcon className="size-3" />
                  ) : (
                    <PlayIcon className="size-3" />
                  ),
                  onClick: () => {
                    if (isPlaying) cancelAudition();
                    else void playSample(voice);
                  },
                }
              : undefined;
          return (
            <div key={voice.id}>
              <SwipeActions
                label={name}
                alignMenuWithHeader
                actions={
                  voice.is_imported && confirming !== voice.id
                    ? [
                        {
                          key: 'forget',
                          label: 'Forget',
                          name: `Forget ${name}`,
                          icon: <TrashIcon />,
                          tone: 'danger',
                          onSelect: () => setConfirming(voice.id),
                        },
                      ]
                    : []
                }
              >
                <ItemChoiceCell
                  className="w-full min-w-0"
                  isLeaf
                  title={name}
                  sub={[
                    voice.language,
                    voice.is_imported ? 'imported here' : (modelWord ?? 'ships with the engine'),
                  ]
                    .filter(Boolean)
                    .join(' · ')}
                  selected={prefs?.gatewayVoice === voice.id}
                  showSelectionMark={!model || model.status === 'ready'}
                  leadingAction={leadingAction}
                  disabled={!!model && model.status !== 'ready'}
                  onClick={() => {
                    void chooseVoice(voice.id);
                    if (canHear) void playSample(voice);
                  }}
                />
              </SwipeActions>
              {model?.status === 'failed' && model.error && (
                <div className="border-t border-edge-strong p-3">
                  <Alert variant="destructive">{model.error}</Alert>
                </div>
              )}
              {confirmingInstall === voice.id && (
                <div className="border-t border-edge-strong">
                  <div className="space-y-2 px-3 pt-3 sm:px-4">
                    <LicenceNotice
                      notice={voice.notice}
                      licence={voice.license}
                      source={voice.source_url}
                    />
                  </div>
                  <ItemConfirm
                    question={`Accept ${voice.license ?? 'these terms'} and download ${voice.label ?? voice.id}?`}
                    confirmLabel="Accept and download"
                    isBusy={pending === `install:${voice.id}`}
                    onKeep={() => setConfirmingInstall(null)}
                    onConfirm={() => void prepareVoice(voice, true)}
                  />
                </div>
              )}
              {confirming === voice.id && (
                <ItemConfirm
                  question={`Forget ${voice.label ?? voice.id}?`}
                  confirmLabel="Forget"
                  isBusy={pending === voice.id}
                  onKeep={() => setConfirming(null)}
                  onConfirm={() => void forget(voice)}
                />
              )}
            </div>
          );
        })}
      </div>

      {catalogue && (
        <form
          className="space-y-3 border-t border-edge-strong px-3 py-3 sm:px-4"
          onSubmit={(event) => {
            event.preventDefault();
            if (!isTesting) void playSample();
          }}
        >
          <div className="grid grid-cols-[minmax(0,1fr)_auto] items-end gap-3">
            <FormLabel label="Test">
              <Input
                aria-label="Text to synthesize"
                placeholder="Type something to hear in this voice"
                value={testText}
                onChange={(event) => setTestText(event.target.value)}
              />
            </FormLabel>
            {isTesting ? (
              <Button
                type="button"
                variant="outline"
                size="panel"
                onClick={() => cancelAudition()}
              >
                <span className="flex items-center gap-2">
                  <StopIcon className="size-3" />
                  Stop test
                </span>
              </Button>
            ) : (
              <Button
                type="button"
                onClick={() => void playSample()}
                variant="outline"
                size="panel"
                disabled={!canTest}
              >
                <span className="flex items-center gap-2">
                  <PlayIcon className="size-3" />
                  Test
                </span>
              </Button>
            )}
          </div>
          {isTesting && (
            <Text as="p" variant="description" role="status">
              {playing.phase === 'loading' ? 'Synthesizing…' : 'Playing…'}
            </Text>
          )}
        </form>
      )}

      {canImport && (
        <>
          <input
            ref={fileRef}
            type="file"
            accept="audio/*"
            className="hidden"
            aria-label="Recording to import as a voice"
            onChange={(event) => chooseClip(event.target.files?.[0] ?? null)}
          />
          {clip === null ? (
            <div className="space-y-3 px-3 py-3 sm:px-4">
              <Text as="p" variant="description">
                Use 10–30 seconds of clear speech, without music or other voices.
              </Text>
              {recording ? (
                <>
                  <Text as="p" variant="description" role="status">
                    {recording === 'starting'
                      ? 'Waiting for microphone permission…'
                      : recording === 'stopping'
                        ? 'Preparing recording…'
                        : `Recording · ${Math.floor(recordingSeconds / 60)}:${String(recordingSeconds % 60).padStart(2, '0')}`}
                  </Text>
                  <div className="flex flex-wrap items-center gap-x-2 gap-y-5">
                    <Button
                      variant="outline"
                      size="panel"
                      disabled={recording !== 'recording'}
                      onClick={() => void stopRecording()}
                    >
                      <span className="flex items-center gap-2">
                        <StopIcon className="size-3" />
                        Stop recording
                      </span>
                    </Button>
                    <Button variant="ghost" size="panel" onClick={() => cancelRecording()}>
                      Cancel recording
                    </Button>
                  </div>
                </>
              ) : (
                <div className="flex flex-wrap items-center gap-x-2 gap-y-5">
                  <Button variant="outline" size="panel" onClick={() => void recordClip()}>
                    <span className="flex items-center gap-2">
                      <MicIcon className="size-3" />
                      Record your voice
                    </span>
                  </Button>
                  <Button variant="ghost" size="panel" onClick={() => fileRef.current?.click()}>
                    Import voice
                  </Button>
                </div>
              )}
            </div>
          ) : (
            <div className="space-y-3 px-3 py-3 sm:px-4">
              <FormLabel label="Recording" hint="Ten to thirty seconds of clear speech is plenty.">
                <Text as="p" variant="meta" className="break-words">
                  {clip.name}
                </Text>
              </FormLabel>
              <FormLabel label="Name">
                <Input
                  value={voiceName}
                  placeholder="What to call this voice"
                  onChange={(event) => setVoiceName(event.target.value)}
                />
              </FormLabel>
              <FormLabel
                label="Language"
                hint="Optional — the tag this clip speaks in, like en or en-GB."
              >
                <Input
                  value={language}
                  placeholder="en"
                  onChange={(event) => setLanguage(event.target.value)}
                />
              </FormLabel>
              <FormLabel
                label="What the clip says"
                hint="Optional — a transcript helps the model match your voice."
              >
                <Input
                  value={says}
                  placeholder="Transcript of the recording"
                  onChange={(event) => setSays(event.target.value)}
                />
              </FormLabel>
              <div className="flex flex-wrap gap-x-2 gap-y-5">
                <Button
                  variant="default"
                  size="panel"
                  disabled={!voiceName.trim() || pending === 'import'}
                  onClick={() => void importClip()}
                >
                  {pending === 'import' ? 'Saving voice…' : 'Save voice'}
                </Button>
                <Button
                  variant="ghost"
                  size="panel"
                  disabled={pending === 'import'}
                  onClick={() => {
                    chooseClip(null);
                    setVoiceName('');
                    setLanguage('');
                    setSays('');
                  }}
                >
                  Cancel
                </Button>
              </div>
            </div>
          )}
        </>
      )}
    </SettingsChoiceGroup>
  );
}

/** One persisted speech preference write, shared by every open machine panel. */
export type SaveSpeechPrefs = (write: () => Promise<void>) => Promise<SpeechPrefs>;

/** How often a moving model refreshes its own progress. */
const ENGINE_POLL_MS = 1200;

/** What each device speed sounds like, so the number is not the only thing on the cell. */
const SPEECH_RATE_WORDS: Record<string, string> = {
  '0.85': 'unhurried',
  '1': 'natural',
  '1.2': 'brisk',
};

/** One stable line lets the ear compare device voices rather than compare wording. */
const DEVICE_VOICE_SAMPLE = 'This is what this voice sounds like.';

type EngineReading = {
  state: VoiceModelState | null;
  /** Set when the direction has NO engine at all — 501, with whatever failed to load. */
  absence: VoiceEngineAbsence | null;
  error: string | null;
};

type EngineReadings = Record<string, EngineReading>;

// A stable key lets progress update without restarting the poll timer.
function downloadingIds(readings: EngineReadings): string {
  const ids = Object.keys(readings).filter((id) => readings[id]?.state?.status === 'downloading');
  return ids.length ? JSON.stringify(ids) : '';
}

type EngineChoice = { id: string; label?: string };

function selectedEngine(
  requested: string | null,
  fallback: string | null | undefined,
  engines: EngineChoice[],
): string | null {
  if (requested && engines.some((engine) => engine.id === requested)) return requested;
  if (fallback && engines.some((engine) => engine.id === fallback)) return fallback;
  return engines[0]?.id ?? null;
}

/** A machine engine is local TO THE GATEWAY, which the Companion names explicitly. */
function gatewayEngineName(engine: EngineChoice): string {
  return (engine.label?.trim() || engine.id)
    .replace(/\s*\((?:local|gateway)\)\s*$/i, '')
    .replace(/[-_\s]+local$/i, '')
    .trim();
}

function gatewayEngineLabel(engine: EngineChoice): string {
  return `${gatewayEngineName(engine)} (gateway)`;
}
function engineWord(reading: EngineReading | null): string {
  if (reading === null) return 'checking…';
  if (reading.absence) return 'not installed';
  if (reading.error) return 'cannot be read';
  switch (reading.state?.status) {
    case 'ready':
      return 'ready';
    case 'downloading': {
      const action = reading.state.phase === 'extracting' ? 'unpacking' : 'downloading';
      return typeof reading.state.progress === 'number'
        ? `${action} ${Math.round(reading.state.progress)}%`
        : action;
    }
    case 'failed':
      return 'failed';
    case 'absent':
      return 'not downloaded yet';
    default:
      return 'unavailable';
  }
}

function LicenceNotice({ notice, licence, source }: {
  notice?: string | null;
  licence?: string | null;
  source?: string | null;
}) {
  const links = new Map<string, URL>();
  const addLink = (address: string) => {
    try {
      const url = new URL(address);
      if (url.protocol !== 'https:' && url.protocol !== 'http:') return false;
      links.set(url.href, url);
      return true;
    } catch {
      return false;
    }
  };
  const description = notice?.replace(/https?:\/\/[^\s<>"']+/gi, (address) => (
    addLink(address.replace(/[),.;!?]+$/, '')) ? '' : address
  )).replace(/ {2,}/g, ' ').trim();
  // The notice may link to the licence itself. Prefer it to the repository URL.
  if (links.size === 0 && source) addLink(source);
  return (
    <div className="space-y-1">
      {description && <Text as="p" variant="description">{description}</Text>}
      {links.size === 0 && licence && <Text as="p" variant="section">{licence}</Text>}
      {[...links.values()].map((url) => (
        <p key={url.href}>
          <a className="text-accent-ink underline underline-offset-2" href={url.href} target="_blank" rel="noopener noreferrer">
            <Text variant="description" ink="inherit">
              {links.size === 1 ? licence || 'Read the source and licence' : url.hostname}
            </Text>
          </a>
        </p>
      ))}
    </div>
  );
}

/** One engine's preparation action and exceptional detail, directly under its own row. */
function EngineProblem({
  engineName,
  reading,
  isBusy,
  onPrepare,
}: {
  engineName: string;
  reading: EngineReading | null;
  isBusy: boolean;
  onPrepare: (isLicenseAccepted: boolean) => void;
}) {
  // A model under terms nobody accepted yet asks first. The gateway lists those terms on
  // the state it answers, so the row can show them before the first byte downloads.
  const [isConfirming, setConfirming] = useState(false);
  const state = reading?.state ?? null;
  const licenses = state?.licenses ?? [];
  const licenseNames = licenses
    .map((license) => license.license)
    .filter(Boolean)
    .join(', ');
  const canPrepare =
    reading !== null &&
    !reading.absence &&
    (state?.status === 'absent' || state?.status === 'failed' || !!reading.error);
  if (!reading?.absence && !reading?.error && state?.status !== 'failed' && !canPrepare) {
    return null;
  }
  const isDownload = state?.status === 'absent';
  return (
    <div className="space-y-2 border-t border-edge-strong px-3 py-3 sm:px-4">
      {reading?.absence && (
        <Text as="p" variant="description">
          {reading.absence.reasons?.length
            ? reading.absence.reasons.join(' · ')
            : 'This machine has no engine for this direction installed.'}
        </Text>
      )}
      {state?.status === 'failed' && state.error && <Alert variant="destructive">{state.error}</Alert>}
      {reading?.error && <Alert variant="destructive">{reading.error}</Alert>}
      {canPrepare &&
        licenses.map((license) => (
          <LicenceNotice key={license.asset} notice={license.notice} licence={license.license} source={license.source_url} />
        ))}
      {canPrepare && licenses.length > 0 && isConfirming ? (
        <ItemConfirm
          question={`Accept ${licenseNames || 'these terms'} and download the ${engineName} model?`}
          confirmLabel="Accept and download"
          isBusy={isBusy}
          onKeep={() => setConfirming(false)}
          onConfirm={() => onPrepare(true)}
        />
      ) : (
        canPrepare && (
          <Button
            variant="default"
            disabled={isBusy}
            aria-label={`${isDownload ? 'Download' : 'Retry'} ${engineName} model`}
            onClick={() => (licenses.length > 0 ? setConfirming(true) : onPrepare(false))}
          >
            {isBusy ? 'Asking…' : isDownload ? 'Download model' : 'Try again'}
          </Button>
        )
      )}
    </div>
  );
}

/**
 * THE TWO SPEECH DIRECTIONS, each opening onto the concrete engines that can do it.
 *
 * Selection belongs to this device and travels on each request. ASR names one machine
 * engine. TTS puts this device's system engine in the same list as every engine the
 * machine advertised, so there is one choice instead of a separate reply-routing panel.
 */
export function SpeechEnginesPanel({
  client,
  prefs,
  onChange,
  children,
}: {
  client: GatewayClient;
  prefs: SpeechPrefs;
  onChange: SaveSpeechPrefs;
  children?: ReactNode;
}) {
  const [capabilities, setCapabilities] = useState<GatewayCapabilities | null>(() =>
    client.cachedCapabilities(),
  );
  const [capabilitiesChecked, setCapabilitiesChecked] = useState(false);
  const [open, setOpen] = useState<'asr' | 'tts' | null>(null);
  const [listening, setListening] = useState<EngineReadings>({});
  const [speaking, setSpeaking] = useState<EngineReadings>({});
  const [voices, setVoices] = useState<DeviceVoice[] | null>(null);
  const [busy, setBusy] = useState<string | null>(null);
  const [openTtsSettings, setOpenTtsSettings] = useState<ReadonlySet<string>>(() => new Set());
  const [err, setErr] = useState<string | null>(null);
  // `undefined` is silence; `null` is the system default actively speaking.
  const [playingDeviceVoice, setPlayingDeviceVoice] = useState<string | null | undefined>(
    undefined,
  );
  const deviceAuditionRef = useRef<object | null>(null);
  const cancelDeviceAudition = useCallback((resetControl = true) => {
    if (!deviceAuditionRef.current) return;
    deviceAuditionRef.current = null;
    speechOutput.stop();
    if (resetControl) setPlayingDeviceVoice(undefined);
  }, []);

  const voiceFeature = capabilities?.features?.voice;
  const speechFeature = capabilities?.features?.speech;
  const asrEngines = useMemo(() => voiceFeature?.engines ?? [], [voiceFeature?.engines]);
  const ttsEngines = useMemo(() => speechFeature?.engines ?? [], [speechFeature?.engines]);
  const asrEngine = selectedEngine(prefs.asrEngine, voiceFeature?.selected, asrEngines);
  const chosenTtsEngine =
    prefs.ttsEngine && ttsEngines.some((engine) => engine.id === prefs.ttsEngine)
      ? prefs.ttsEngine
      : null;

  useEffect(() => {
    const controller = new AbortController();
    void client
      .capabilities(controller.signal)
      .then((answer) => {
        if (!controller.signal.aborted) {
          setCapabilities(answer);
          setErr(null);
        }
      })
      .catch((cause: unknown) => {
        if (!controller.signal.aborted) setErr((cause as Error).message);
      }).finally(() => {
        if (!controller.signal.aborted) setCapabilitiesChecked(true);
      });
    return () => controller.abort();
  }, [client]);

  useEffect(() => {
    let isLive = true;
    const refresh = () => {
      void deviceVoices()
        .then((list) => {
          if (isLive) setVoices(list);
        })
        .catch(() => {
          if (isLive) setVoices([]);
        });
    };
    refresh();
    const stopRefreshingOnWake = onWake(refresh);
    return () => {
      isLive = false;
      stopRefreshingOnWake();
    };
  }, []);

  useEffect(() => () => cancelDeviceAudition(false), [cancelDeviceAudition]);

  const readOne = useCallback(
    async (ask: () => Promise<VoiceModelState>): Promise<EngineReading> => {
      try {
        return { state: await ask(), absence: null, error: null };
      } catch (cause) {
        if (cause instanceof GatewayError && cause.status === 501) {
          return {
            state: null,
            absence: {
              error: cause.message,
              reasons: (cause.body as { error?: { reasons?: string[] } } | undefined)?.error
                ?.reasons,
            },
            error: null,
          };
        }
        return { state: null, absence: null, error: (cause as Error).message };
      }
    },
    [],
  );

  const readDirection = useCallback(
    async (
      engines: EngineChoice[],
      ask: (engine: string | null) => Promise<VoiceModelState>,
    ): Promise<EngineReadings> => {
      const ids: Array<string | null> = engines.length > 0 ? engines.map(({ id }) => id) : [null];
      const answers = await Promise.all(
        ids.map(async (engine) => [engine ?? '', await readOne(() => ask(engine))] as const),
      );
      return Object.fromEntries(answers);
    },
    [readOne],
  );

  const loadModels = useCallback(
    async (signal?: AbortSignal) => {
      const [heard, spoken] = await Promise.all([
        readDirection(asrEngines, (engine) => client.voiceModel({ signal, engine })),
        readDirection(ttsEngines, (engine) => client.speechModel({ signal, engine })),
      ]);
      if (signal?.aborted) return;
      setListening(heard);
      setSpeaking(spoken);
    },
    [asrEngines, client, readDirection, ttsEngines],
  );

  const canReadModels = !!capabilities || capabilitiesChecked;
  useEffect(() => {
    if (!canReadModels) return;
    const controller = new AbortController();
    void loadModels(controller.signal);
    return () => controller.abort();
  }, [canReadModels, loadModels]);

  const movingAsr = downloadingIds(listening);
  const movingTts = downloadingIds(speaking);
  useEffect(() => {
    if (!movingAsr && !movingTts) return;
    const controller = new AbortController();
    const pending = (ids: string) => new Set<string>(ids ? JSON.parse(ids) as string[] : []);
    const asr = pending(movingAsr);
    const tts = pending(movingTts);
    let timer: number | undefined;
    const poll = async () => {
      const read = async (engines: Set<string>, ask: (engine: string | null) => Promise<VoiceModelState>,
        apply: (update: (held: EngineReadings) => EngineReadings) => void) => {
        if (!engines.size) return;
        const rows = await Promise.all([...engines].map(async (id) =>
          [id, await readOne(() => ask(id || null))] as const,
        ));
        if (controller.signal.aborted) return;
        // A transient read error is not proof that the download stopped.
        const answered = rows.filter(([, row]) => row.state || row.absence);
        for (const [id, row] of answered) {
          if (row.state?.status !== 'downloading') engines.delete(id);
        }
        if (answered.length) apply((held) => ({ ...held, ...Object.fromEntries(answered) }));
      };
      await Promise.all([
        read(asr, (engine) => client.voiceModel({ signal: controller.signal, engine }), setListening),
        read(tts, (engine) => client.speechModel({ signal: controller.signal, engine }), setSpeaking),
      ]);
      if (!controller.signal.aborted && (asr.size || tts.size)) {
        timer = window.setTimeout(() => void poll(), ENGINE_POLL_MS);
      }
    };
    timer = window.setTimeout(() => void poll(), ENGINE_POLL_MS);
    return () => { controller.abort(); window.clearTimeout(timer); };
  }, [client, movingAsr, movingTts, readOne]);

  async function choose(direction: 'asr' | 'tts', engine: string | null) {
    try {
      await onChange(() =>
        direction === 'asr' ? setSpeechAsrEngine(engine) : setSpeechTtsEngine(engine),
      );
      setErr(null);
    } catch (cause) {
      setErr((cause as Error).message);
    }
  }

  async function chooseDeviceSetting(write: () => Promise<void>) {
    try {
      await onChange(write);
      setErr(null);
    } catch (cause) {
      setErr((cause as Error).message);
    }
  }

  async function playDeviceVoice(voiceId: string | null) {
    cancelDeviceAudition();
    const audition = {};
    deviceAuditionRef.current = audition;
    setPlayingDeviceVoice(voiceId);
    setErr(null);
    await (async () => {
      try {
        await speechOutput.playDeviceSample(DEVICE_VOICE_SAMPLE, voiceId, prefs.rate);
      } catch (cause) {
        if (deviceAuditionRef.current !== audition) return;
        setErr((cause as Error).message);
      }
    })().finally(() => {
      if (deviceAuditionRef.current === audition) {
        deviceAuditionRef.current = null;
        setPlayingDeviceVoice(undefined);
      }
    });
  }

  function toggleTtsSettings(engine: string) {
    setOpenTtsSettings((current) => {
      const next = new Set(current);
      if (next.has(engine)) next.delete(engine);
      else next.add(engine);
      return next;
    });
  }

  async function prepare(direction: 'asr' | 'tts', engine: string, isLicenseAccepted = false) {
    const busyKey = `${direction}:${engine}`;
    setBusy(busyKey);
    try {
      let state: VoiceModelState;
      if (direction === 'asr') state = await client.voiceModel({ start: true, engine });
      else state = await client.speechModel({ start: true, engine, isLicenseAccepted });
      const reading: EngineReading = { state, absence: null, error: null };
      if (direction === 'asr') {
        setListening((current) => ({ ...current, [engine]: reading }));
      } else {
        setSpeaking((current) => ({ ...current, [engine]: reading }));
      }
    } catch (cause) {
      const failed: EngineReading = {
        state: null,
        absence: null,
        error: (cause as Error).message,
      };
      if (direction === 'asr') {
        setListening((current) => ({ ...current, [engine]: failed }));
      } else {
        setSpeaking((current) => ({ ...current, [engine]: failed }));
      }
    }
    setBusy(null);
  }

  const asrChoice = asrEngines.find((engine) => engine.id === asrEngine);
  const asrLabel = asrChoice
    ? gatewayEngineLabel(asrChoice)
    : (asrEngine ?? (capabilities ? 'Not installed' : 'Checking…'));
  const ttsChoice = ttsEngines.find((engine) => engine.id === chosenTtsEngine);
  const deviceList = bestDeviceVoices(voices ?? [], prefs.deviceVoice);
  const voiceDownloadGuidance = iosVoiceDownloadGuidance();
  const chosenDeviceVoice = deviceList.find((voice) => voice.id === prefs.deviceVoice);
  const ttsLabel = ttsChoice
    ? gatewayEngineLabel(ttsChoice)
    : chosenDeviceVoice
      ? `This device · ${chosenDeviceVoice.label}`
      : 'This device';

  return (
    <SettingsPanel title="Speech engines" isFoldable>
      <div className="divide-y divide-edge">
        {children}
        {err && (
          <div className="p-3 sm:p-4">
            <Alert variant="destructive">{err}</Alert>
          </div>
        )}

        <div>
          <SettingsDisclosure
            label="ASR"
            value={asrLabel}
            isOpen={open === 'asr'}
            aria-controls="speech-asr-engines"
            onClick={() => setOpen((current) => (current === 'asr' ? null : 'asr'))}
          />
          <CollapsibleContent open={open === 'asr'} id="speech-asr-engines" className="border-t border-edge-strong">
            {asrEngines.length > 0 ? (
              <SettingsItemList>
                {asrEngines.map((engine) => {
                  const reading = listening[engine.id] ?? null;
                  return (
                    <div key={engine.id} className="grid bg-input">
                      <ItemChoiceCell
                        title={gatewayEngineLabel(engine)}
                        sub={engineWord(reading)}
                        selected={engine.id === asrEngine}
                        isLeaf
                        onClick={() => void choose('asr', engine.id)}
                      />
                      <EngineProblem
                        engineName={gatewayEngineName(engine)}
                        reading={reading}
                        isBusy={busy === `asr:${engine.id}`}
                        onPrepare={() => void prepare('asr', engine.id)}
                      />
                    </div>
                  );
                })}
              </SettingsItemList>
            ) : (
              <>
                <p className="px-3 py-4 sm:px-4">
                  <Text variant="description">No ASR engine is registered on this machine.</Text>
                </p>
                <EngineProblem
                  engineName="ASR"
                  reading={listening[''] ?? null}
                  isBusy={false}
                  onPrepare={() => undefined}
                />
              </>
            )}
          </CollapsibleContent>
        </div>

        <div>
          <SettingsDisclosure
            label="TTS"
            value={ttsLabel}
            isOpen={open === 'tts'}
            aria-controls="speech-tts-engines"
            onClick={() => setOpen((current) => (current === 'tts' ? null : 'tts'))}
          />
          <CollapsibleContent open={open === 'tts'} id="speech-tts-engines" className="border-t border-edge-strong">
            <section role="group" aria-label="TTS engines" className="min-w-0">
              <SettingsItemList>
                <div data-speech-engine="device" className="grid bg-input">
                  <SettingsChoiceDisclosure
                    title="This device"
                    sub={chosenDeviceVoice?.label ?? 'system TTS'}
                    isSelected={chosenTtsEngine === null}
                    isOpen={openTtsSettings.has('device')}
                    controls="speech-tts-settings-device"
                    onSelect={() => void choose('tts', null)}
                    onToggle={() => toggleTtsSettings('device')}
                  />
                  <CollapsibleContent open={openTtsSettings.has('device')} id="speech-tts-settings-device" className="grid">
                    {voices === null && (
                      <div className="border-t border-edge-strong px-3 py-4 sm:px-4">
                        <Text as="p" variant="description">
                          Asking this device what it can speak in…
                        </Text>
                      </div>
                    )}
                    {voices !== null && voices.length === 0 && (
                      <div className="border-t border-edge-strong px-3 py-4 sm:px-4">
                        <Text as="p" variant="description">
                          This device has no system TTS engine installed.
                        </Text>
                      </div>
                    )}
                    {voices !== null && voices.length > 0 && (
                      <SettingsChoiceGroup label="Voices" isNested>
                        <div className="grid grid-cols-1 gap-px bg-edge">
                          <ItemChoiceCell
                            title="System default"
                            sub="the voice this device prefers"
                            selected={prefs.deviceVoice === null}
                            isLeaf
                            leadingAction={{
                              label:
                                playingDeviceVoice === null
                                  ? 'Stop the sample of System default'
                                  : 'Play a sample of System default',
                              icon:
                                playingDeviceVoice === null ? (
                                  <StopIcon className="size-3" />
                                ) : (
                                  <PlayIcon className="size-3" />
                                ),
                              onClick: () => {
                                if (playingDeviceVoice === null) cancelDeviceAudition();
                                else void playDeviceVoice(null);
                              },
                            }}
                            onClick={() =>
                              void chooseDeviceSetting(() => setSpeechDeviceVoice(null))
                            }
                          />
                          {deviceList.map((voice) => {
                            const isPlaying = playingDeviceVoice === voice.id;
                            return (
                              <ItemChoiceCell
                                key={voice.id}
                                title={voice.label}
                                sub={[voice.language, voice.isDefault ? 'device default' : null]
                                  .filter(Boolean)
                                  .join(' · ')}
                                selected={prefs.deviceVoice === voice.id}
                                isLeaf
                                leadingAction={{
                                  label: isPlaying
                                    ? `Stop the sample of ${voice.label}`
                                    : `Play a sample of ${voice.label}`,
                                  icon: isPlaying ? (
                                    <StopIcon className="size-3" />
                                  ) : (
                                    <PlayIcon className="size-3" />
                                  ),
                                  onClick: () => {
                                    if (isPlaying) cancelDeviceAudition();
                                    else void playDeviceVoice(voice.id);
                                  },
                                }}
                                onClick={() =>
                                  void chooseDeviceSetting(() => setSpeechDeviceVoice(voice.id))
                                }
                              />
                            );
                          })}
                        </div>
                        {voiceDownloadGuidance && (
                          <div className="border-t border-edge-strong p-3 sm:p-4">
                            <Text as="p" variant="description">
                              {voiceDownloadGuidance}
                            </Text>
                          </div>
                        )}
                      </SettingsChoiceGroup>
                    )}
                    <SettingsChoiceGroup label="Speech rate" isNested>
                      <div className="grid grid-cols-3 gap-px bg-edge">
                        {SPEECH_RATES.map((rate) => (
                          <ItemChoiceCell
                            key={rate}
                            title={`${rate}×`}
                            sub={SPEECH_RATE_WORDS[String(rate)] ?? 'speed'}
                            selected={prefs.rate === rate}
                            onClick={() => void chooseDeviceSetting(() => setSpeechRate(rate))}
                          />
                        ))}
                      </div>
                    </SettingsChoiceGroup>
                    {ttsEngines.length === 0 && (
                      <EngineProblem
                        engineName="TTS"
                        reading={speaking[''] ?? null}
                        isBusy={false}
                        onPrepare={() => undefined}
                      />
                    )}
                  </CollapsibleContent>
                </div>
                {ttsEngines.map((engine) => {
                  const reading = speaking[engine.id] ?? null;
                  const isSelected = engine.id === chosenTtsEngine;
                  const isSettingsOpen = openTtsSettings.has(engine.id);
                  const settingsId = `speech-tts-settings-${engine.id}`;
                  return (
                    <div key={engine.id} data-speech-engine={engine.id} className="grid bg-input">
                      <SettingsChoiceDisclosure
                        title={gatewayEngineLabel(engine)}
                        sub={engineWord(reading)}
                        isSelected={isSelected}
                        isOpen={isSettingsOpen}
                        controls={settingsId}
                        onSelect={() => void choose('tts', engine.id)}
                        onToggle={() => toggleTtsSettings(engine.id)}
                      />
                      <CollapsibleContent open={isSettingsOpen} id={settingsId} className="grid">
                        <EngineProblem
                          engineName={gatewayEngineName(engine)}
                          reading={reading}
                          isBusy={busy === `tts:${engine.id}`}
                          onPrepare={(isLicenseAccepted) =>
                            void prepare('tts', engine.id, isLicenseAccepted)
                          }
                        />
                        {/* Voices belong to a downloaded model. Until it is ready, the
                            engine row offers only its download. */}
                        {reading?.state?.status === 'ready' && (
                          <VoicesPanel
                            client={client}
                            prefs={prefs}
                            engine={engine.id}
                            onChange={onChange}
                          />
                        )}
                      </CollapsibleContent>
                    </div>
                  );
                })}
              </SettingsItemList>
            </section>
          </CollapsibleContent>
        </div>
      </div>
    </SettingsPanel>
  );
}
