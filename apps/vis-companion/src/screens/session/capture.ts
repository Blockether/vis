import { useEffect, useLayoutEffect, useRef } from 'react';
import { follow, wordsAfter, wordsUpTo } from '../../lib/dictation-preview';
import { DictationSocket, wavSamples } from '../../lib/dictation-socket';
import { savePendingVoice } from '../../lib/pending-voice';
import { speechOutput } from '../../lib/speech';
import { startWavRecording, type WavRecording } from '../../lib/voice';
import { liveVoicePanel } from './live-voice-panel';
import type { SessionParts } from './model';
import type { VoiceAcquisition } from './voice';
import { dictationAudioSettled, trackDictationAudio } from './voice-mailbox';

// A word is on screen a moment after its sound. Speech after a pause is not a word yet by then.
const WORD_DELAY_SAMPLES = 4800;

export function buildVoiceCapture({
  route: { client, sid },
  draft: { voiceMailboxId },
  draftAttachments: { setComposerNotice },
  voiceState: {
    setVoicePhase, setVoicePreview, readingRef, liveVoiceActive, setVoiceStarting, voiceAcquisitionRef,
    voiceHandoffRef, voiceVisitRef, voiceMountedRef, dictatingElsewhere, isVoiceElsewhere,
    setVoiceRequested, recordingRef, recordingMailboxRef, pendingVoiceRef,
  },
  voiceCapabilities: { capabilities, voiceModel, setVoiceModel, chosenAsrEngine },
  speechTranscription: {
    setVoiceTranscribed, dictatedRef, appendDictation, finishVoice, finishVoiceRef, retryPendingVoice,
  },
  recorderOptions: { audioRecording },
}: Pick<SessionParts,
  'route' | 'draft' | 'draftAttachments' | 'voiceState' | 'voiceCapabilities' | 'speechTranscription'
  | 'recorderOptions'
>) {
  /**
   * `press` tells whether a press is a tap. With `start` the pointer is only over the button: the microphone
   * opens, and nobody sees or hears of it before `start` resolves.
   */
  async function toggleVoice(press?: Promise<boolean>, start?: Promise<void>) {
    const early = voiceAcquisitionRef.current;
    if (early?.closed && !start) {
      // The pointer left and came back while that microphone still closes. This press must not get lost.
      early.cancelled = true;
      await early.closed;
    }
    if (liveVoiceActive || voiceAcquisitionRef.current || voiceHandoffRef.current) return;
    if (start && (audioRecording || dictatingElsewhere || isVoiceElsewhere || recordingRef.current
      || pendingVoiceRef.current || voiceModel?.status !== 'ready')) return;
    if (audioRecording || dictatingElsewhere) {
      setComposerNotice('Finish the current recording before using the microphone.');
      return;
    }
    if (isVoiceElsewhere) {
      setComposerNotice('Hands-free voice is live in another session. End it before you use the microphone here.');
      return;
    }
    if (!start) {
      setVoiceRequested(true);
      setComposerNotice(null);
    }

    if (recordingRef.current) {
      await finishVoice();
      return;
    }

    if (pendingVoiceRef.current) {
      // A new recording would overwrite the only outbox slot for this session.
      setComposerNotice('Retrying your saved recording before starting another.');
      await retryPendingVoice();
      return;
    }
    // The row above the composer shows the download.
    if (voiceModel?.status === 'downloading') return;

    // The microphone is acquired FIRST, inside the press's own user-gesture
    // window. iOS/WKWebView only honours getUserMedia + AudioContext.resume()
    // there; probing the model first put a network round trip in between, and
    // the context then came up suspended — onaudioprocess never fired, the WAV
    // was silence, and the empty transcript looked like a dead button. That
    // round trip is slowest exactly while a turn streams, which is when this
    // was reported.
    const operation: VoiceAcquisition = { cancelled: false };
    const visit = voiceVisitRef.current;
    voiceAcquisitionRef.current = operation;
    let started = false;
    const begin = () => {
      if (operation.cancelled) return;
      started = true;
      operation.closed = undefined;
      dictatedRef.current = false;
      setVoiceTranscribed(false);
      setVoicePreview('');
      setVoiceStarting(true);
      if (!start) return;
      setVoiceRequested(true);
      setComposerNotice(null);
    };
    if (start) void start.then(begin);
    else begin();
    let recording: WavRecording | null = null;
    readingRef.current = {};
    let socket: DictationSocket | undefined;
    // The words of a phrase while its final is on its way, and the words after it that the
    // next phrase has not read again yet. Without them the text would jump back at each cut.
    let held = '';
    let after = '';
    const shown = () => [held, follow(after, readingRef.current?.words ?? '')].filter(Boolean).join(' ');
    // Only a tap may send audio to the gateway. Until then the recorder keeps it.
    let acquired = false;
    const openSocket = () => new DictationSocket(() => client.openDictation(sid), (text, end) => {
      const reading = readingRef.current;
      if (operation.cancelled || visit !== voiceVisitRef.current) return;
      // An unchanged reading belongs to the earliest samples that produced it.
      if (!reading || !text || text === reading.words) return;
      reading.bytes = 44 + end * 2;
      reading.words = text;
      (reading.rows ??= []).push({ end, words: text });
      setVoicePreview(shown());
    });
    const decode = async (wav: Blob, signal: AbortSignal, preview: boolean, isDone = false) => {
      const reading = readingRef.current;
      // Frames can arrive while the voice model is still being checked.
      await acquisition;
      const stale = () => signal.aborted || operation.cancelled || visit !== voiceVisitRef.current;
      if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      // A connection that is gone for good leaves the rest of the dictation to WAV uploads.
      const line = socket?.isClosed ? undefined : socket;
      if (line && preview) return;
      const engine = await chosenAsrEngine(capabilities);
      const samples = line && await wavSamples(wav);
      if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      const before = shown();
      if (samples) {
        // From this cut on, the gateway sends the words of the next phrase.
        const row = reading?.rows?.filter(({ end }) => end <= samples.length + WORD_DELAY_SAMPLES).at(-1);
        held = wordsUpTo(before, row?.words ?? '');
        after = wordsAfter(before, held);
        readingRef.current = {};
      }
      const transcript = line && samples ? await line.final(samples).catch((cause: unknown) => {
        // The buffer sends this audio again, together with the speech after it.
        if (!stale() && readingRef.current) readingRef.current = { words: shown() };
        held = after = '';
        throw cause;
      }) : await client.transcribeVoice(sid, wav, { signal, engine });
      if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      const words = transcript.text.trim();
      if (preview) {
        if (words) {
          if (!reading || reading !== readingRef.current) return;
          reading.bytes = wav.size;
          reading.words = words;
          setVoicePreview(shown());
        }
        return;
      }
      if (!words && reading?.pending) {
        await reading.pending.catch(() => undefined);
        if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      }
      // Rejecting keeps this audio in DictationBuffer for a longer decode or Stop.
      if (!words && transcript.speechDetected && !line) throw new Error('Speech detected without words.');
      // Only reuse words fully covered by this PCM segment.
      const fallback = reading?.bytes && reading.bytes <= wav.size ? reading.words : '';
      const confirmed = words || fallback || '';
      if (!confirmed && transcript.speechDetected) {
        setComposerNotice({ message: 'Speech detected. The transcript may be incomplete.', recording: wav });
      }
      // The words after the pause stay on screen until the gateway reads them as a new phrase.
      // The final may join two words of the preview: "git hub" is then "GitHub".
      after = isDone ? '' : wordsAfter(before, follow(held || fallback || '', confirmed));
      held = '';
      if (!line) readingRef.current = {};
      const rest = shown();
      appendDictation(confirmed, rest);
      setVoicePreview(rest);
    };
    // Resolve the provider and request a ticket while the microphone starts.
    // No PCM leaves the buffer until the press and model checks finish.
    const choose = () => chosenAsrEngine(capabilities);
    const provider = (start ? start.then(choose) : choose()).then((choice) => {
      const engine = choice ?? voiceModel?.engine ?? capabilities?.features.voice.selected;
      if (!operation.cancelled && engine === 'gigaam-local') {
        socket = openSocket();
      }
      return choice;
    }).catch(() => null);
    const acquire = async () => {
      recording = await startWavRecording({
        waitForInput: true,
        start,
        onPending: (wav) => savePendingVoice(voiceMailboxId, wav),
        onStream: (pcm, offset) => {
          if (!acquired || operation.cancelled) return false;
          if (!socket) throw new Error('Use the selected speech provider');
          socket.push(pcm, offset);
          return true;
        },
        onPreview: (wav, signal) => {
          const pending = decode(wav, signal, true);
          if (readingRef.current) readingRef.current.pending = pending;
          return pending;
        },
        onSegment: (wav, signal, isDone) => decode(wav, signal, false, isDone),
        // The mic can die without ending the turn: suspension, a call, another
        // app. Close the sentence on the spot instead of leaving a recorder
        // nobody will ever stop.
        onInterrupted: (reason) => {
          if (!operation.cancelled) void finishVoiceRef.current({ notice: reason });
        },
      });
      // Capture locally from press, but only a tap may send audio to the gateway.
      if (press && !(await press)) operation.cancelled = true;
      if (operation.cancelled) return;
      if (start && !recording.isCapturing()) throw new Error('Microphone could not start — tap the mic again');
      // A gateway we cannot REACH is not a reason to refuse dictation: capture,
      // resampling and WAV encoding are entirely local, and the result queues in
      // the voice outbox until the link is back. Only a gateway that ANSWERS
      // "not ready" can stop a recording.
      let model = voiceModel;
      if (model?.status !== 'ready') {
        let reachable = true;
        try {
          const engine = await provider;
          if (operation.cancelled) return;
          model = await client.voiceModel({ start: true, engine });
          if (operation.cancelled) return;
          setVoiceModel(model);
        } catch {
          reachable = false;
        }
        if (operation.cancelled) return;
        if (!reachable) {
          setComposerNotice(
            'Gateway unreachable — recording anyway; it transcribes once it answers.',
          );
        } else if (model && model.status !== 'ready') {
          // The row above the composer shows a download and its failure.
          if (model.status !== 'downloading' && model.status !== 'failed')
            setComposerNotice('Transcription model is not ready yet.');
          return;
        }
      }
      if (operation.cancelled) return;
      const engine = await provider ?? model?.engine ?? capabilities?.features.voice.selected;
      if (operation.cancelled) return;
      if (!socket && engine === 'gigaam-local') {
        socket = openSocket();
      }
      acquired = true;
      recordingRef.current = { ...recording, socket };
      recordingMailboxRef.current = voiceMailboxId;
      recording = null;
      setVoicePhase('recording');
    };
    const acquisition = acquire()
      .catch((cause: unknown) => {
        if (!operation.cancelled && started) {
          setVoicePhase('idle');
          setComposerNotice((cause as Error).message);
        }
      })
      .then(() => recording?.cancel())
      .finally(() => {
        if (recording || operation.cancelled || !recordingRef.current) {
          operation.cancelled = true;
          socket?.close();
        }
        if (voiceAcquisitionRef.current === operation) voiceAcquisitionRef.current = null;
        if (voiceMountedRef.current) setVoiceStarting(false);
      });
    if (start) operation.closed = acquisition.catch(() => undefined);
    trackDictationAudio(acquisition);
    await acquisition.catch(() => {
      if (!operation.cancelled) setComposerNotice('Microphone cleanup failed. Try again.');
    });
  }

  return { toggleVoice };
}

export function useHandsFreeVoice({
  route: { client, subscriptions, sid, talk },
  draft: { composerRef, attachments },
  draftAttachments: { pastes, setComposerNotice },
  voiceState: {
    voicePhase, setVoicePhase, liveVoiceActive, voiceStarting, voiceAcquisitionRef, voiceHandoffRef,
    voiceVisitRef, voiceMountedRef, setLiveVoiceRequest, reportDictation, dictatingElsewhere,
    isVoiceElsewhere, recordingRef,
  },
  voiceCapabilities: { voiceSupported },
  speechTranscription: { finishVoiceRef },
  recorderOptions: { audioRecording },
  voiceCapture: { toggleVoice },
  sessionTitle: { title },
}: Pick<SessionParts,
  'route' | 'draft' | 'draftAttachments' | 'voiceState' | 'voiceCapabilities' | 'speechTranscription'
  | 'recorderOptions' | 'voiceCapture' | 'sessionTitle'
>) {
  useLayoutEffect(() => {
    if (!reportDictation || (!audioRecording && voicePhase === 'idle' && !voiceStarting)) return;
    const owner = {
      client, subscriptions, sid, title,
      phase: audioRecording?.phase ?? (voicePhase === 'recording' ? 'Dictating' : voicePhase === 'transcribing' ? 'Transcribing' : 'Starting dictation'),
      finish: audioRecording?.stop ?? (() => void finishVoiceRef.current()),
    } as const;
    reportDictation((current) => current ?? owner);
    return () => reportDictation((current) => current === owner ? null : current);
  }, [
    reportDictation, audioRecording, client, subscriptions, sid, title, voicePhase, voiceStarting,
    finishVoiceRef,
  ]);

  // The live voice button starts hands-free voice.
  const requestHandsFreeVoice = async () => {
    if (liveVoiceActive) return;
    if (audioRecording || dictatingElsewhere) {
      setComposerNotice('Finish the current recording before using the microphone.');
      return;
    }
    if (isVoiceElsewhere) {
      setComposerNotice('Hands-free voice is live in another session. End it before you use the microphone here.');
      return;
    }
    if (Boolean(composerRef.current?.value.trim()) || attachments.length > 0 || pastes.size > 0) {
      setComposerNotice('Send or clear the current message before starting hands-free voice.');
      return;
    }
    if (voiceHandoffRef.current) return;
    const handoff = {};
    const visit = voiceVisitRef.current;
    voiceHandoffRef.current = handoff;
    if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
    liveVoicePanel.warm();
    speechOutput.stop();
    if (recordingRef.current) {
      recordingRef.current.socket?.close();
      trackDictationAudio(recordingRef.current.cancel());
      recordingRef.current = null;
      setVoicePhase('idle');
    }
    await dictationAudioSettled()
      .then(() => {
        if (
          !voiceMountedRef.current ||
          voiceVisitRef.current !== visit ||
          voiceHandoffRef.current !== handoff
        ) return;
        setComposerNotice(null);
        setLiveVoiceRequest((previous) => ({ sid, count: previous.count + 1 }));
      })
      .catch(() => {
        if (voiceMountedRef.current && voiceVisitRef.current === visit) {
          setComposerNotice('Microphone cleanup failed. Try again.');
        }
      });
    if (voiceHandoffRef.current === handoff) voiceHandoffRef.current = null;
  };

  // Preserve a recording when a mode gesture finishes it.
  const switchVoiceMode = async () => {
    // Words already spoken belong to the user. A switch gesture during a recording
    // only finishes it, so the words reach the box and the mode stays.
    if (recordingRef.current) {
      await toggleVoice();
      return;
    }
    await requestHandsFreeVoice();
  };

  // A Talk link requests the same voice mode once, after voice support is known.
  const requestHandsFreeVoiceRef = useRef(requestHandsFreeVoice);
  useEffect(() => {
    requestHandsFreeVoiceRef.current = requestHandsFreeVoice;
  });
  const handledTalkRef = useRef<string | undefined>(undefined);
  useEffect(() => {
    if (!talk || !voiceSupported || handledTalkRef.current === talk) return;
    handledTalkRef.current = talk;
    void requestHandsFreeVoiceRef.current();
  }, [talk, voiceSupported]);

  return { switchVoiceMode };
}
