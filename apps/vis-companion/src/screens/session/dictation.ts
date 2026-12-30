import { App } from '@capacitor/app';
import { useCallback, useEffect, useEffectEvent, useLayoutEffect, useRef, useState } from 'react';
import { showDictation } from '../../lib/dictation-notice';
import { DictationSocket } from '../../lib/dictation-socket';
import { GatewayError } from '../../lib/gateway';
import { isLiveVoiceActive } from '../../lib/live-voice-owner';
import { clearPendingVoice, readPendingVoice, savePendingVoice } from '../../lib/pending-voice';
import { speechOutput } from '../../lib/speech';
import { TextReveal, canRevealText } from '../../lib/text-reveal';
import { voiceProgressLabel, voiceProgressPercent } from '../../lib/voice';
import { onWake } from '../../lib/wake';
import type { SessionParts } from './model';

export function withDictation(draft: string, words: string): string {
  return `${draft.trimEnd()}${draft.trim() ? ' ' : ''}${words}`;
}

function onRecordingResume(checkCapture: () => void) {
  let removed = false;
  let sub: { remove: () => void } | undefined;
  try {
    void App.addListener('appStateChange', ({ isActive }) => {
      if (isActive && !removed) checkCapture();
    }).then((handle) => {
      if (removed) void handle.remove();
      else sub = handle;
    }).catch(() => undefined);
  } catch {
    // Native app events are optional in a browser.
  }
  return () => {
    removed = true;
    sub?.remove();
  };
}

export function useSpeechTranscription({
  route: { client, sid },
  draft: { voiceMailboxId, composerRef, prompt, provisional, setPrompt, paintPreview },
  completionState: { setCaret },
  draftAttachments: { setComposerNotice },
  voiceState: {
    voicePhase, setVoicePhase, dictationPreview, setVoicePreview, readingRef, voicePhaseRef,
    retryPendingVoiceRef, liveVoiceActive, speechDownload, voiceAcquisitionRef, voiceHandoffRef, voiceVisitRef,
    voiceMountedRef, deviceVoice, isVoiceHere, voiceProgress, setVoiceProgress, recordingRef,
    shelveRecording, pendingVoiceRef, voiceFailures, setVoiceFailures,
  },
  voiceCapabilities: { capabilities, chosenAsrEngine },
}: Pick<SessionParts,
  'route' | 'draft' | 'completionState' | 'draftAttachments' | 'voiceState' | 'voiceCapabilities'
>) {
  // After programmatic dictation, place and reveal the caret only after autosizing.
  // Preserve focus so mobile keyboards appear only when the user requested one.
  const revealComposerEnd = useCallback(() => {
    requestAnimationFrame(() => {
      const textarea = composerRef.current;
      if (!textarea) return;
      const end = textarea.value.length;
      textarea.setSelectionRange(end, end);
      setCaret(end);
      textarea.scrollTop = textarea.scrollHeight;
    });
  }, [composerRef, setCaret]);

  // True after a transcription put words in the composer. The lock screen (iOS) and the
  // notice (Android) then say "Transcribed" until the next transcription starts.
  const [voiceTranscribed, setVoiceTranscribed] = useState(false);

  const liveView = isVoiceHere && isLiveVoiceActive(deviceVoice) ? deviceVoice.view : null;
  // A start that waits for a download leaves the draft free.
  const inVoice = (liveVoiceActive && !speechDownload) || !!liveView;
  const voicePreview = liveView?.transcript ?? (voicePhase === 'idle' ? '' : dictationPreview);
  const previewActive = !!voicePreview;
  // One reveal writes in the whole dictation. A confirmed phrase continues where its preview
  // stopped, so only the words that nobody has seen yet fade in.
  const revealRef = useRef<TextReveal | null>(null);
  const isDictating = voicePhase !== 'idle' || !!liveView;
  useLayoutEffect(() => {
    const editor = composerRef.current;
    if (!editor || !isDictating || !canRevealText()) return;
    const reveal = new TextReveal(editor, { live: true });
    revealRef.current = reveal;
    return () => reveal.complete();
  }, [isDictating, sid, composerRef]);
  // The draft of another session is not new text.
  useLayoutEffect(() => () => {
    revealRef.current?.stop();
    revealRef.current = null;
  }, [sid]);
  useLayoutEffect(() => {
    const editor = composerRef.current;
    if (!editor || !previewActive) return;
    return () => {
      const preview = provisional.current;
      if (preview && editor.value === preview.shown) {
        preview.reading.remove();
        editor.value = preview.draft;
      } else preview?.reading.keep();
      provisional.current = null;
    };
  }, [previewActive, prompt, sid, composerRef, provisional]);
  useLayoutEffect(() => {
    paintPreview(voicePreview);
  }, [paintPreview, voicePreview, prompt, sid]);
  const dictatedRef = useRef(false);
  /** Confirms `words`. `rest` is the preview of the speech after them. */
  const appendDictation = useCallback((words: string, rest = '') => {
    const text = words.trim();
    if (!text) return;
    setPrompt((current) => withDictation(current, text));
    // In the same task: the reveal must not see the text without its last words.
    paintPreview(rest);
    dictatedRef.current = true;
    setVoiceTranscribed(true);
    revealComposerEnd();
  }, [setPrompt, paintPreview, revealComposerEnd]);

  // Turn captured audio into composer text. Kept apart from the mic button
  // because the button is no longer the only thing that ends a recording.
  const transcribeVoice = useCallback(
    async (wav: Blob, options: { isOutboxRetry?: boolean; socket?: DictationSocket } = {}) => {
      const visit = voiceVisitRef.current;
      if (options.isOutboxRetry) {
        // A recording from storage starts anew. The last part of this dictation does not: its
        // first words can already be in the draft.
        if (pendingVoiceRef.current !== wav) dictatedRef.current = false;
        setVoiceTranscribed(false);
      }
      // Durable BEFORE a new request, never only after it fails: iOS tears the
      // webview down mid-flight (reclaim, crash, reload) and audio that lives in
      // this closure alone dies with it. A retry uses the row already there;
      // writing it again would renew its seven-day lifetime on every wake.
      pendingVoiceRef.current = wav;
      if (!options.isOutboxRetry) await savePendingVoice(voiceMailboxId, wav);
      const decode = async () => {
        const engine = await chosenAsrEngine(capabilities);
        const socket = options.socket?.isClosed ? undefined : options.socket;
        const transcript = socket ? await socket.finish(wav) : await client.transcribeVoice(sid, wav, {
          onProgress: (progress) => {
            if (visit === voiceVisitRef.current) setVoiceProgress(progress);
          },
          engine,
        });
        if (visit !== voiceVisitRef.current) return;
        const text = transcript.text.trim();
        // A transcript that comes back empty is a REAL outcome (a muted or
        // hijacked mic records perfect silence), so it has to say so: dropping it
        // silently is what makes the button feel dead.
        // Stop covers the entire unfinished phrase. A retry owns a separate recording.
        const reading = options.isOutboxRetry ? null : readingRef.current;
        if (!text && reading?.pending) {
          await reading.pending.catch(() => undefined);
          if (visit !== voiceVisitRef.current) return;
        }
        const words = text || reading?.words || '';
        appendDictation(words);
        pendingVoiceRef.current = null;
        setVoiceFailures(0);
        if (options.isOutboxRetry) setComposerNotice(null);
        void clearPendingVoice(voiceMailboxId);
        if (!words && transcript.speechDetected) {
          setComposerNotice({ message: 'Speech detected. The transcript may be incomplete.', recording: wav });
        } else if (!dictatedRef.current) {
          setComposerNotice('No speech recognised — nothing was captured.');
        }
      };
      try {
        await decode();
        if (visit !== voiceVisitRef.current) return;
      } catch (cause) {
        if (visit !== voiceVisitRef.current) return;
        const message = (cause as Error).message;
        const unreachable =
          // WebKit can reject the response stream with a bare TypeError: Load failed.
          (cause instanceof TypeError && /load failed|failed to fetch|network|terminated/i.test(message)) ||
          message.startsWith('network error') ||
          message.includes('did not answer') ||
          message.includes('stopped sending') ||
          message.includes('stopped reporting') ||
          message.includes('ended before the transcript');
        const status = cause instanceof GatewayError ? cause.status : 0;
        const retryableStatus =
          status === 408 || status === 425 || status === 429 || (status >= 500 && status < 600);
        const retryable = unreachable || retryableStatus;
        setVoiceFailures((count) => retryable ? count + 1 : 0);
        if (!retryable) {
          // A non-retryable failure cannot be fixed by waking and submitting the
          // same WAV again, so it must leave both copies of the outbox instead
          // of waking this session into an endless loop.
          pendingVoiceRef.current = null;
          await clearPendingVoice(voiceMailboxId);
        }
        if (visit !== voiceVisitRef.current) return;
        setComposerNotice(
          unreachable
            ? 'Saved what you said — it transcribes as soon as the gateway is reachable.'
            : message,
        );
      }
      readingRef.current = null;
      setVoicePreview('');
      setVoicePhase('idle');
      setVoiceProgress(null);
    },
    [
  appendDictation, capabilities, chosenAsrEngine, client, sid, voiceMailboxId, voiceVisitRef,
  pendingVoiceRef, setVoiceProgress, readingRef, setVoiceFailures, setComposerNotice,
  setVoicePreview, setVoicePhase,
],
  );

  // End dictation and transcribe what WAS captured. Every path that takes the
  // microphone away lands here, not just the mic button: iOS suspends the
  // webview the moment the app leaves the foreground, so `onaudioprocess` stops
  // firing while the composer still reads "Listening…" and the recorder is never
  // stopped — the words spoken up to that point are simply lost. Finishing here
  // puts them in the composer draft, which is persisted, so they survive even a
  // webview the OS kills outright.
  const finishVoice = useCallback(
    async (options?: { notice?: string }) => {
      const recording = recordingRef.current;
      if (!recording) return;
      const visit = voiceVisitRef.current;
      recordingRef.current = null;
      setVoicePhase('transcribing');
      if (options?.notice) setComposerNotice(options.notice);
      let wav: Blob;
      try {
        wav = await recording.stop();
      } catch (cause) {
        recording.socket?.close();
        if (visit !== voiceVisitRef.current) return;
        setComposerNotice((cause as Error).message);
        setVoicePhase('idle');
        return;
      }
      if (visit !== voiceVisitRef.current) {
        recording.socket?.close();
        if (wav.size) await savePendingVoice(voiceMailboxId, wav);
        return;
      }
      if (!wav.size) {
        recording.socket?.close();
        void clearPendingVoice(voiceMailboxId);
        if (!dictatedRef.current) setComposerNotice('No speech recognised — nothing was captured.');
        setVoicePhase('idle');
        return;
      }
      await transcribeVoice(wav, { socket: recording.socket }).finally(() => recording.socket?.close());
    },
    [transcribeVoice, voiceMailboxId, recordingRef, voiceVisitRef, setVoicePhase, setComposerNotice],
  );

  const finishVoiceRef = useRef(finishVoice);
  useEffect(() => {
    finishVoiceRef.current = finishVoice;
  });

  // The lock screen (iOS) and the notice (Android) show a dictation, the progress of its
  // transcription and its outcome. Their Stop finishes the dictation.
  const [dictationOwner] = useState(() => ({}));
  useEffect(() => {
    if (voicePhase === 'transcribing') {
      showDictation(dictationOwner, voicePhase, undefined, {
        detail: voiceProgressLabel(voiceProgress),
        progress: voiceProgressPercent(voiceProgress),
      });
    } else if (voicePhase === 'idle' && voiceTranscribed) {
      showDictation(dictationOwner, 'transcribed');
    } else {
      showDictation(dictationOwner, voicePhase, () => void finishVoiceRef.current());
    }
  }, [dictationOwner, voicePhase, voiceProgress, voiceTranscribed]);
  useEffect(() => () => showDictation(dictationOwner, 'idle'), [dictationOwner]);

  // iOS background dictation requires both audio background mode and a play-and-record
  // session. Settle on page teardown, and verify capture on foreground return in case the
  // OS interrupted it.
  useEffect(() => {
    if (voicePhase !== 'recording') return;
    const finish = (notice: string) => {
      void finishVoiceRef.current({ notice });
    };
    const onPageHide = () => {
      finish('Dictation ended when the app closed — transcribing what was said.');
    };
    window.addEventListener('pagehide', onPageHide);
    const stop = onRecordingResume(() => {
      if (recordingRef.current && !recordingRef.current.isCapturing()) {
        finish('Dictation stopped while the app was away — transcribing what was said.');
      }
    });
    return () => {
      window.removeEventListener('pagehide', onPageHide);
      stop();
    };
  }, [voicePhase, recordingRef]);

  // Audio the gateway has not turned into text yet — because the webview was
  // backgrounded mid-request, because the phone had no link, or because the app
  // was killed between the two. Drain it whenever the app is live again.
  useEffect(() => {
    voicePhaseRef.current = voicePhase;
  });
  const retryPendingVoice = useCallback(async (saved?: Blob | null) => {
    if (voicePhaseRef.current !== 'idle' || voiceAcquisitionRef.current || recordingRef.current) return;
    // The ref is only a fast path: after a cold start it is empty and the
    // outbox is the sole record that anything was ever said.
    const visit = voiceVisitRef.current;
    const wav = pendingVoiceRef.current ?? (saved === undefined ? await readPendingVoice(voiceMailboxId) : saved);
    if (!wav || visit !== voiceVisitRef.current || voicePhaseRef.current !== 'idle' ||
        voiceAcquisitionRef.current || recordingRef.current) return;
    // Claim synchronously: wake and the retry timer can fire in the same turn.
    voicePhaseRef.current = 'transcribing';
    setVoicePhase('transcribing');
    await transcribeVoice(wav, { isOutboxRetry: true });
  }, [
    transcribeVoice, voiceMailboxId, voicePhaseRef, voiceAcquisitionRef, recordingRef,
    voiceVisitRef, pendingVoiceRef, setVoicePhase,
  ]);
  useEffect(() => onWake(() => void retryPendingVoice()), [retryPendingVoice]);
  const retryOnTimer = useEffectEvent(retryPendingVoice);
  // A gateway can recover without a browser online event or an app wake.
  useEffect(() => {
    if (!voiceFailures || voicePhase !== 'idle' || !pendingVoiceRef.current) return;
    const delay = Math.min(30_000, 1000 * 2 ** (voiceFailures - 1));
    const timer = setTimeout(() => void retryOnTimer(), delay);
    return () => clearTimeout(timer);
  }, [voiceFailures, voicePhase, pendingVoiceRef]);
  // Cold start / session switch: adopt whatever this session still owes.
  useEffect(() => {
    let cancelled = false;
    void readPendingVoice(voiceMailboxId).then((saved) => {
      if (!cancelled) void retryPendingVoice(saved);
    });
    return () => { cancelled = true; };
  }, [voiceMailboxId, retryPendingVoice]);
  useEffect(() => {
    retryPendingVoiceRef.current = retryPendingVoice;
  });

  useEffect(() => {
    voiceMountedRef.current = true;
    return () => {
      voiceMountedRef.current = false;
      voiceVisitRef.current++;
      if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
      voiceHandoffRef.current = null;
      // A dev Fast Refresh runs this cleanup and mounts the screen again.
      shelveRecording(true);
      speechOutput.stop();
    };
  }, [voiceMountedRef, voiceVisitRef, voiceAcquisitionRef, voiceHandoffRef, shelveRecording]);

  return {
    setVoiceTranscribed, liveView, inVoice, voicePreview, dictatedRef, appendDictation, finishVoice,
    finishVoiceRef, retryPendingVoice,
  };
}
