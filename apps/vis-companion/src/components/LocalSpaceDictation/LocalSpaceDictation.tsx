import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import { DictateControl } from '@/components/DictateButton/DictateButton';

// Only the explicitly local Web Speech API is supported. Older implementations may send audio off-device.
interface LocalRecognition {
  processLocally: boolean;
  lang: string;
  continuous: boolean;
  onstart: (() => void) | null;
  onend: (() => void) | null;
  onerror: ((event: { error: string }) => void) | null;
  onresult: ((event: { results: ArrayLike<{ isFinal: boolean; 0: { transcript: string } }> }) => void) | null;
  start: () => void;
  stop: () => void;
  abort: () => void;
}

interface RecognitionConstructor {
  new (): LocalRecognition;
  available?: (options: { langs: string[]; processLocally: true }) => Promise<string>;
}

function recognitionAPI() {
  const browser = window as Window & { SpeechRecognition?: RecognitionConstructor; webkitSpeechRecognition?: RecognitionConstructor };
  return browser.SpeechRecognition ?? browser.webkitSpeechRecognition;
}

type LanguagePack = { API: RecognitionConstructor; lang: string };
type Take = { recognition: LocalRecognition; words: string; timer?: number };
type Phase = 'idle' | 'starting' | 'recording' | 'finishing';
const DEADLINE_MS = 10_000;

export function LocalSpaceDictation({ disabled, onText, onBusy }: {
  disabled: boolean;
  onText: (text: string) => void;
  onBusy: (busy: boolean) => void;
}) {
  const [pack, setPack] = useState<LanguagePack>();
  useEffect(() => {
    const API = recognitionAPI();
    const lang = navigator.language;
    if (window.isSecureContext === false || !API?.available || !lang) return;
    let live = true;
    void API.available({ langs: [lang], processLocally: true }).then(state => {
      if (live && state === 'available') setPack({ API, lang });
    }).catch(() => undefined);
    return () => { live = false; };
  }, []);

  if (!pack) return null;
  if (disabled) return <DictateControl active={false} disabled onClick={() => undefined} />;
  return <LocalSpeechControl pack={pack} onText={onText} onBusy={onBusy} />;
}

function LocalSpeechControl({ pack, onText, onBusy }: {
  pack: LanguagePack;
  onText: (text: string) => void;
  onBusy: (busy: boolean) => void;
}) {
  const [phase, setPhase] = useState<Phase>('idle');
  const [error, setError] = useState('');
  const current = useRef<Take | null>(null);
  const callbacks = useRef({ onText, onBusy });

  useLayoutEffect(() => { callbacks.current = { onText, onBusy }; });

  function detach(take: Take) {
    if (current.current !== take) return false;
    current.current = null;
    window.clearTimeout(take.timer);
    take.recognition.onstart = take.recognition.onend = take.recognition.onerror = take.recognition.onresult = null;
    return true;
  }

  function cancel(update: boolean) {
    const take = current.current;
    if (!take || !detach(take)) return;
    try { take.recognition.abort(); } catch { /* The browser may already have stopped. */ }
    if (update) setPhase('idle');
    callbacks.current.onBusy(false);
  }

  useLayoutEffect(() => () => cancel(false), []);

  function complete(take: Take, words: string, message: string) {
    if (!detach(take)) return;
    setPhase('idle');
    if (words) callbacks.current.onText(words);
    else setError(message);
    callbacks.current.onBusy(false);
  }

  function waitForBrowser(take: Take) {
    window.clearTimeout(take.timer);
    take.timer = window.setTimeout(() => {
      if (current.current !== take) return;
      cancel(true);
      setError('On-device dictation did not respond.');
    }, DEADLINE_MS);
  }

  function dictate() {
    const previous = current.current;
    if (previous) {
      if (phase !== 'recording') return;
      setPhase('finishing');
      waitForBrowser(previous);
      try { previous.recognition.stop(); } catch { cancel(true); }
      return;
    }
    setError('');
    try {
      const recognition = new pack.API();
      if (!('processLocally' in recognition)) {
        setError('On-device recognition is unavailable.');
        return;
      }
      recognition.processLocally = true;
      if (!recognition.processLocally) {
        setError('On-device recognition is unavailable.');
        return;
      }
      recognition.lang = pack.lang;
      recognition.continuous = true;
      const take = { recognition, words: '' };
      current.current = take;
      recognition.onstart = () => {
        if (current.current !== take) return;
        window.clearTimeout(current.current.timer);
        setPhase('recording');
      };
      recognition.onresult = ({ results }) => {
        if (current.current !== take) return;
        take.words = Array.from(results)
          .filter(result => result.isFinal)
          .map(result => result[0].transcript.trim())
          .filter(Boolean)
          .join(' ');
      };
      recognition.onend = () => complete(take, take.words, 'No speech recognised.');
      recognition.onerror = ({ error }) => complete(take, '', error === 'no-speech' ? 'No speech recognised.' : 'On-device dictation failed.');
      setPhase('starting');
      callbacks.current.onBusy(true);
      waitForBrowser(take);
      recognition.start();
    } catch (cause) {
      cancel(true);
      setError(cause instanceof Error ? cause.message : 'On-device dictation failed.');
    }
  }

  return (
    <>
      <DictateControl active={phase === 'recording'} disabled={phase === 'starting' || phase === 'finishing'} onClick={dictate} />
      {error && <span role="alert" className="min-w-0 break-words type-detail text-err-ink">{error}</span>}
    </>
  );
}
