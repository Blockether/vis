import { useEffect, useLayoutEffect, useState } from 'react';
import { Example, Row } from '@/design/Example';
import { LocalSpaceDictation } from './LocalSpaceDictation';

export const group = 'Composer';

type Heard = { results: { isFinal: boolean; 0: { transcript: string } }[] };

/** Speech recognition that always hears the same sentence. It never opens the microphone. */
class ExampleRecognition {
  static available = async () => 'available';
  processLocally = false;
  lang = '';
  continuous = false;
  onstart: (() => void) | null = null;
  onend: (() => void) | null = null;
  onerror: (() => void) | null = null;
  onresult: ((event: Heard) => void) | null = null;
  start() { this.onstart?.(); }
  stop() {
    this.onresult?.({ results: [{ isFinal: true, 0: { transcript: 'Move the header down.' } }] });
    this.onend?.();
  }
  abort() {}
}

/** The control reads the browser one time, when it mounts. Its own browser API then comes back. */
function useExampleRecognition() {
  const [own] = useState(() => Object.getOwnPropertyDescriptor(window, 'SpeechRecognition'));
  useLayoutEffect(() => {
    Object.defineProperty(window, 'SpeechRecognition', { configurable: true, writable: true, value: ExampleRecognition });
  }, []);
  useEffect(() => {
    if (own) Object.defineProperty(window, 'SpeechRecognition', own);
    else Reflect.deleteProperty(window, 'SpeechRecognition');
  }, [own]);
}

export default function LocalSpaceDictationExample() {
  useExampleRecognition();
  const [text, setText] = useState('');
  const [isBusy, setBusy] = useState(false);
  return (
    <Example component="LocalSpaceDictation" summary="Dictation that stays on this device. Press once to start and once to stop.">
      <Row compact label="default">
        <LocalSpaceDictation disabled={false} onText={setText} onBusy={setBusy} />
        <span role="status" className="type-ui text-dialog-hint">{isBusy ? 'Listening…' : text}</span>
      </Row>
      <Row compact label="disabled"><LocalSpaceDictation disabled onText={setText} onBusy={setBusy} /></Row>
    </Example>
  );
}
