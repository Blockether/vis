import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { LiveVoiceSession, type LiveVoiceView } from '@/lib/live-voice';
import { LiveVoiceDock } from './LiveVoiceDock';

export const group = 'Feedback';

const offline = async () => { throw new Error('The example has no gateway.'); };
const gateway = {
  liveVoiceCapabilities: offline, startLiveVoice: offline, liveVoiceSnapshot: offline, endLiveVoice: offline,
  liveVoiceMediaUrl: (path: string) => path,
};
const audio = {
  prepare: async () => {}, capture: async () => {}, stopCapture: () => {}, play: () => {}, stopOutput: () => {}, close: () => {},
};
const voices: { label: string; first: Partial<LiveVoiceView> }[] = [
  { label: 'connecting', first: { phase: 'starting' } },
  { label: 'listening', first: { phase: 'live' } },
  { label: 'muted', first: { phase: 'live', muted: true } },
];

function Voice({ label, first, canOpen = true }: { label: string; first: Partial<LiveVoiceView>; canOpen?: boolean }) {
  const [opened, setOpened] = useState(false);
  const [view, setView] = useState<LiveVoiceView>();
  const create = () => new LiveVoiceSession({ gateway, audio, sid: 'example', changed: setView });
  const [session, setSession] = useState(create);
  const voice = { base: 'example', sid: 'example', title: 'Fix the sticky header', session, view: view ?? { ...session.current(), ...first } };
  function restart() {
    setSession(create());
    setView(undefined);
  }
  return (
    <Row label={label}>
      <div className="w-full min-w-0">
        <LiveVoiceDock voice={voice} onOpen={canOpen ? () => setOpened(true) : null} />
        {voice.view.phase === 'closed' && <Button onClick={restart}>Start again</Button>}
        {opened && <p role="status" className="pt-(--layout-xs) type-ui text-dialog-hint">The session is open.</p>}
      </div>
    </Row>
  );
}

export default function LiveVoiceDockExample() {
  return (
    <Example component="LiveVoiceDock" summary="Hands-free voice that runs in another session.">
      {voices.map((item) => <Voice key={item.label} {...item} />)}
      <Voice label="no way back" first={{ phase: 'live' }} canOpen={false} />
    </Example>
  );
}
