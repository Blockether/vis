import { useState } from 'react';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { LocalEngine } from '@/lib/local-engine';
import { ThisComputer } from './ThisComputer';

export const group = 'Settings';

const log = ['Read the release list', 'Download vis 1.8.0', 'Check the signature'];
const running = { kind: 'running', version: '1.8.0', track: 'release', latest: '1.8.0' } satisfies LocalEngine;

/** Each verb moves the row to its next state. Nothing is installed. */
function Engine({ initial, canConnect, isCheckFailed }: {
  initial: LocalEngine; canConnect?: boolean; isCheckFailed?: boolean;
}) {
  const [engine, setEngine] = useState(initial);
  const [isPaired, setPaired] = useState(!canConnect);
  return (
    <div className="settings-view w-full min-w-0">
      <ThisComputer engine={engine} isCheckFailed={isCheckFailed}
        onInstall={() => setEngine({ kind: 'working', task: 'install', log })}
        onUpdate={() => setEngine({ kind: 'working', task: 'update', log })}
        onStart={() => setEngine(running)}
        onStop={() => { if (engine.kind === 'working') setEngine({ ...engine, kind: 'failed', reason: 'You stopped the task.' }); }}
        onCheck={() => setEngine(running)}
        onConnect={isPaired ? undefined : () => setPaired(true)} />
    </div>
  );
}

const states = {
  Absent: { kind: 'absent' },
  Working: { kind: 'working', task: 'install', log },
  Failed: { kind: 'failed', task: 'start', reason: 'Port 7890 is in use.', log: ['Start the gateway', 'Address already in use'] },
  Stopped: { kind: 'stopped', version: '1.8.0', track: 'release' },
  Unpaired: running,
  Update: { ...running, version: '1.7.2' },
  Offline: { kind: 'running', version: '1.8.0', track: 'beta' },
} satisfies Record<string, LocalEngine>;

export default function ThisComputerExample() {
  const mode = useVariants('Absent', 'Working', 'Failed', 'Stopped', 'Unpaired', 'Update', 'Offline');
  return (
    <Example component="ThisComputer" summary="Choose a starting state. Try installing, starting or connecting to Vis in this simulation." variants={mode}>
      <Engine key={mode.selected} initial={states[mode.selected]} canConnect={mode.selected === 'Unpaired'}
        isCheckFailed={mode.selected === 'Offline'} />
    </Example>
  );
}
