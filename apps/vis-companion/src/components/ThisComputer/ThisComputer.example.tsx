import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { LocalEngine } from '@/lib/local-engine';
import { ThisComputer } from './ThisComputer';

export const group = 'Settings';

const log = ['Read the release list', 'Download vis 1.8.0', 'Check the signature'];
const running = { kind: 'running', version: '1.8.0', track: 'release', latest: '1.8.0' } satisfies LocalEngine;

/** Each verb moves the row to its next state. Nothing is installed. */
function Engine({ label, initial, canConnect, isCheckFailed }: {
  label: string; initial: LocalEngine; canConnect?: boolean; isCheckFailed?: boolean;
}) {
  const [engine, setEngine] = useState(initial);
  const [isPaired, setPaired] = useState(!canConnect);
  return (
    <Row label={label}>
      <div className="settings-view w-full min-w-0">
        <ThisComputer engine={engine} isCheckFailed={isCheckFailed}
          onInstall={() => setEngine({ kind: 'working', task: 'install', log })}
          onUpdate={() => setEngine({ kind: 'working', task: 'update', log })}
          onStart={() => setEngine(running)}
          onStop={() => { if (engine.kind === 'working') setEngine({ ...engine, kind: 'failed', reason: 'You stopped the task.' }); }}
          onCheck={() => setEngine(running)}
          onConnect={isPaired ? undefined : () => setPaired(true)} />
      </div>
    </Row>
  );
}

export default function ThisComputerExample() {
  return (
    <Example component="ThisComputer" summary="Vis on this computer: install, start, connect or update it.">
      <Engine label="absent" initial={{ kind: 'absent' }} />
      <Engine label="working" initial={{ kind: 'working', task: 'install', log }} />
      <Engine label="failed" initial={{ kind: 'failed', task: 'start', reason: 'Port 7890 is in use.', log: ['Start the gateway', 'Address already in use'] }} />
      <Engine label="stopped" initial={{ kind: 'stopped', version: '1.8.0', track: 'release' }} />
      <Engine label="not paired" initial={running} canConnect />
      <Engine label="update" initial={{ ...running, version: '1.7.2' }} />
      <Engine label="no answer" initial={{ kind: 'running', version: '1.8.0', track: 'beta' }} isCheckFailed />
    </Example>
  );
}
