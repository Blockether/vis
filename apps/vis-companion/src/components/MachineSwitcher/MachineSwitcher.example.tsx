import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { MachineGap, MachineProjectsButton, MachineSwitcher, MachineTab } from './MachineSwitcher';

export const group = 'Sessions';

const machines = [{ name: 'tower', unread: 0 }, { name: 'mini', unread: 3 }];

export default function MachineSwitcherExample() {
  const [machine, setMachine] = useState('tower');
  const [note, setNote] = useState<string | null>(null);
  const [projects, setProjects] = useState(0);
  return (
    <Example component="MachineSwitcher" summary="One tab for each machine. A machine without an answer says so in its tab.">
      <Row label="machines">
        <MachineSwitcher>
          {machines.map(({ name, unread }) => (
            <MachineTab key={name} isOn={machine === name} unread={unread} onClick={() => setMachine(name)}>{name}</MachineTab>
          ))}
          <MachineTab isOn={false} isDown isNoteError note={note} label="Reconnect to laptop" onClick={() => setNote('Unable to connect')}>laptop</MachineTab>
        </MachineSwitcher>
      </Row>
      <Row label="projects"><MachineProjectsButton machine={machine} onPress={() => setProjects(projects + 1)} /><span className="type-ui text-dialog-hint">Added: {projects}</span></Row>
      <Row label="gap"><div className="w-full max-w-md border border-edge bg-panel"><MachineGap /></div></Row>
    </Example>
  );
}
