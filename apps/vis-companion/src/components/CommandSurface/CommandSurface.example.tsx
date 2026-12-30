import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { Kbd } from '@/components/Kbd/Kbd';
import { Example, Row } from '@/design/Example';
import { CommandRegistry, useCommands } from '@/lib/command-registry';
import { ChordBand, CommandPalette, CommandSurface } from './CommandSurface';
import { CommandProvider, CommandScope } from './commands';

export const group = 'Overlays';

function SessionCommands({ onRun }: { onRun: (name: string) => void }) {
  useCommands({
    'show-sessions': () => onRun('switch session'),
    'pick-model': () => onRun('choose model'),
    'pick-file': () => onRun('attach file'),
    settings: () => onRun('settings'),
  });
  return null;
}

export default function CommandSurfaceExample() {
  const [registry] = useState(() => new CommandRegistry());
  const [isOn, setOn] = useState(true);
  const [list, setList] = useState<'palette' | 'help'>();
  const [hasBand, setBand] = useState(false);
  const [last, setLast] = useState('');
  return (
    <CommandProvider registry={registry}>
      <Example component="CommandSurface" summary="Run a command by its keys or by its name.">
        <CommandScope isOn={isOn}><SessionCommands onRun={setLast} /></CommandScope>
        <CommandSurface />
        <Row label="keys">
          <span className="flex items-center gap-(--layout-xs) type-ui text-dialog-hint">
            <Kbd keyName="C-x" size="text" /><Kbd keyName="p" size="text" /> opens the palette
          </span>
        </Row>
        <Row label="lists">
          <Button aria-haspopup="dialog" onClick={() => setList('palette')}>Command palette</Button>
          <Button aria-haspopup="dialog" onClick={() => setList('help')}>Keyboard shortcuts</Button>
        </Row>
        <Row label="key band">
          <Button aria-pressed={hasBand} onClick={() => setBand(!hasBand)}>{hasBand ? 'Hide band' : 'Show band'}</Button>
        </Row>
        <Row label="scope"><Checkbox variant="bare" checked={isOn} onCheckedChange={setOn}>The session has commands</Checkbox></Row>
        <Row label="last command"><span role="status" className="type-ui text-dialog-hint">{last || 'None'}</span></Row>
        {hasBand && <ChordBand registry={registry} group={null} />}
        {list && <CommandPalette registry={registry} mode={list} onClose={() => setList(undefined)} />}
      </Example>
    </CommandProvider>
  );
}
