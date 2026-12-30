import { useState, type ComponentProps } from 'react';
import { Select } from '@/components/Select/Select';
import { Example, Row } from '@/design/Example';
import { QrScannerView } from './QrScannerView';

export const group = 'Files and media';

type State = Pick<ComponentProps<typeof QrScannerView>, 'phase' | 'error' | 'slowStart' | 'noHitYet'>;

const states = {
  Starting: { phase: 'starting' },
  'Slow start': { phase: 'starting', slowStart: true },
  Live: { phase: 'live' },
  'No code found': { phase: 'live', noHitYet: true },
  'Reading a photo': { phase: 'busy' },
  Failed: { phase: 'error', error: 'Camera access was denied. Allow camera access to scan a QR code.' },
} satisfies Record<string, State>;
type Name = keyof typeof states;
const names = Object.keys(states).filter((name): name is Name => name in states);

export default function QrScannerViewExample() {
  const [name, setName] = useState<Name>('Starting');
  return (
    <Example component="QrScannerView" summary="The screen of the QR scanner. Its owner gives it the camera and the state.">
      <Row label="state">
        <Select aria-label="Scanner state" options={names.map(value => ({ value, label: value }))} value={name}
          onValueChange={value => setName(names.find(one => one === value) ?? 'Starting')} />
      </Row>
      <Row label="screen">
        <div className="w-full max-w-sm border border-edge p-(--layout-md)">
          <QrScannerView {...states[name]} onCancel={() => setName('Failed')} onPhoto={() => setName('Reading a photo')} />
        </div>
      </Row>
    </Example>
  );
}
