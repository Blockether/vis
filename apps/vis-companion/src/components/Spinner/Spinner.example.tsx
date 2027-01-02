import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Spinner } from './Spinner';

export const group = 'Feedback';

const patterns = { Default: undefined, Braille: 'braille', Dots: 'dots', Line: 'line', Pulse: 'pulse' } as const;

export default function SpinnerExample() {
  const pattern = useVariants('Default', 'Braille', 'Dots', 'Line', 'Pulse');
  const [accent, setAccent] = useState(false);
  return (
    <Example component="Spinner" summary="Choose a progress animation and its tone." variants={pattern}>
      <Preview controls={<Checkbox checked={accent} onCheckedChange={setAccent}>Accent</Checkbox>}>
        <Spinner pattern={patterns[pattern.selected]} variant={accent ? 'accent' : 'inherit'} />
      </Preview>
    </Example>
  );
}
