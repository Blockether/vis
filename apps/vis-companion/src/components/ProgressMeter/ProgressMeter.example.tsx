import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { RangeSlider } from '@/components/RangeSlider';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ProgressMeter, ProgressRing } from './ProgressMeter';

export const group = 'Feedback';

export default function ProgressMeterExample() {
  const mode = useVariants('Bar', 'Ring');
  const [percent, setPercent] = useState(40);
  const [unknown, setUnknown] = useState(false);
  const ring = mode.selected === 'Ring';
  return (
    <Example component="ProgressMeter" summary="Adjust progress from empty to full. The ring also accepts an unknown value." variants={mode}>
      <Preview controls={<>
        <RangeSlider aria-label="Done" className="min-w-0 flex-1" min={0} max={100} disabled={ring && unknown}
          value={percent} onChange={event => setPercent(event.target.valueAsNumber)} />
        {ring && <Checkbox checked={unknown} onCheckedChange={setUnknown}>Unknown</Checkbox>}
      </>}>
        {ring ? <ProgressRing value={unknown ? undefined : percent / 100} />
          : <ProgressMeter label="Upload" value={percent / 100} />}
        <output className="shrink-0 type-ui text-dialog-hint">{ring && unknown ? 'Unknown' : percent + '%'}</output>
      </Preview>
    </Example>
  );
}
