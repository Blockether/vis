import { useState } from 'react';
import { RangeSlider } from '@/components/RangeSlider/RangeSlider';
import { Example, Field, Row } from '@/design/Example';
import { ProgressMeter, ProgressRing } from './ProgressMeter';

export const group = 'Feedback';

export default function ProgressMeterExample() {
  const [percent, setPercent] = useState(40);
  return (
    <Example component="ProgressMeter" summary="Shows how much of the work is done, as a bar or a ring.">
      <Field label="value">
        <RangeSlider aria-label="Done" min={0} max={100} value={percent} onChange={event => setPercent(event.target.valueAsNumber)} />
      </Field>
      <Field label="bar"><ProgressMeter label="Upload" value={percent / 100} /></Field>
      <Row label="ring"><ProgressRing value={percent / 100} /><span className="type-ui text-dialog-hint">{percent}%</span></Row>
      <Field label="empty"><ProgressMeter label="Not started" value={0} /></Field>
      <Field label="full"><ProgressMeter label="Finished" value={1} /></Field>
      <Row label="ring, no value"><ProgressRing /></Row>
    </Example>
  );
}
