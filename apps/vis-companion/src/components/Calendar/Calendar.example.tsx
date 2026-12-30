import { useState } from 'react';
import { Example, Field, Row } from '@/design/Example';
import { Calendar, DateTimeField, TimeField } from './Calendar';

export const group = 'Overlays';

const today = '2026-10-11';

export default function CalendarExample() {
  const [day, setDay] = useState('2026-10-14');
  const [time, setTime] = useState({ hour: 9, minute: 30 });
  const [moment, setMoment] = useState('2026-10-14T09:30');
  const [empty, setEmpty] = useState('');
  return (
    <Example component="Calendar" summary="A month of days, a time field, and one field that opens both.">
      <Row label="Calendar">
        <div className="w-full max-w-xs border border-edge p-(--layout-sm)">
          <Calendar value={day} today={today} min={today} onValueChange={setDay} />
        </div>
      </Row>
      <Row label="TimeField">
        <TimeField {...time} onTimeChange={(hour, minute) => setTime({ hour, minute })} />
        <TimeField {...time} disabled onTimeChange={() => {}} />
      </Row>
      <Field label="DateTimeField"><DateTimeField aria-label="Run at" today={today} isFutureOnly value={moment} onValueChange={setMoment} /></Field>
      <Field label="empty"><DateTimeField aria-label="Start at" today={today} value={empty} onValueChange={setEmpty} /></Field>
      <Field label="disabled"><DateTimeField aria-label="Ended at" today={today} disabled value={moment} onValueChange={setMoment} /></Field>
    </Example>
  );
}
