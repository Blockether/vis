import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { NewSessionRow } from './NewSessionRow';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function NewSessionRowExample() {
  const [count, setCount] = useState(0);
  return (
    <Example component="NewSessionRow" summary="Starts a session in the project that it names.">
      <Row label="in a project"><div className={frame}><NewSessionRow where="companion" onPress={() => setCount(count + 1)} /></div></Row>
      <Row label="busy"><div className={frame}><NewSessionRow where={null} isBusy onPress={() => {}} /></div></Row>
      <Row label="disabled"><div className={frame}><NewSessionRow where={null} disabled onPress={() => {}} /></div></Row>
      <Row label="started"><span className="type-ui text-dialog-hint">{count}</span></Row>
    </Example>
  );
}
