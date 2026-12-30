import { Example, Row } from '@/design/Example';
import { CopyButton } from './CopyButton';

export const group = 'Controls';

export default function CopyButtonExample() {
  return (
    <Example component="CopyButton" summary="Copies a value and confirms it in place.">
      <Row compact label="label"><CopyButton value="session-42" label="Copy session ID">Copy ID</CopyButton></Row>
      <Row compact label="icon"><CopyButton value="session-42" label="Copy" /></Row>
      <Row compact label="loads"><CopyButton value={async () => 'The whole answer'} label="Copy answer">Copy answer</CopyButton></Row>
      <Row compact label="fails"><CopyButton value={async () => { throw new Error('Offline'); }} label="Copy offline">Copy offline</CopyButton></Row>
    </Example>
  );
}
