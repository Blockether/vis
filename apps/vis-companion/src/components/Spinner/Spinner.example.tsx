import { Example, Row } from '@/design/Example';
import { Spinner } from './Spinner';

export const group = 'Feedback';

export default function SpinnerExample() {
  return (
    <Example component="Spinner" summary="Work in progress, with the patterns of the terminal.">
      <Row label="default"><Spinner /><Spinner variant="accent" /></Row>
      {(['braille', 'dots', 'line', 'pulse'] as const).map((pattern) => (
        <Row key={pattern} label={pattern}><Spinner pattern={pattern} /><Spinner pattern={pattern} variant="accent" /></Row>
      ))}
    </Example>
  );
}
