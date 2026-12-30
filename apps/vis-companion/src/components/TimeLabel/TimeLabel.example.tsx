import { Example, Row } from '@/design/Example';
import { TimeLabel } from './TimeLabel';

export const group = 'Text';

export default function TimeLabelExample() {
  return (
    <Example component="TimeLabel" summary="A duration, with a clock or a divider.">
      <Row compact label="default"><TimeLabel>12s</TimeLabel></Row>
      <Row compact label="clock"><TimeLabel clock>1m 24s</TimeLabel></Row>
      <Row compact label="divided"><TimeLabel clock divided>3m 08s</TimeLabel></Row>
      <Row compact label="transcript"><TimeLabel clock transcript>42s</TimeLabel></Row>
    </Example>
  );
}
