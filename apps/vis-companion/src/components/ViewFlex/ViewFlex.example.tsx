import { Example, Row } from '@/design/Example';
import { ViewFlex } from './ViewFlex';

export const group = 'Transcript';

const names = ['Types', 'Tests', 'Lint', 'Build'];
const cells = names.map((name) => <div key={name} className="border border-edge px-(--layout-md) py-(--layout-sm) type-ui">{name}</div>);

export default function ViewFlexExample() {
  return (
    <Example component="ViewFlex" summary="Puts the parts of a view in a row or a column.">
      <Row label="row"><div className="w-full min-w-0"><ViewFlex direction="row" is_wrapping gap="sm">{cells}</ViewFlex></div></Row>
      <Row label="spread"><div className="w-full min-w-0"><ViewFlex direction="row" is_wrapping gap="sm" justify="between">{cells.slice(0, 2)}</ViewFlex></div></Row>
      <Row label="column"><div className="w-full min-w-0"><ViewFlex gap="xs">{cells.slice(0, 2)}</ViewFlex></div></Row>
    </Example>
  );
}
