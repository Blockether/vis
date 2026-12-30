import { Example } from '@/design/Example';
import { ViewGrid } from './ViewGrid';

export const group = 'Transcript';

const names = ['Types', 'Tests', 'Lint', 'Build'];
const cells = names.map((name) => <div key={name} className="border border-edge px-(--layout-md) py-(--layout-sm) type-ui">{name}</div>);

export default function ViewGridExample() {
  return (
    <Example component="ViewGrid" summary="Puts the parts of a view in columns that fit the width.">
      <div className="w-full min-w-0"><ViewGrid columns={3} min_width="xs" gap="sm">{cells}</ViewGrid></div>
    </Example>
  );
}
