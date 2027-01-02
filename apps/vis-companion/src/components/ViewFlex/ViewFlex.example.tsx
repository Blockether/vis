import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ViewFlex } from './ViewFlex';

export const group = 'Transcript';

const names = ['Types', 'Tests', 'Lint', 'Build'];
const cells = names.map((name) => <div key={name} className="border border-edge px-(--layout-md) py-(--layout-sm) type-ui">{name}</div>);

export default function ViewFlexExample() {
  const mode = useVariants('Row', 'Spread', 'Column');
  const column = mode.selected === 'Column';
  return (
    <Example component="ViewFlex" summary="Puts the parts of a view in a row or a column." variants={mode}>
      <ViewFlex className="w-full" direction={column ? 'column' : 'row'} is_wrapping={!column} gap={column ? 'xs' : 'sm'}
        justify={mode.selected === 'Spread' ? 'between' : 'start'}>{cells}</ViewFlex>
    </Example>
  );
}
