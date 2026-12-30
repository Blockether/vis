import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { full, type Group } from '@/lib/workspace';
import { WorkspaceDivider } from './WorkspaceDivider';

export const group = 'Sessions';

const pane = (id: string): Group => ({ id, tabs: [], active: '' });

function Panes({ across }: { across: boolean }) {
  const [ratio, setRatio] = useState(0.5);
  const size = 100 * ratio + '%';
  return (
    <Row label={across ? 'side by side' : 'stacked'}>
      <div className={'relative flex h-40 w-full overflow-hidden border border-edge bg-panel type-ui text-dialog-hint' + (across ? '' : ' flex-col')}>
        <div style={across ? { width: size } : { height: size }} className="shrink-0 bg-panel-2 p-(--layout-md)">{Math.round(100 * ratio)}%</div>
        <div className="p-(--layout-md)">{100 - Math.round(100 * ratio)}%</div>
        <WorkspaceDivider box={full} split={{ id: 'example', across, ratio, first: pane('first'), second: pane('second') }}
          resize={(next) => setRatio(Math.max(0.1, Math.min(0.9, next)))} />
      </div>
    </Row>
  );
}

export default function WorkspaceDividerExample() {
  return (
    <Example component="WorkspaceDivider" summary="The line between two groups of tabs. Drag it, use the arrow keys, or press twice to center it.">
      <Panes across />
      <Panes across={false} />
    </Example>
  );
}
