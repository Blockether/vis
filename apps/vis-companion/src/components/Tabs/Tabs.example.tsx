import { useState } from 'react';
import { LogIcon, SidebarTabIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { Tabs } from './Tabs';

export const group = 'Controls';

const views = [{ id: 'files', label: 'Files' }, { id: 'review', label: 'Review' }, { id: 'log', label: 'Log' }] as const;
const iconViews = views.map((view) => ({ ...view, icon: view.id === 'log' ? <LogIcon /> : <SidebarTabIcon tab={view.id} /> }));
const hint = 'type-ui text-dialog-hint';

function TabVariant({ variant }: { variant: 'default' | 'bar' | 'digest' }) {
  const [selected, setSelected] = useState('files');
  const label = views.find(view => view.id === selected)?.label;
  const bar = variant === 'bar' ? { className: 'flex items-stretch border-b border-edge bg-panel-2', tabClassName: 'picker-height' } : undefined;
  return (
    <Row label={variant}>
      <div className="w-full min-w-0 overflow-hidden">
        <Tabs label={variant + ' tabs'} choices={bar ? iconViews : views} selected={selected} onSelect={setSelected}
          bar={bar} digest={variant === 'digest'}>
          <p className={`py-(--layout-sm) ${hint}`}>{label} panel</p>
        </Tabs>
      </div>
    </Row>
  );
}

export default function TabsExample() {
  return (
    <Example component="Tabs" summary="Views that share one panel. Arrow keys move between them.">
      <TabVariant variant="default" />
      <TabVariant variant="bar" />
      <TabVariant variant="digest" />
    </Example>
  );
}
