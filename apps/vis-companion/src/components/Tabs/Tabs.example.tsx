import { useState } from 'react';
import { LogIcon, SidebarTabIcon } from '@/components/Icons';
import { Example, Preview } from '@/design/Example';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup';
import { Tabs } from './Tabs';

export const group = 'Controls';

const views = [{ id: 'files', label: 'Files' }, { id: 'review', label: 'Review' }, { id: 'log', label: 'Log' }] as const;
const iconViews = views.map((view) => ({ ...view, icon: view.id === 'log' ? <LogIcon /> : <SidebarTabIcon tab={view.id} /> }));
const hint = 'type-ui text-dialog-hint';

export default function TabsExample() {
  const [variant, setVariant] = useState('Default');
  const [selected, setSelected] = useState('files');
  const label = views.find(view => view.id === selected)?.label;
  const bar = variant === 'Bar' ? { className: 'flex items-stretch border-b border-edge bg-panel-2', tabClassName: 'picker-height' } : undefined;
  return (
    <Example component="Tabs" summary="Change the tab style without losing the selected view. Arrow keys move between tabs.">
      <Preview controls={
        <ToggleGroup type="single" variant="picker" aria-label="Tab style" value={variant} onValueChange={setVariant}>
          {['Default', 'Bar', 'Digest'].map(style => <ToggleGroupItem key={style} value={style}>{style}</ToggleGroupItem>)}
        </ToggleGroup>
      }>
        <div className="w-full min-w-0 overflow-hidden">
          <Tabs label="Project tabs" choices={bar ? iconViews : views} selected={selected} onSelect={setSelected}
            bar={bar} digest={variant === 'Digest'}>
            <p className={`py-(--layout-sm) ${hint}`}>{label} panel</p>
          </Tabs>
        </div>
      </Preview>
    </Example>
  );
}
