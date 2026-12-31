import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { ArchiveIcon, PencilIcon, PinIcon, TrashIcon } from '@/components/Icons/Icons';
import { Switch } from '@/components/Switch/Switch';
import { Example, Row } from '@/design/Example';
import { SwipeActions } from './SwipeActions';

export const group = 'Sessions';

const start = [
  { id: 'default', title: 'Fix the sticky header' },
  { id: 'selected', title: 'Review the wire change' },
  { id: 'current', title: 'A long title that has to end before the menu of its row, also on a phone' },
  { id: 'menu shown', title: 'Release notes' },
];

export default function SwipeActionsExample() {
  const [rows, setRows] = useState(start);
  const [isOn, setOn] = useState(true);
  const [status, setStatus] = useState('Slide a row to the left. With a mouse, press the right button.');
  const actions = (id: string, title: string) => [
    { key: 'star', label: 'Star', icon: <PinIcon />, tone: 'accent' as const, onSelect: () => setStatus(`Starred: ${title}`) },
    { key: 'rename', label: 'Rename', icon: <PencilIcon />, onSelect: () => setStatus(`Rename: ${title}`) },
    { key: 'archive', label: 'Archive', icon: <ArchiveIcon />, onSelect: () => setStatus(`Archived: ${title}`) },
    { key: 'delete', label: 'Delete', icon: <TrashIcon />, tone: 'danger' as const, menuGroup: 1,
      onSelect: () => setRows(rows.filter((row) => row.id !== id)) },
  ];
  return (
    <Example component="SwipeActions" summary="A row with actions: a drawer under a finger, a menu under a pointer.">
      <Row label="rows">
        <div className="w-full min-w-0 max-w-md divide-y divide-edge border border-edge bg-panel">
          {rows.map(({ id, title }) => (
            <div key={id} className={id === 'current' ? 'bg-standing' : undefined}>
              <SwipeActions label={title} actions={actions(id, title)} isSelected={id === 'selected'} isCurrent={id === 'current'}
                compactMenu={id === 'menu shown' ? 'visible' : true}
                trailing={id === 'menu shown' && (
                  <span className="flex items-center pr-(--layout-gutter)"><Switch label={title} className="switch-small" checked={isOn} onCheckedChange={setOn} /></span>
                )}>
                <span className="truncate px-(--layout-gutter) py-(--layout-md) type-ui">{title}</span>
              </SwipeActions>
            </div>
          ))}
          {!rows.length && <p className="p-(--layout-md) type-ui text-dialog-hint">No rows.</p>}
        </div>
      </Row>
      <p role="status" className="type-ui text-dialog-hint">{status}</p>
      {rows.length < start.length && <Button onClick={() => setRows(start)}>Restore rows</Button>}
    </Example>
  );
}
