import { Separator } from '@/components/Separator/Separator';
import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { FolderIcon, MoreIcon, PencilIcon, TrashIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import {
  DropdownMenu, DropdownMenuContent, type DropdownMenuEntry, DropdownMenuItem, DropdownMenuLabel, DropdownMenuNote,
} from './DropdownMenu';

export const group = 'Overlays';

const projects = ['Companion', 'Gateway', 'Contract'] as const;
const hint = 'type-ui text-dialog-hint';

export default function DropdownMenuExample() {
  const [last, setLast] = useState('None');
  const [isWrapped, setWrapped] = useState(true);
  const [at, setAt] = useState<MenuPosition | null>(null);
  const close = () => setAt(null);
  const items: readonly DropdownMenuEntry[] = [
    { id: 'rename', label: 'Rename', icon: <PencilIcon className="size-(--icon-row)" /> },
    { id: 'wrap', label: 'Wrap lines', checked: isWrapped, indicator: 'checkbox' },
    { id: 'move', label: 'Move to', children: projects.map((label) => ({ id: label, label })) },
    { id: 'archive', label: 'Archive', disabled: true },
    { id: 'line', label: '', isSeparator: true },
    { id: 'delete', label: 'Delete', variant: 'destructive', icon: <TrashIcon className="size-(--icon-row)" /> },
  ];
  const select = (id: string) => {
    setLast(id);
    if (id === 'wrap') setWrapped(!isWrapped);
  };
  return (
    <Example component="DropdownMenu" summary="Commands with levels, checks and hints.">
      <DropdownMenu label="Actions" items={items} onSelect={select} />
      <DropdownMenu label="Spacious" items={items} onSelect={select} spacious />
      <DropdownMenu label="More actions" icon={<MoreIcon className="size-(--icon-action)" />} items={items} onSelect={select} />
      <DropdownMenu label="Disabled" items={items} onSelect={select} disabled />
      <Button onClick={(event) => setAt(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}>Detailed menu</Button>
      <span className={hint} role="status">Last: {last}</span>
      <DropdownMenu open={!!at} onOpenChange={close}>
        {at && (
          <DropdownMenuContent at={at} label="Project">
            <DropdownMenuLabel onClose={close} closeLabel="Close project menu">Project</DropdownMenuLabel>
            <DropdownMenuItem title="Companion" meta="main" hint="Open the project folder" icon={<FolderIcon open={false} />} isNavigation onSelect={close} />
            <DropdownMenuItem title="Gateway" badge="New" isCurrent onSelect={close} />
            <Separator orientation="horizontal" />
            <DropdownMenuItem title="Remove" variant="destructive" onSelect={close} />
            <DropdownMenuNote>No more projects</DropdownMenuNote>
          </DropdownMenuContent>
        )}
      </DropdownMenu>
    </Example>
  );
}
