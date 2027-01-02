import { useId, useState } from 'react';
import { CollapsibleContent } from '@/components/Collapsible';
import { ChevronIcon, FolderIcon } from '@/components/Icons';
import { Example } from '@/design/Example';
import { Radio } from '@/components/Radio';
import { iconSize } from '@/lib/ui/classes';
import { Item } from '@/components/Item';
import { ItemGroup } from './ItemGroup';

export const group = 'Controls';

const projects = ['Companion', 'Gateway', 'Contract'] as const;

export default function ItemGroupExample() {
  const id = useId();
  const [open, setOpen] = useState(true);
  const [selected, setSelected] = useState<string>(projects[0]);
  return (
    <Example component="ItemGroup" summary="Join related rows along one border. Open Project and use the arrow keys to change the selection.">
      <ItemGroup className="w-full max-w-sm">
        <Item leading={<FolderIcon open={open} />} trailing={<ChevronIcon open={open} className={iconSize.row} />}
          aria-expanded={open} aria-controls={open ? id : undefined} onClick={() => setOpen(!open)}>
          <span className="emphasis-strong">Project</span>
          <span className="ml-auto truncate text-dialog-hint">{selected}</span>
        </Item>
        <CollapsibleContent id={id} open={open}>
          <ItemGroup role="radiogroup" aria-label="Project">
            {projects.map(name => (
              <Item key={name} leading={<Radio checked={selected === name} onCheckedChange={() => setSelected(name)} />}>
                {name}
              </Item>
            ))}
          </ItemGroup>
        </CollapsibleContent>
      </ItemGroup>
    </Example>
  );
}
