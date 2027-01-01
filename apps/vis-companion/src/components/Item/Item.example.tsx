import { useId, useState } from 'react';
import { CollapsibleContent } from '@/components/Collapsible';
import { ChevronIcon, FolderIcon } from '@/components/Icons';
import { Example } from '@/design/Example';
import { Radio } from '@/components/Radio';
import { iconSize } from '@/lib/ui/classes';
import { Item, ItemGroup } from './Item';

export const group = 'Controls';

const projects = ['Companion', 'Gateway', 'Contract'] as const;

export default function ItemExample() {
  const id = useId();
  const [open, setOpen] = useState(true);
  const [selected, setSelected] = useState<string>(projects[0]);
  return (
    <Example component="Item" summary="An Item is a single row. The project row opens an ItemGroup of rows with Radio controls.">
      <div className="w-full min-w-0 max-w-sm">
        <Item leading={<FolderIcon open={open} />} trailing={<ChevronIcon open={open} className={iconSize.row} />}
          aria-expanded={open} aria-controls={open ? id : undefined} onClick={() => setOpen(!open)} className="type-ui">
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
      </div>
    </Example>
  );
}
