import { useState } from 'react';
import { Example } from '@/design/Example';
import { Radio } from '@/components/Radio/Radio';
import { Item, ItemGroup } from './Item';

export const group = 'Controls';

const projects = ['Companion', 'Gateway', 'Contract'] as const;

export default function ItemExample() {
  const [selected, setSelected] = useState<string>(projects[0]);
  return (
    <Example component="Item" summary="Choose one project.">
      <ItemGroup role="radiogroup" aria-label="Project" className="w-full sm:w-[calc((100%-var(--layout-lg))/2)]">
        {projects.map(name => (
          <Item key={name} leading={<Radio checked={selected === name} onCheckedChange={() => setSelected(name)} />}>
            {name}
          </Item>
        ))}
      </ItemGroup>
    </Example>
  );
}
