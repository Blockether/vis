import { useState } from 'react';
import { TrashIcon } from '@/components/Icons/Icons';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { Item, ItemChoice, ItemChoiceCell, ItemConfirm, ItemGroup, ItemOption } from './Item';

export const group = 'Controls';

const projects = ['Companion', 'Gateway', 'Contract'] as const;

export default function ItemExample() {
  const [selected, setSelected] = useState<string>(projects[0]);
  const [isAsking, setAsking] = useState(false);
  return (
    <Example component="Item" summary="Rows, choices, options and a confirmation in place.">
      <div className="grid w-full items-start gap-(--layout-lg) sm:grid-cols-2">
        <ItemGroup>
          {projects.map((name) => (
            <Item key={name} variant="outline" selected={selected === name} aria-pressed={selected === name} onClick={() => setSelected(name)}>
              <Text variant="option" ink="inherit">{name}</Text>
            </Item>
          ))}
        </ItemGroup>
        <ItemGroup role="radiogroup" aria-label="Project">
          {projects.map((name) => (
            <ItemChoice key={name} role="radio" aria-checked={selected === name} checked={selected === name}
              mark={selected === name ? '●' : '○'} onClick={() => setSelected(name)}>{name}</ItemChoice>
          ))}
        </ItemGroup>
        <div role="listbox" aria-label="Suggestions">
          {projects.map((name) => (
            <ItemOption key={name} selected={selected === name} className="items-center type-ui" onClick={() => setSelected(name)}>{name}</ItemOption>
          ))}
        </div>
        <div className="grid gap-(--layout-pixel) border border-edge-strong bg-edge-strong">
          {projects.map((name) => (
            <ItemChoiceCell key={name} title={name} sub="main" isLeaf selected={selected === name} onClick={() => setSelected(name)} />
          ))}
        </div>
        <div className="border border-edge-strong">
          {isAsking
            ? <ItemConfirm question="Remove project?" cost="The files stay on disk." confirmLabel="Yes, remove"
              onKeep={() => setAsking(false)} onConfirm={() => setAsking(false)} />
            : <Item onClick={() => setAsking(true)}><TrashIcon className="size-(--icon-row)" /><Text variant="option" ink="inherit">Remove project</Text></Item>}
        </div>
        <Item size="sm" disabled><Text variant="option" ink="inherit">Small, disabled</Text></Item>
      </div>
    </Example>
  );
}
