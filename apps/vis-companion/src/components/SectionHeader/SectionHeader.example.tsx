import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { NewSessionIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { HeaderActions, SectionHeader } from './SectionHeader';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function SectionHeaderExample() {
  const [selected, setSelected] = useState('companion');
  return (
    <Example component="SectionHeader" summary="The band over a group of sessions, with its actions at the end.">
      <div className={frame}>
        {['companion', 'gateway'].map((name) => (
          <SectionHeader key={name} isSelected={selected === name}>
            <Button variant="plain" className="min-w-0 flex-1 px-(--layout-gutter) text-left type-ui" onClick={() => setSelected(name)}>{name}</Button>
            <HeaderActions align="center">
              <Button size="icon" variant="ghost" aria-label={`New session in ${name}`}><NewSessionIcon className="size-(--icon-action)" /></Button>
            </HeaderActions>
          </SectionHeader>
        ))}
      </div>
    </Example>
  );
}
