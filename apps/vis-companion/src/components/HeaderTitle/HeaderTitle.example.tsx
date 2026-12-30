import { useState } from 'react';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { HeaderTitle } from './HeaderTitle';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function HeaderTitleExample() {
  const [name, setName] = useState('Work laptop');
  return (
    <Example component="HeaderTitle" summary="The name in a header, with its mark and the line that qualifies it.">
      <div className={`flex flex-col gap-(--layout-md) py-(--layout-md) ${frame}`}>
        <HeaderTitle mark={<ChevronIcon />} name="tower" qualifier="127.0.0.1" />
        <HeaderTitle name={name} onRename={setName} renameLabel="Rename this machine" />
      </div>
    </Example>
  );
}
