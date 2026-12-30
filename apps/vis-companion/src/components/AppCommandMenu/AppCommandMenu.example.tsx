import { useState } from 'react';
import { Example } from '@/design/Example';
import type { LiveNodeOf } from '@/lib/live-view';
import { AppCommandMenu } from './AppCommandMenu';

export const group = 'Files and media';

const commands: LiveNodeOf<'menu'> = {
  id: 'more', type: 'menu', label: 'Review actions',
  children: [
    { id: 'refresh', type: 'button', label: 'Read again', icon: 'refresh', action: 'activate', variant: 'secondary', clicks: 0, is_disabled: false },
    { id: 'line', type: 'divider' },
    { id: 'drop', type: 'button', label: 'Discard', icon: 'trash', action: 'activate', variant: 'destructive', clicks: 0, is_disabled: false },
  ],
};

export default function AppCommandMenuExample() {
  const [last, setLast] = useState('None');
  return (
    <Example component="AppCommandMenu" summary="The commands of an app node, in one menu.">
      <AppCommandMenu node={commands} isSettled={false} onActivate={setLast} />
      <span role="status" className="type-ui text-dialog-hint">Last: {last}</span>
    </Example>
  );
}
