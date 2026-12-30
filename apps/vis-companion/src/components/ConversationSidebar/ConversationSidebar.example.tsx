import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { ConversationSidebar } from './ConversationSidebar';

export const group = 'Sessions';

const rows = ['Fix the sticky header', 'Release notes', 'Build folder'];

export default function ConversationSidebarExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="ConversationSidebar" summary="The side panel of a conversation. Escape closes it.">
      <div className="h-56 w-full max-w-md overflow-hidden border border-edge bg-ink">
        {isOpen
          ? <ConversationSidebar label="Example sidebar" onEscape={() => setOpen(false)}><ul className="min-h-0 flex-1 overflow-y-auto">{rows.map((row) => <li key={row} className="border-b border-edge px-(--layout-md) py-(--layout-sm) type-ui">{row}</li>)}</ul></ConversationSidebar>
          : <Button className="m-(--layout-lg)" onClick={() => setOpen(true)}>Open panel</Button>}
      </div>
    </Example>
  );
}
