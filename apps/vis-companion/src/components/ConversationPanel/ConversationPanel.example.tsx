import { useState } from 'react';
import { Button, CloseButton } from '@/components/Button/Button';
import { AppIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { ConversationSidebar, ConversationTabs, ResizablePanel } from './ConversationPanel';

export const group = 'Sessions';

const tabs = [
  { id: 'people', label: 'People', icon: <AppIcon name="users" />, rows: ['You', 'Reviewer', 'Designer'] },
  { id: 'sessions', label: 'Sessions', icon: <AppIcon name="chat" />, rows: ['Fix the sticky header', 'Release notes'] },
];

export default function ConversationPanelExample() {
  const [isOpen, setOpen] = useState(true);
  const [selected, setSelected] = useState(tabs[0].id);
  const rows = tabs.find((tab) => tab.id === selected)?.rows ?? [];
  const close = () => setOpen(false);
  return (
    <Example component="ConversationPanel" summary="The side panel of a conversation. Drag its left edge to change the width.">
      <div className="relative h-72 w-full overflow-hidden border border-edge bg-ink">
        <div className="flex flex-col items-start gap-(--layout-md) p-(--layout-lg)">
          <p className="type-ui text-dialog-hint">The conversation stays under the panel.</p>
          <Button onClick={() => setOpen(true)}>Open panel</Button>
        </div>
        {isOpen && (
          <ResizablePanel panelKey="design-example" resizeLabel="Resize example panel">
            <ConversationSidebar label="Example sidebar" onEscape={close}>
              <ConversationTabs label="Example sidebar" choices={tabs} selected={selected} onSelect={setSelected}
                actions={<CloseButton aria-label="Close panel" onClick={close} />}>
                <ul className="min-h-0 flex-1 overflow-y-auto">
                  {rows.map((row) => <li key={row} className="border-b border-edge px-(--layout-md) py-(--layout-sm) type-ui">{row}</li>)}
                </ul>
              </ConversationTabs>
            </ConversationSidebar>
          </ResizablePanel>
        )}
      </div>
    </Example>
  );
}
