import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { AppIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { ConversationTabs } from './ConversationTabs';

export const group = 'Sessions';

const tabs = [
  { id: 'people', label: 'People', icon: <AppIcon name="users" /> },
  { id: 'sessions', label: 'Sessions', icon: <AppIcon name="chat" /> },
];

export default function ConversationTabsExample() {
  const [selected, setSelected] = useState(tabs[0].id);
  return (
    <Example component="ConversationTabs" summary="The tabs of a side panel, with its actions at the end.">
      <div className="flex h-56 w-full max-w-md flex-col overflow-hidden border border-edge bg-ink">
        <ConversationTabs label="Example tabs" choices={tabs} selected={selected} onSelect={setSelected}
          actions={<Button variant="close" aria-label="Back to the first tab" onClick={() => setSelected(tabs[0].id)} />}>
          <p className="p-(--layout-md) type-ui text-dialog-hint">{tabs.find((tab) => tab.id === selected)?.label}</p>
        </ConversationTabs>
      </div>
    </Example>
  );
}
