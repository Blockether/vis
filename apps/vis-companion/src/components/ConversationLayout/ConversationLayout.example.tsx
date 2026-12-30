import { useState } from 'react';
import { ConversationSidebar } from '@/components/ConversationSidebar/ConversationSidebar';
import { Example } from '@/design/Example';
import { ConversationHeader, ConversationLayout, ConversationSidebarToggle } from './ConversationLayout';

export const group = 'Sessions';

const messages = [
  'The header keeps its height when the title is long.',
  'I moved the actions to the end of the row.',
  'Check the phone before you push.',
];

export default function ConversationLayoutExample() {
  const [isOpen, setOpen] = useState(false);
  return (
    <Example component="ConversationLayout" summary="The frame of one conversation: header, messages, composer and side panel.">
      <div className="h-80 w-full overflow-hidden border border-edge">
        <ConversationLayout label="Example conversation"
          header={
            <ConversationHeader
              title={<h4 className="min-w-0 flex-1 truncate type-navigation-title">Fix the sticky header on narrow screens</h4>}
              actions={<ConversationSidebarToggle isOpen={isOpen} onToggle={() => setOpen(!isOpen)} />} />
          }
          transcript={
            <ul className="min-h-0 flex-1 space-y-(--layout-md) overflow-y-auto p-(--layout-lg) type-ui">
              {messages.map((text) => <li key={text}>{text}</li>)}
            </ul>
          }
          composer={<p className="shrink-0 border-t border-edge bg-input p-(--layout-md) type-ui text-dialog-hint">Write a message</p>}
          panel={isOpen && (
            <div className="relative w-2/5 shrink-0 border-l border-edge-strong">
              <ConversationSidebar label="Example side panel">
                <p className="p-(--layout-md) type-ui text-dialog-hint">The panel stands beside the conversation.</p>
              </ConversationSidebar>
            </div>
          )} />
      </div>
    </Example>
  );
}
