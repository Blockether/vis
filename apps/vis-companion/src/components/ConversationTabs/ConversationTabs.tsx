import { type ComponentProps, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { sessionBarClass, workspaceTabClass } from '@/lib/ui/session-bar';
import { Tabs } from '@/components/Tabs/Tabs';

export function ConversationTabs({ actions, draggable, ...props }: Pick<ComponentProps<typeof Tabs>,
  'label' | 'choices' | 'selected' | 'onSelect' | 'children' | 'ref'> & {
  actions: ReactNode;
  draggable?: boolean;
}) {
  return <Tabs {...props}
    className="flex min-h-0 flex-1 flex-col space-y-0"
    bar={{ compact: true,
      className: cn(sessionBarClass(), 'sidebar-header @container relative border-b-0 after:pointer-events-none after:absolute after:inset-x-0 after:bottom-0 after:border-b after:border-edge'),
      tabClassName: cn(workspaceTabClass, draggable && 'cursor-grab active:cursor-grabbing'),
      actions: <div className="flex shrink-0 items-center icon-row pl-(--layout-compact) edge-end">{actions}</div>,
    }}
    panelClassName="flex min-h-0 flex-1 flex-col" />;
}
