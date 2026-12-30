import { useState, type ReactNode } from 'react';
import { type LiveInputNode, type LiveNode, type LiveNodeOf } from '@/lib/live-view';
import { COMMAND_ICONS } from '@/lib/ui/command-icons';
import { ariaShortcut } from '@/lib/app-shortcuts';
import { DropdownMenu, type DropdownMenuEntry } from '@/components/DropdownMenu/DropdownMenu';
import type { ViewShortcut } from '@/lib/wire.generated';

/** What the toolbar of a diff needs from its view: the click and the key of each button. */
export interface DiffCommandActions {
  onActivate?: (id: string) => Promise<void> | void;
  keys?: ReadonlyMap<string, ViewShortcut>;
  isSettled: boolean;
  renderToggle?: (node: LiveInputNode) => ReactNode;
}

function menuItems(nodes: readonly LiveNode[], keys?: ReadonlyMap<string, ViewShortcut>): DropdownMenuEntry[] {
  return nodes.flatMap<DropdownMenuEntry>((node) => {
    if (node.type === 'divider') return [{ id: node.id, label: '', hint: node.hint, isSeparator: true }];
    if (node.type !== 'menu' && node.type !== 'button') return [];
    const Icon = node.icon && COMMAND_ICONS[node.icon];
    const item = { id: node.id, label: node.label, hint: node.hint, icon: Icon && <Icon className="size-(--icon-row) shrink-0" /> };
    if (node.type === 'menu') return [{ ...item, children: menuItems(node.children, keys) }];
    const shortcut = keys?.get(node.id);
    return [{ ...item, disabled: node.is_disabled, checked: node.is_selected, variant: node.variant === 'destructive' ? 'destructive' : undefined, shortcut: shortcut && ariaShortcut(shortcut.key) }];
  });
}

export function AppCommandMenu({ node, isSettled, onActivate, keys }: DiffCommandActions & { node: LiveNodeOf<'menu'> }) {
  const [pending, setPending] = useState(false);
  const Icon = node.icon && COMMAND_ICONS[node.icon];
  return (
    <DropdownMenu
      nodeId={node.id}
      hint={node.hint}
      label={node.label}
      icon={Icon && <Icon className="size-(--icon-action)" />}
      items={menuItems(node.children, keys)}
      disabled={isSettled || pending || !onActivate}
      onSelect={async (id) => {
        if (!onActivate || pending) return;
        setPending(true);
        await (async () => {
          await onActivate(id);
        })().finally(() => {
          setPending(false);
        });
      }}
    />
  );
}
