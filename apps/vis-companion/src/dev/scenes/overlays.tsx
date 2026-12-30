import { useEffect, useState } from 'react';
import { DateTimeField } from '@/components/Calendar/Calendar';
import { PasteEditor } from '@/components/PasteEditor/PasteEditor';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { FloatingWindow } from '@/components/FloatingWindow/FloatingWindow';
import { Select } from '@/components/Select/Select';
import { Sheet } from '@/components/Sheet/Sheet';
import { createComposerPaste } from '@/lib/paste';

const items = Array.from({ length: 18 }, (_, i) => ({ id: String(i), label: 'Project ' + (i + 1) }));
const choices = items.map(({ id, label }) => ({ value: id, label }));
const surfaces = ['full', 'fit', 'split', 'wide', 'screen', 'bottom', 'right', 'left', 'window', 'paste'] as const;
const noop = () => {};

/** Exercise the shared controls in a resizable session pane. */
export function OverlaysScene({ ready }: { ready: () => void }) {
  const [active, setActive] = useState<typeof surfaces[number]>();
  const [at, setAt] = useState<MenuPosition | null>(null);
  const close = () => setActive(undefined);
  useEffect(ready, [ready]);
  const rows = items.map(({ id, label }) => <Button key={id}>{label}</Button>);
  const content = <DialogContent title="Projects" manageFocus onClose={close} footer="18 projects">{rows}</DialogContent>;
  return (
    <main data-session-surface className="relative flex h-dvh flex-col *:shrink-0 gap-(--layout-md) overflow-auto p-(--layout-md)">
      <Select aria-label="Project" options={choices} value="14" onValueChange={noop} />
      <DropdownMenu label="Options" items={[{ id: 'list', label: 'Projects', children: items }, ...items]} onSelect={noop} />
      <DateTimeField aria-label="Date" value="" onValueChange={noop} today="2026-03-10" />
      <div className="flex flex-wrap gap-(--layout-md)">
        {surfaces.map((surface) => <Button key={surface} onClick={() => setActive(surface)}>{surface}</Button>)}
        <Button className="ml-auto" onClick={(event) => setAt(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}>
          Actions
        </Button>
      </div>
      {at && <DropdownMenu open onOpenChange={() => setAt(null)}>
        <DropdownMenuContent at={at} label="Actions">
          {items.map(({ id, label }) => <DropdownMenuItem key={id} title={label} onSelect={close} />)}
        </DropdownMenuContent>
      </DropdownMenu>}
      {active === 'window' ? <FloatingWindow title="Projects" onClose={close}><div className="overflow-auto p-(--layout-md)">{rows}</div></FloatingWindow>
        : active === 'paste' ? <PasteEditor paste={createComposerPaste(1, 'Paste text')} onDismiss={close} onSave={noop} />
        : active === 'bottom' || active === 'left' || active === 'right'
          ? <Sheet side={active} onOpenChange={close}>{content}</Sheet>
          : active && <Dialog variant={active} onOpenChange={close}>{content}</Dialog>}
    </main>
  );
}
