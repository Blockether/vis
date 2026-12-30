import { useState, type MouseEvent } from 'react';
import { CopyIcon, FolderIcon, LogIcon, SidebarTabIcon, MoreIcon, PencilIcon, RefreshIcon, TrashIcon } from '@/components/Icons/Icons';
import { Alert } from '@/components/Alert/Alert';
import { Avatar } from '@/components/Avatar/Avatar';
import { Button } from '@/components/Button/Button';
import { CollapsibleContent, CollapsibleTrigger } from '@/components/Collapsible/Collapsible';
import { Dialog, DialogContent, DialogDescription, DialogPaneHeader } from '@/components/Dialog/Dialog';
import {
  DropdownMenu, DropdownMenuContent, DropdownMenuItem, DropdownMenuLabel, DropdownMenuNote, DropdownMenuSeparator,
  type DropdownMenuEntry,
} from '@/components/DropdownMenu/DropdownMenu';
import { FloatingWindow } from '@/components/FloatingWindow/FloatingWindow';
import { IconText } from '@/components/IconText/IconText';
import { Item, ItemChoice, ItemChoiceCell, ItemConfirm, ItemGroup, ItemOption } from '@/components/Item/Item';
import { Kbd } from '@/components/Kbd/Kbd';
import { MENU_WIDTH, PANEL_SIZES } from '@/lib/ui/menu-sizes';
import { PhaseMeta } from '@/components/PhaseMeta/PhaseMeta';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { Sheet, type SheetSide } from '@/components/Sheet/Sheet';
import { Skeleton } from '@/components/Skeleton/Skeleton';
import { Spinner } from '@/components/Spinner/Spinner';
import { Tabs } from '@/components/Tabs/Tabs';
import { Text } from '@/components/Text/Text';
import { TimeLabel } from '@/components/TimeLabel/TimeLabel';
import { Toast } from '@/components/Toast/Toast';
import { Tooltip } from '@/components/Tooltip/Tooltip';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { Example, Row } from './Example';

const levels = ['default', 'success', 'warning', 'destructive'] as const;
const folds = ['step', 'thinking', 'muted', 'caption', 'branch', 'chronology', 'execution'] as const;
const dialogs = ['full', 'fit', 'wide', 'split', 'screen'] as const;
const sides: readonly SheetSide[] = ['left', 'right', 'bottom'];
const panels = ['menu', 'browse', 'rows'] as const;
const texts = ['page', 'band', 'group', 'heading', 'section', 'label', 'option', 'description', 'meta', 'setting-value', 'band-label', 'tally'] as const;
const inks = ['default', 'inherit', 'hint', 'error'] as const;
const projects = ['Companion', 'Gateway', 'Contract'] as const;
const views = [{ id: 'files', label: 'Files' }, { id: 'review', label: 'Review' }, { id: 'log', label: 'Log' }] as const;
const iconViews = views.map((view) => ({ ...view, icon: view.id === 'log' ? <LogIcon /> : <SidebarTabIcon tab={view.id} /> }));
const hint = 'type-ui text-dialog-hint';
const column = 'flex w-full min-w-0 flex-col gap-(--layout-sm)';

function AlertExample() {
  const [isShown, setShown] = useState(true);
  return (
    <Example id="alert" title="Alert" summary="A message that stays in the page." files={['Alert']}>
      <div className={column}>
        {(['info', ...levels] as const).map((variant) => <Alert key={variant} variant={variant}>This is the {variant} alert.</Alert>)}
        {isShown ? (
          <>
            <Alert dismiss={{ label: 'Dismiss message', onClick: () => setShown(false) }}>You can dismiss this message.</Alert>
            <Alert variant="warning" title="Gateway offline" dismiss={{ label: 'Dismiss warning', onClick: () => setShown(false) }}>
              Changes wait until it returns.
            </Alert>
          </>
        ) : <Button className="self-start" onClick={() => setShown(true)}>Show dismissed</Button>}
      </div>
    </Example>
  );
}

function ToastExample() {
  const [dismissed, setDismissed] = useState<readonly string[]>([]);
  const isShown = !dismissed.includes('paged');
  const dismiss = (id: string) => setDismissed([...dismissed, id]);
  const [isCounting, setCounting] = useState(false);
  const [index, setIndex] = useState(0);
  const turn = (step: number) => setIndex((index + step + levels.length) % levels.length);
  return (
    <Example id="toast" title="Toast" summary="A short notice with pages and a time limit." files={['Toast']}>
      <div className="grid w-full gap-(--layout-md) sm:grid-cols-2">
        {levels.filter((variant) => !dismissed.includes(variant)).map((variant) => (
          <Toast key={variant} variant={variant} title={variant} source="Vis" onDismiss={() => dismiss(variant)}>Notice level: {variant}.</Toast>
        ))}
        {isShown && (
          <Toast variant={levels[index]} onDismiss={() => dismiss('paged')}
            page={{ index, total: levels.length, onPrevious: () => turn(-1), onNext: () => turn(1) }}
            countdown={isCounting ? { durationMs: 8000, remainingMs: 8000 } : undefined}>
            Turn the pages or dismiss this notice.
          </Toast>
        )}
      </div>
      <Button onClick={() => setCounting(!isCounting)} disabled={!isShown}>{isCounting ? 'Hide countdown' : 'Run countdown'}</Button>
      <Button onClick={() => setDismissed([])} disabled={!dismissed.length}>Show dismissed</Button>
    </Example>
  );
}

function CollapsibleExample() {
  const [open, setOpen] = useState<string>();
  return (
    <Example id="collapsible" title="Collapsible" summary="A label that opens the content below it." files={['Collapsible']}>
      <div className="isolate grid w-full gap-x-(--layout-lg) sm:grid-cols-2">
        {folds.map((variant) => (
          <div key={variant} className="min-w-0">
            <CollapsibleTrigger variant={variant} open={open === variant} onOpenChange={(next) => setOpen(next ? variant : undefined)}
              tally={variant === 'execution' ? <span className="type-control-caption text-dialog-hint">3 steps</span> : undefined}>
              {variant}
            </CollapsibleTrigger>
            <CollapsibleContent open={open === variant} className={`py-(--layout-sm) ${hint}`}>Details of this row.</CollapsibleContent>
          </div>
        ))}
        <CollapsibleTrigger open={false} disabled>disabled</CollapsibleTrigger>
      </div>
    </Example>
  );
}

function ItemExample() {
  const [selected, setSelected] = useState<string>(projects[0]);
  const [isAsking, setAsking] = useState(false);
  return (
    <Example id="item" title="Item" summary="Rows, choices, options and a confirmation in place." files={['Item']}>
      <div className="grid w-full items-start gap-(--layout-lg) sm:grid-cols-2">
        <ItemGroup>
          {projects.map((name) => (
            <Item key={name} variant="outline" selected={selected === name} aria-pressed={selected === name} onClick={() => setSelected(name)}>
              <Text variant="option" ink="inherit">{name}</Text>
            </Item>
          ))}
        </ItemGroup>
        <ItemGroup role="radiogroup" aria-label="Project">
          {projects.map((name) => (
            <ItemChoice key={name} role="radio" aria-checked={selected === name} checked={selected === name}
              mark={selected === name ? '●' : '○'} onClick={() => setSelected(name)}>{name}</ItemChoice>
          ))}
        </ItemGroup>
        <div role="listbox" aria-label="Suggestions">
          {projects.map((name) => (
            <ItemOption key={name} selected={selected === name} className="items-center type-ui" onClick={() => setSelected(name)}>{name}</ItemOption>
          ))}
        </div>
        <div className="grid gap-(--layout-pixel) border border-edge-strong bg-edge-strong">
          {projects.map((name) => (
            <ItemChoiceCell key={name} title={name} sub="main" isLeaf selected={selected === name} onClick={() => setSelected(name)} />
          ))}
        </div>
        <div className="border border-edge-strong">
          {isAsking
            ? <ItemConfirm question="Remove project?" cost="The files stay on disk." confirmLabel="Yes, remove"
              onKeep={() => setAsking(false)} onConfirm={() => setAsking(false)} />
            : <Item onClick={() => setAsking(true)}><TrashIcon className="size-(--icon-row)" /><Text variant="option" ink="inherit">Remove project</Text></Item>}
        </div>
        <Item size="sm" disabled><Text variant="option" ink="inherit">Small, disabled</Text></Item>
      </div>
    </Example>
  );
}

function TabVariant({ variant }: { variant: 'default' | 'bar' | 'digest' }) {
  const [selected, setSelected] = useState('files');
  const label = views.find(view => view.id === selected)?.label;
  const bar = variant === 'bar' ? { className: 'flex items-stretch border-b border-edge bg-panel-2', tabClassName: 'picker-height' } : undefined;
  return (
    <Row label={variant}>
      <div className="w-full min-w-0 overflow-hidden">
        <Tabs label={variant + ' tabs'} choices={bar ? iconViews : views} selected={selected} onSelect={setSelected}
          bar={bar} digest={variant === 'digest'}>
          <p className={`py-(--layout-sm) ${hint}`}>{label} panel</p>
        </Tabs>
      </div>
    </Row>
  );
}

function TabsExample() {
  return (
    <Example id="tabs" title="Tabs" summary="Views that share one panel. Arrow keys move between them." files={['Tabs']}>
      <TabVariant variant="default" />
      <TabVariant variant="bar" />
      <TabVariant variant="digest" />
    </Example>
  );
}

function DropdownMenuExample() {
  const [last, setLast] = useState('None');
  const [isWrapped, setWrapped] = useState(true);
  const [at, setAt] = useState<MenuPosition | null>(null);
  const close = () => setAt(null);
  const items: readonly DropdownMenuEntry[] = [
    { id: 'rename', label: 'Rename', icon: <PencilIcon className="size-(--icon-row)" /> },
    { id: 'wrap', label: 'Wrap lines', checked: isWrapped, indicator: 'checkbox' },
    { id: 'move', label: 'Move to', children: projects.map((label) => ({ id: label, label })) },
    { id: 'archive', label: 'Archive', disabled: true },
    { id: 'line', label: '', isSeparator: true },
    { id: 'delete', label: 'Delete', variant: 'destructive', icon: <TrashIcon className="size-(--icon-row)" /> },
  ];
  const select = (id: string) => {
    setLast(id);
    if (id === 'wrap') setWrapped(!isWrapped);
  };
  return (
    <Example id="dropdown-menu" title="Dropdown menu" summary="Commands with levels, checks and hints." files={['DropdownMenu']}>
      <DropdownMenu label="Actions" items={items} onSelect={select} />
      <DropdownMenu label="Spacious" items={items} onSelect={select} spacious />
      <DropdownMenu label="More actions" icon={<MoreIcon className="size-(--icon-action)" />} items={items} onSelect={select} />
      <DropdownMenu label="Disabled" items={items} onSelect={select} disabled />
      <Button onClick={(event) => setAt(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}>Detailed menu</Button>
      <span className={hint} role="status">Last: {last}</span>
      <DropdownMenu open={!!at} onOpenChange={close}>
        {at && (
          <DropdownMenuContent at={at} label="Project">
            <DropdownMenuLabel onClose={close} closeLabel="Close project menu">Project</DropdownMenuLabel>
            <DropdownMenuItem title="Companion" meta="main" hint="Open the project folder" icon={<FolderIcon open={false} />} isNavigation onSelect={close} />
            <DropdownMenuItem title="Gateway" badge="New" isCurrent onSelect={close} />
            <DropdownMenuSeparator />
            <DropdownMenuItem title="Remove" variant="destructive" onSelect={close} />
            <DropdownMenuNote>No more projects</DropdownMenuNote>
          </DropdownMenuContent>
        )}
      </DropdownMenu>
    </Example>
  );
}

function PopoverExample() {
  const [panel, setPanel] = useState<{ size: typeof panels[number]; at: MenuPosition | null }>();
  const close = () => setPanel(undefined);
  const show = (size: typeof panels[number], event: MouseEvent<HTMLButtonElement>) =>
    setPanel({ size, at: menuPosition(event.currentTarget.getBoundingClientRect(), PANEL_SIZES[size].width) });
  return (
    <Example id="popover" title="Popover" summary="A panel beside its control, and a note for a setting." files={['Popover', 'SettingInfo']}>
      {panels.map((size) => <Button key={size} aria-haspopup="dialog" onClick={(event) => show(size, event)}>{size}</Button>)}
      <span className="inline-flex items-center gap-(--layout-xs)">
        <Text variant="label">Setting info</Text>
        <SettingInfo label="Setting info" hint="This note explains one setting." />
      </span>
      <Popover open={!!panel} onOpenChange={close}>
        {panel && (
          <PopoverContent size={panel.size} at={panel.at} label={`${panel.size} popover`} className="p-(--layout-md)">
            <div className="flex flex-col items-start gap-(--layout-md)">
              <Text variant="description">Press Escape or click outside to close.</Text>
              <Button onClick={close}>Done</Button>
            </div>
          </PopoverContent>
        )}
      </Popover>
    </Example>
  );
}

function DialogExample() {
  const [variant, setVariant] = useState<typeof dialogs[number]>();
  const close = () => setVariant(undefined);
  return (
    <Example id="dialog" title="Dialog" summary="A modal task. Its size follows the content." files={['Dialog']}>
      {dialogs.map((name) => <Button key={name} aria-haspopup="dialog" onClick={() => setVariant(name)}>{name}</Button>)}
      <DialogPaneHeader className="w-full border border-edge" title="Pane header" subtitle="Beside the chat"
        actions={<Button variant="ghost" size="icon" aria-label="Copy"><CopyIcon className="size-(--icon-action)" /></Button>} />
      {variant && (
        <Dialog variant={variant} onOpenChange={close}>
          <DialogContent title={`Dialog: ${variant}`} subtitle="Example" manageFocus onClose={close} footer="Escape closes this dialog.">
            <div className="flex flex-col items-start gap-(--layout-md) p-(--layout-gutter)">
              <DialogDescription>The body scrolls. The header and footer stay in view.</DialogDescription>
              <Button onClick={close}>Done</Button>
            </div>
          </DialogContent>
        </Dialog>
      )}
    </Example>
  );
}

function SheetExample() {
  const [side, setSide] = useState<SheetSide>();
  const close = () => setSide(undefined);
  return (
    <Example id="sheet" title="Sheet" summary="A dialog that joins one edge of the window." files={['Sheet']}>
      {sides.map((name) => <Button key={name} aria-haspopup="dialog" onClick={() => setSide(name)}>{name}</Button>)}
      {side && (
        <Sheet side={side} onOpenChange={close}>
          <DialogContent title={`Sheet: ${side}`} manageFocus onClose={close}>
            <p className={`p-(--layout-gutter) ${hint}`}>Click outside or press Escape to close.</p>
          </DialogContent>
        </Sheet>
      )}
    </Example>
  );
}

function FloatingWindowExample() {
  const [isOpen, setOpen] = useState(false);
  return (
    <Example id="floating-window" title="Floating window" summary="Drag the bar or resize the corner. A phone uses the full pane." files={['FloatingWindow']}>
      <Button aria-haspopup="dialog" onClick={() => setOpen(true)}>Open window</Button>
      {isOpen && (
        <FloatingWindow title="Example window" onClose={() => setOpen(false)}>
          <p className={`p-(--layout-gutter) ${hint}`}>The page behind this window stays visible.</p>
        </FloatingWindow>
      )}
    </Example>
  );
}

export function Surfaces() {
  return (
    <>
      <Example id="text" title="Text" summary="The type roles and inks." files={['Text']}>
        <div className="grid w-full items-baseline gap-(--layout-md) sm:grid-cols-2">
          {texts.map((variant) => <Text key={variant} variant={variant}>{variant}</Text>)}
        </div>
        {inks.map((ink) => <Text key={ink} variant="label" ink={ink}>{ink} ink</Text>)}
        <Text variant="label" size="compact">compact label</Text>
      </Example>
      <Example id="avatar" title="Avatar" summary="Initials in three sizes." files={['Avatar']}>
        {(['small', 'medium', 'large'] as const).map((size) => <Avatar key={size} name="Vis Agent" size={size} />)}
        <Avatar name="Vis" size="large" />
      </Example>
      <Example id="kbd" title="Keyboard key" summary="The visible key of a shortcut." files={['Kbd']}>
        {['ArrowUp', 'Enter', 'Escape', 'q'].map((key) => <Kbd key={key} keyName={key} />)}
        <Kbd keyName="Enter" lit />
        <Kbd keyName="Enter" size="text" className="type-body" />
        <span className={hint}>Pointer only: <Kbd keyName="k" pointerOnly /></span>
      </Example>
      <Example id="time-label" title="Time and metadata" summary="Times, icon labels and the end of a phase line." files={['TimeLabel', 'IconText', 'PhaseMeta']}>
        <TimeLabel>12s</TimeLabel>
        <TimeLabel clock>1m 24s</TimeLabel>
        <TimeLabel clock divided>3m 08s</TimeLabel>
        <TimeLabel clock transcript>Transcript</TimeLabel>
        <IconText className={hint}><FolderIcon open={false} />Companion</IconText>
        <div className="flex w-full items-center gap-(--layout-gap) border-t border-edge pt-(--layout-sm)">
          <Text variant="label">Running</Text>
          <PhaseMeta iteration={4} time="42s" controls={<Button variant="ghost" size="icon" aria-label="Refresh"><RefreshIcon className="size-(--icon-action)" /></Button>} />
        </div>
        <div className="flex w-full items-center gap-(--layout-gap)"><Text variant="label">Waiting</Text><PhaseMeta iteration={2} time="8s" /></div>
      </Example>
      <ItemExample />
      <CollapsibleExample />
      <TabsExample />
      <AlertExample />
      <ToastExample />
      <Example id="save-status" title="Save status" summary="A mark beside a setting. Idle shows nothing and Saved is only read aloud." files={['SaveIndicator']}>
        {(['idle', 'dirty', 'saving', 'saved', 'error'] as const).map((status) => (
          <span key={status} className={`inline-flex items-center ${hint}`}>{status}<SaveIndicator status={status} label={status} /></span>
        ))}
      </Example>
      <Example id="spinner" title="Spinner" summary="Work in progress, with the patterns of the terminal." files={['Spinner']}>
        <Row label="default"><Spinner /><Spinner variant="accent" /></Row>
        {(['braille', 'dots', 'line', 'pulse'] as const).map((pattern) => (
          <Row key={pattern} label={pattern}><Spinner pattern={pattern} /><Spinner pattern={pattern} variant="accent" /></Row>
        ))}
      </Example>
      <Example id="skeleton" title="Skeleton" summary="The place of content that loads." files={['Skeleton']}>
        <Row label="text"><div className="w-full"><Skeleton variant="text" lines={3} /></div></Row>
        <Row label="block"><div className="w-full"><Skeleton variant="block" lines={1} /></div></Row>
      </Example>
      <Example id="tooltip" title="Tooltip" summary="A note on mouse hover or keyboard focus." files={['Tooltip']}>
        <Tooltip content="This note opens on hover."><Text variant="label">Hover this label</Text></Tooltip>
        <Tooltip content="This note also opens on keyboard focus." opensOnFocus><Button>Hover or focus</Button></Tooltip>
      </Example>
      <DropdownMenuExample />
      <PopoverExample />
      <DialogExample />
      <SheetExample />
      <FloatingWindowExample />
    </>
  );
}
