import {
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type CSSProperties,
  type ReactNode,
  type RefObject,
} from 'react';
import { createPortal } from 'react-dom';
import { EDGE_MARGIN } from '../../lib/anchored-menu';
import { useBackLayer } from '../../lib/edge-back';
import { CheckIcon, ChevronIcon } from '../icons';
import { Button } from './button';
import { showOption, useAnchoredLayer } from './use-anchored-layer';

export type DropdownItem = {
  id: string;
  label: string;
  icon?: ReactNode;
  disabled?: boolean;
  checked?: boolean;
  danger?: boolean;
  shortcut?: string;
  children?: readonly DropdownItem[];
  isSeparator?: boolean;
};

type DropdownLevel = { item: DropdownItem; trigger: HTMLButtonElement };

const DROPDOWN_PANEL = 'w-[min(14rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel p-1 font-mono text-ui text-white shadow-float';

function DropdownPanel({ id, label, items, branch, onSubmenu, onChoose, onBack, onDismiss, panelRef, style }: {
  id?: string;
  label: string;
  items: readonly DropdownItem[];
  branch?: string;
  onSubmenu: (item: DropdownItem, trigger: HTMLButtonElement) => void;
  onChoose: (id: string) => void;
  onBack?: () => void;
  onDismiss: () => void;
  panelRef: RefObject<HTMLDivElement | null>;
  style?: CSSProperties;
}) {
  return (
    <div
      ref={panelRef}
      id={id}
      role="menu"
      tabIndex={-1}
      aria-label={label}
      className={`${style ? 'fixed' : 'absolute'} ${DROPDOWN_PANEL}`}
      style={style}
      onKeyDown={(event) => {
        if (event.key === 'Escape' || event.key === 'Tab' || (event.key === 'ArrowLeft' && onBack)) {
          event.preventDefault();
          event.stopPropagation();
          if (event.key !== 'Tab' && onBack) onBack();
          else onDismiss();
          return;
        }
        const step = event.key === 'ArrowDown' ? 1 : event.key === 'ArrowUp' ? -1 : 0;
        const rows = [...event.currentTarget.querySelectorAll<HTMLButtonElement>('button:not(:disabled)')];
        if (rows.length === 0) return;
        const at = rows.indexOf(document.activeElement as HTMLButtonElement);
        const next = step ? (at < 0 ? step > 0 ? 0 : rows.length - 1 : (at + step + rows.length) % rows.length) : event.key === 'Home' ? 0 : event.key === 'End' ? rows.length - 1 : -1;
        if (next < 0) return;
        event.preventDefault();
        event.stopPropagation();
        showOption(event.currentTarget, rows[next]);
      }}
    >
      {onBack && (
        <button type="button" role="menuitem" tabIndex={-1} className="flex min-h-10 w-full items-center gap-2 rounded-none px-2 text-left text-dialog-hint outline-none hover:bg-hover focus-visible:bg-hover mouse:min-h-7" onClick={onBack}>
          <ChevronIcon className="size-3 rotate-180" /> Back
        </button>
      )}
      {items.map((item) => item.isSeparator ? (
        <hr key={item.id} className="my-1 border-0 border-t border-edge-strong" />
      ) : (
        <button
          key={item.id}
          type="button"
          role={item.checked === undefined ? 'menuitem' : 'menuitemradio'}
          tabIndex={-1}
          data-node-id={item.id}
          disabled={item.disabled}
          aria-checked={item.checked}
          aria-haspopup={item.children ? 'menu' : undefined}
          aria-expanded={item.children ? branch === item.id : undefined}
          aria-keyshortcuts={item.shortcut}
          className={`flex min-h-10 w-full items-center gap-2 rounded-none px-2 py-1.5 text-left outline-none enabled:hover:bg-hover focus-visible:bg-hover disabled:opacity-50 mouse:min-h-7 ${item.danger ? 'text-err-ink' : 'text-white'}`}
          onClick={(event) => item.children ? onSubmenu(item, event.currentTarget) : onChoose(item.id)}
          onKeyDown={(event) => {
            if (event.key !== 'ArrowRight' || !item.children) return;
            event.preventDefault();
            event.stopPropagation();
            onSubmenu(item, event.currentTarget);
          }}
        >
          {item.checked !== undefined && <span aria-hidden="true" className="size-3 shrink-0">{item.checked && <CheckIcon className="size-3" />}</span>}
          {item.icon}
          <span className="min-w-0 flex-1 break-words">{item.label}</span>
          {item.children && <ChevronIcon className="size-3 shrink-0" />}
        </button>
      ))}
    </div>
  );
}

function DropdownSub({ level, ...props }: Omit<Parameters<typeof DropdownPanel>[0], 'panelRef' | 'style' | 'label' | 'items'> & {
  level: DropdownLevel;
}) {
  const panel = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const node = panel.current;
    if (!node) return;
    const place = () => {
      const box = level.trigger.getBoundingClientRect();
      const { innerWidth, innerHeight } = window;
      const margin = EDGE_MARGIN;
      const width = node.offsetWidth;
      const roomRight = innerWidth - margin - box.right;
      const roomLeft = box.left - margin;
      const beside = roomRight >= width + 4 || roomLeft >= width + 4;
      const left = beside ? roomRight >= width + 4 ? box.right + 4 : box.left - width - 4 : box.left;
      node.style.left = `${Math.max(margin, Math.min(left, innerWidth - width - margin))}px`;
      node.style.maxHeight = `${Math.max(0, innerHeight - 2 * margin)}px`;
      node.style.top = `${Math.max(margin, Math.min(box.top, innerHeight - node.offsetHeight - margin))}px`;
    };
    place();
    (node.querySelector<HTMLButtonElement>('[data-node-id]:not(:disabled)') ?? node).focus({ preventScroll: true });
    window.addEventListener('resize', place);
    return () => window.removeEventListener('resize', place);
  }, [level.trigger]);
  return <DropdownPanel {...props} label={level.item.label} items={level.item.children ?? []} panelRef={panel} style={{}} />;
}

/** A shared command menu with nested levels and keyboard focus. */
export function DropdownMenu({ label, icon, items, disabled, onChoose, nodeId }: {
  label: string;
  icon?: ReactNode;
  items: readonly DropdownItem[];
  disabled?: boolean;
  onChoose: (id: string) => void;
  nodeId?: string;
}) {
  const menuId = useId();
  const [open, setOpen] = useState(false);
  const [levels, setLevels] = useState<DropdownLevel[]>([]);
  const trigger = useRef<HTMLButtonElement>(null);
  const layer = useRef<HTMLDivElement>(null);
  const panel = useRef<HTMLDivElement>(null);
  const restoreFocus = useRef(false);
  const isOpen = open && !disabled;
  const dismiss = (restore = true) => {
    restoreFocus.current = restore;
    setOpen(false);
    setLevels([]);
  };
  const goBack = (index: number, anchor: HTMLButtonElement) => {
    setLevels((held) => held.slice(0, index));
    anchor.focus({ preventScroll: true });
  };
  useBackLayer(isOpen ? () => {
    const last = levels.at(-1);
    if (last) goBack(levels.length - 1, last.trigger);
    else dismiss();
  } : null);
  useAnchoredLayer({
    isOpen,
    layerRef: layer,
    panelRef: panel,
    triggerRef: trigger,
    maxHeight: 320,
    isTriggerWide: false,
    onOpen: (menu) => (menu.querySelector<HTMLButtonElement>('button:not(:disabled)') ?? menu).focus({ preventScroll: true }),
    onOutsidePress: () => dismiss(false),
    onClose: (button) => { if (restoreFocus.current) button.focus({ preventScroll: true }); },
  });
  const openSubmenu = (at: number, item: DropdownItem, anchor: HTMLButtonElement) => {
    setLevels((held) => [...held.slice(0, at), { item, trigger: anchor }]);
  };
  const choose = (id: string) => {
    dismiss();
    onChoose(id);
  };
  const activeLevels: DropdownLevel[] = [];
  let children = items;
  for (const level of levels) {
    const item = children.find((candidate) => candidate.id === level.item.id);
    if (!item?.children) break;
    activeLevels.push({ item, trigger: level.trigger });
    children = item.children;
  }
  return (
    <>
      <Button
        ref={trigger}
        data-node-id={nodeId}
        variant="secondary"
        pressEffect="none"
        className="inline-flex min-w-0 max-w-full items-center gap-2 align-middle"
        aria-haspopup="menu"
        aria-controls={isOpen ? menuId : undefined}
        aria-expanded={isOpen}
        aria-label={icon ? label : undefined}
        title={icon ? label : undefined}
        disabled={disabled}
        onClick={() => isOpen ? dismiss() : setOpen(true)}
        onKeyDown={(event) => {
          if (event.key !== 'ArrowDown' && event.key !== 'ArrowUp') return;
          event.preventDefault();
          event.stopPropagation();
          setOpen(true);
        }}
      >
        {icon ?? <><span className="truncate">{label}</span><ChevronIcon open className="size-3 shrink-0 opacity-70" /></>}
      </Button>
      {isOpen && createPortal(
        <div
          ref={layer}
          role="presentation"
          className="fixed inset-0 z-[60]"
          onClick={(event) => { if (event.target === event.currentTarget) dismiss(); }}
        >
          <DropdownPanel id={menuId} panelRef={panel} label={label} items={items} branch={activeLevels[0]?.item.id} onChoose={choose} onDismiss={dismiss} onSubmenu={(item, anchor) => openSubmenu(0, item, anchor)} />
          {activeLevels.map((level, i) => (
            <DropdownSub key={level.item.id} level={level} branch={activeLevels[i + 1]?.item.id} onChoose={choose} onDismiss={dismiss} onBack={() => goBack(i, level.trigger)} onSubmenu={(item, anchor) => openSubmenu(i + 1, item, anchor)} />
          ))}
        </div>, document.body,
      )}
    </>
  );
}
