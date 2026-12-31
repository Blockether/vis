import { Input } from '@/components/Input/Input';
import { useContext, useRef, useState } from 'react';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import type { Selection } from '@/lib/browser-annotations';
import { CloseIcon, MessageIcon, PaletteIcon, SelectIcon, TrashIcon, UndoIcon, ViewOptionsIcon, VisibilityIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { ColorPicker } from '@/components/ColorPicker/ColorPicker';
import { DraftSubmit } from '@/components/DraftActions/DraftActions';
import { Switch } from '@/components/Switch/Switch';
import { isSubmitEnter } from '@/lib/keyboard';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { iconSize } from '@/lib/ui/classes';
import { hasHardwarePointer } from '@/lib/pointer';
import { clean, describe } from './feedback';
import { fields, hex, isColor, label, pixels, review, type Changes, type StyleKey } from './annotation-styles';

export type BrowserComment = Selection & { id: string; url: string; comment: string; changes?: Changes; extra?: Selection[] };

function BrowserQuote({ add }: { add: (text: string, label: string) => void }) {
  const [value, setValue] = useState('');
  const text = clean(value).trim();
  const limit = 8000;
  return (
    <>
      <Input multiline autoGrow aria-label="Selected text" placeholder="Drop or paste selected text here…"
        value={value} onChange={event => setValue(event.target.value)}
        onDragOver={event => event.preventDefault()}
        onDrop={event => {
          event.preventDefault();
          event.stopPropagation();
          const dropped = clean(event.dataTransfer.getData('text/plain')).trim();
          if (dropped) setValue(dropped);
        }} />
      {text.length > limit && <span role="alert">Shorten the quote to {limit} characters.</span>}
      <Button size="sm" className="self-end" disabled={!text || text.length > limit}
        onClick={() => add('Browser quote\n' + JSON.stringify(text), text.replace(/\s+/g, ' ').slice(0, 80))}>
        Add selection to chat
      </Button>
    </>
  );
}

type Props = {
  notes: BrowserComment[];
  edit: BrowserComment | null;
  onEdit: (note: BrowserComment | null) => void;
  onChange: (notes: BrowserComment[]) => void;
  onClose: () => void;
  compact?: boolean;
  floating?: boolean;
  onResume?: () => void;
  onPreview?: (changes: Changes) => void;
  onReview?: () => void;
  markersHidden?: boolean;
  onToggleMarkers?: () => void;
};

function Inspector({ styles, edits, change, invalid }: {
  styles: NonNullable<Selection['styles']>;
  edits: Changes;
  change: (edits: Changes) => void;
  invalid: Set<StyleKey>;
}) {
  const [ratio, lock] = useState<number>();
  const [palette, showPalette] = useState<StyleKey>();
  const value = (key: StyleKey) => edits[key] ?? styles[key];
  const width = pixels(value('width'));
  const height = pixels(value('height'));
  function update(key: StyleKey, raw: string) {
    const next = { ...edits, [key]: raw };
    if (ratio && (key === 'width' || key === 'height')) {
      const amount = Number(raw.replace(/px$/, ''));
      if (raw && Number.isFinite(amount)) {
        const linked = key === 'width' ? amount / ratio : amount * ratio;
        next[key === 'width' ? 'height' : 'width'] = Number(linked.toFixed(2)) + 'px';
      }
    }
    change(next);
  }
  function field(key: StyleKey) {
    const color = isColor(key);
    const raw = value(key);
    const swatch = color && hex(raw);
    const length = !color && key !== 'fontWeight';
    const dimension = length && /^\d*\.?\d+px$/.test(raw);
    return (
      <div key={key} className={color ? 'col-span-2 min-w-0' : 'min-w-0'}>
        <div className="type-control-caption text-dialog-hint">
          {label(key)}
          <Input aria-label={label(key)} value={dimension ? raw.slice(0, -2) : raw} htmlSize={1}
            maxLength={96} spellCheck={false} aria-invalid={invalid.has(key) || undefined}
            inputClassName="border border-field-edge focus:border-accent-edge aria-invalid:border-err-edge"
            onChange={event => update(key, event.target.value)}
            action={swatch ? <Button size="icon" variant="ghost" className="mr-(--layout-wide)" aria-label={'Choose ' + label(key).toLowerCase()}
              aria-expanded={palette === key} onClick={() => showPalette(palette === key ? undefined : key)}>
              <PaletteIcon />
            </Button> : length && (dimension || !raw || /^\d*\.?\d+$/.test(raw))
              ? <span className="mr-(--layout-field-inset) type-control-caption text-dialog-hint">px</span> : undefined} />
        </div>
        {swatch && palette === key && <ColorPicker color={swatch} label={label(key)} onColor={color => update(key, color)} />}
      </div>
    );
  }
  return (
    <div className="grid min-h-0 grid-cols-2 gap-(--layout-md) overflow-auto overscroll-contain py-(--layout-sm)">
      {field('width')}{field('height')}
      <div className="col-span-2 flex min-h-(--layout-touch-target) items-center justify-between">
        Lock aspect ratio
        <Switch label="Lock aspect ratio" checked={!!ratio} disabled={!ratio && (!width || !height)}
          onCheckedChange={enabled => lock(enabled ? width / height : undefined)} />
      </div>
      {fields.filter(key => key !== 'width' && key !== 'height' && !isColor(key)).map(field)}
      {fields.filter(isColor).map(field)}
    </div>
  );
}

function Editor({ note, save, cancel, onPreview, remove, onEdit }: {
  onEdit: Props['onEdit'];
  onPreview?: Props['onPreview'];
  remove?: () => void;
  note: BrowserComment;
  save: (note: BrowserComment) => void;
  cancel: () => void;
}) {
  const field = useRef<HTMLTextAreaElement>(null);
  const [busy, setBusy] = useState(false);
  const [text, setText] = useState(note.comment);
  const [expanded, expand] = useState(false);
  const [edits, setEdits] = useState<Changes>(note.changes ?? {});
  const { changes, invalid } = note.styles ? review(note.styles, edits) : { changes: {}, invalid: new Set<StyleKey>() };
  function change(next: Changes) {
    setEdits(next);
    if (note.styles) onPreview?.(review(note.styles, next).changes);
  }
  const members = [note, ...(note.extra ?? [])];
  function unselect(index: number) {
    const [primary, ...extra] = members.filter((_, position) => position !== index);
    if (!primary) return cancel();
    if (index === 0) {
      change({});
      expand(false);
      onEdit({ id: note.id, url: note.url, comment: note.comment, styles: undefined, ...primary, extra });
    } else onEdit({ ...note, extra });
  }
  const count = Object.keys(changes).length;
  const disabled = busy || invalid.size > 0 || text.length > 2000 || (!text.trim() && !count);
  function commit() {
    if (!disabled) save({ ...note, comment: text.trim(), changes: count ? changes : undefined });
  }
  return (
    <div className="flex min-h-0 flex-col gap-(--layout-xs)" onKeyDown={event => {
      if (event.key === 'Escape') {
        event.preventDefault();
        event.stopPropagation();
        cancel();
      } else if (isSubmitEnter(event.nativeEvent) && (event.target === field.current || event.metaKey || event.ctrlKey)) {
        event.preventDefault();
        commit();
      }
    }}>
      <div className="flex min-h-(--layout-touch-target) items-center icon-row">
        <div className={`flex min-w-0 flex-1 items-center gap-(--layout-xs) ${members.length > 1 ? 'max-h-(--layout-panel) flex-wrap overflow-auto' : ''}`}>
          {members.map(({ path, label }, index) => {
            const tag = /^[a-z][a-z0-9-]*(?=[:#.]|$)/i.exec(path.split(' > ').at(-1) ?? '')?.[0];
            return (
              <span key={path} className={inlineChip() + ' shrink-0'} title={path}>
                {tag && <span className="max-w-28 shrink-0 truncate face-code">{'<' + tag + '>'}</span>}
                {label !== tag && <span className="max-w-24 truncate">{label}</span>}
                {members.length > 1 && <Button variant="plain" className="app-focus-ring inline-flex h-full w-(--layout-lg) shrink-0 items-center justify-center"
                  aria-label={'Unselect ' + label} title={'Unselect ' + label} onClick={() => unselect(index)}>
                  <CloseIcon className={iconSize.chip} />
                </Button>}
              </span>
            );
          })}
          {members.length === 1 && <span dir="rtl" className="min-w-0 flex-1 truncate text-left face-code text-dialog-hint" title={note.path}>
            <bdi dir="ltr">{note.path.startsWith('viewport(') ? 'HTML unavailable' : note.path}</bdi>
          </span>}
        </div>
        {count > 0 && <Button size="icon" variant="ghost" aria-label="Reset styles" title="Reset styles"
          onClick={() => change({})}><UndoIcon /></Button>}
        {remove && <Button size="icon" variant="ghost" aria-label="Delete comment" title="Delete comment" onClick={remove}>
          <TrashIcon />
        </Button>}
        <Button variant="close" aria-label="Cancel comment" onClick={cancel} />
      </div>
      <form className="draft-frame draft-row flex shrink-0 flex-wrap items-center icon-row px-(--layout-field-inset) text-muted [&>p]:basis-full"
        onSubmit={event => { event.preventDefault(); commit(); }}>
        {note.styles && <Button size="icon" variant="ghost" aria-expanded={expanded} aria-label="Edit styles" title="Edit styles"
          className="aria-expanded:text-accent-ink" onClick={() => expand(!expanded)}><ViewOptionsIcon /></Button>}
        <Input ref={field} multiline autoGrow autoFocus={hasHardwarePointer()} aria-label="Comment"
          className="min-h-0 flex-1 border-0 bg-transparent px-0" placeholder={count ? 'Describe the changes…' : 'Add a comment…'}
          value={text} maxLength={2000} onChange={event => setText(event.target.value)} />
        <DraftSubmit field={field} onChange={setText} onBusy={setBusy} submitLabel="Save comment" disabled={disabled} />
      </form>
      {invalid.size > 0 && <span role="alert" className="text-err-ink">Check {Array.from(invalid, label).join(', ')}.</span>}
      {expanded && note.styles && <Inspector styles={note.styles} edits={edits} change={change} invalid={invalid} />}
    </div>
  );
}

export function BrowserComments({ notes, edit, onEdit, onChange, onClose, compact, floating, onResume, onReview, onPreview, markersHidden, onToggleMarkers }: Props) {
  const prepare = useContext(VisualizationPrompt);
  const [quote, showQuote] = useState(false);
  const send = notes.length > 0 && prepare && (
    <Button size="sm" onClick={() => {
      prepare(describe(notes), notes.map(note => note.label).join(', '), 'Browser');
      onClose();
    }}>Add to chat</Button>
  );
  const leaveEditor = () => {
    onEdit(null);
    onResume?.();
  };
  const visibility = markersHidden ? 'Show markers' : 'Hide markers';
  const reviewLabel = 'Review ' + notes.length + (notes.length === 1 ? ' comment' : ' comments');
  return (
    <div className={`flex min-h-0 flex-col gap-(--layout-xs) overflow-auto border-edge bg-panel edge-start edge-end py-(--layout-xs) type-ui ${floating ? 'max-h-full min-w-0 flex-1 border-l' : 'max-h-1/2 shrink-0 border-t'}`}>
      {edit ? <Editor key={edit.id} note={edit} onEdit={onEdit} cancel={leaveEditor} onPreview={onPreview}
        remove={notes.some(note => note.id === edit.id) ? () => {
          onChange(notes.filter(note => note.id !== edit.id));
          leaveEditor();
        } : undefined}
        save={updated => {
          onChange(notes.some(note => note.id === edit.id) ? notes.map(note => note.id === edit.id ? updated : note) : [...notes, updated]);
          leaveEditor();
        }} /> : compact ? (
        <div className="flex min-h-(--layout-touch-target) items-center icon-row">
          <Button size="inline" variant="ghost" className="min-w-0 flex-1 justify-start gap-(--layout-sm) truncate px-0 type-ui" aria-label={reviewLabel}
            title={reviewLabel} onClick={onReview}><span className="truncate">Annotating</span><span className="figures-table text-accent-ink">{notes.length}</span></Button>
          {onToggleMarkers && <Button size="icon" variant="ghost" aria-label={visibility} title={visibility} disabled={!notes.length}
            onClick={onToggleMarkers}><VisibilityIcon shown={!!markersHidden} /></Button>}
          <Button size="icon" variant="ghost" aria-label="Clear all" title="Clear all" disabled={!notes.length}
            onClick={() => onChange([])}><TrashIcon /></Button>
          {send}
          <Button variant="close" aria-label="Stop annotating" onClick={onClose} />
        </div>
      ) : (
        <>
          <div className="flex min-h-(--layout-touch-target) items-center icon-row">
            <span className="min-w-0 flex-1 truncate emphasis-heading">Comments {notes.length}</span>
            {prepare && notes.length > 0 && <Button variant="ghost" size="icon" aria-label="Quote text" title="Quote text"
              aria-expanded={quote} onClick={() => showQuote(!quote)}><MessageIcon /></Button>}
            {onResume && <Button variant="ghost" size="icon" aria-label="Resume annotating" title="Resume annotating"
              onClick={onResume}><SelectIcon /></Button>}
            {send}
            <Button variant="close" aria-label="Close comments" onClick={onClose} />
          </div>
          {prepare && (!notes.length || quote) && <BrowserQuote add={(body, label) => {
            prepare(body, label, 'Browser');
            onClose();
          }} />}
          {!notes.length && <span className="text-dialog-hint">Use Annotate to leave a comment on the page.</span>}
          {notes.map((note, index) => (
            <div key={note.id} className="flex min-h-(--layout-touch-target) items-center icon-row">
              <Button size="inline" variant="ghost" className="min-w-0 flex-1 justify-start px-0 type-ui" onClick={() => onEdit(note)}>
                <span className="truncate">{index + 1}. {note.label}{note.extra?.length ? ' +' + note.extra.length : ''} · {note.comment || fields.filter(key => note.changes?.[key]).map(label).join(', ')}</span>
              </Button>
              <Button size="icon" variant="ghost" aria-label="Delete comment" onClick={() => onChange(notes.filter(item => item !== note))}>
                <TrashIcon />
              </Button>
            </div>
          ))}
        </>
      )}
    </div>
  );
}
