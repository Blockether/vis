import { useEffect, useRef, useState } from 'react';
import { DraftEditor } from '../components/ReviewDraft';
import { MicIcon, SendIcon, TrashIcon, ViewOptionsIcon } from '../components/icons';
import { Button } from '../components/ui/button';
import { Textarea } from '../components/ui/textarea';
import { DraftVoiceContext } from '../lib/draft-voice';
import { isSubmitEnter, keepKeyboard } from '../lib/keyboard';

const examples = [
  { title: 'Visualization', target: 'Water · 350 ml', text: '' },
  { title: 'Review', target: 'watering.ts · 42–44', text: 'Keep the last dose after a restart.', saved: 'Keep the last dose.' },
  { title: 'File', target: 'greenhouse.md · 18', text: 'Show the amount below the button label.\nKeep the confirmation visible after watering.' },
];

const sample = 'Show the dose in millilitres.';
const voice = { sid: 'look', client: { transcribeVoice: async () => ({ text: sample }) } };

function Current({ text, title }: { text: string; title: string }) {
  return (
    <div inert className="comment-panel">
      <DraftVoiceContext.Provider value={voice}>
        <DraftEditor memoryId={title} label={title} saved={text} submitLabel={text ? 'Save' : 'Comment'}
          onClose={() => {}} onSave={async () => ({ status: 'saved' })} />
      </DraftVoiceContext.Provider>
    </div>
  );
}

// Look only. The mic inserts a sample locally and never requests device access.
function Inline({ text, title, saved: initial = text, defaultExpanded }: { text: string; title: string; saved?: string; defaultExpanded: boolean }) {
  const [saved, setSaved] = useState(initial);
  const [value, setValue] = useState(text);
  const [open, setOpen] = useState(defaultExpanded);
  const field = useRef<HTMLTextAreaElement>(null);
  const save = () => {
    if (!value.trim()) return;
    setSaved(value);
    setOpen(false);
  };
  const cancel = () => {
    setOpen(false);
    setValue(saved);
  };
  const insert = () => {
    const node = field.current!;
    node.setRangeText(sample, node.selectionStart, node.selectionEnd, 'end');
    setValue(node.value);
    node.focus();
  };
  return (
    <div className="border border-edge-strong bg-input focus-within:border-accent-ink"
      onKeyDown={event => { if (event.key === 'Escape') cancel(); }}>
      <div className="flex min-h-11 items-center gap-(--layout-lg) px-(--layout-lg) mouse:min-h-9 mouse:gap-(--layout-md) mouse:px-(--layout-md)">
        <Button variant="composer" aria-label="Comment options" aria-expanded={open}
          className={open ? 'text-accent-ink' : undefined} onClick={() => setOpen(!open)}>
          <ViewOptionsIcon />
        </Button>
        <Textarea ref={field} autoGrow aria-label={title} placeholder="Add a comment…" value={value}
          onChange={event => setValue(event.target.value)} enterKeyHint="enter"
          className="flex-1 bg-transparent px-0 face-app type-copy"
          onKeyDown={event => {
            if (isSubmitEnter(event.nativeEvent)) {
              event.preventDefault();
              save();
            }
          }} />
        <div className="flex items-center gap-(--layout-rail) mouse:gap-(--layout-lg)">
          <Button variant="composer" aria-label="Insert sample dictation" title="Insert sample dictation"
            onMouseDown={keepKeyboard} onClick={insert}><MicIcon /></Button>
          <Button variant="composer-send" aria-label="Save comment" title="Save comment"
            disabled={!value.trim() || saved === value} onClick={save}><SendIcon /></Button>
        </div>
      </div>
      {open && (
        <div className="flex min-h-11 items-center justify-between border-t border-edge px-(--layout-md) mouse:min-h-8">
          <Button variant="link" onClick={cancel}>Cancel</Button>
          {saved && <Button variant="ghost" size="icon" aria-label="Delete comment" title="Delete comment"
            className="text-err-ink" onClick={() => { setSaved(''); setValue(''); setOpen(false); }}>
            <TrashIcon className="size-4" />
          </Button>}
        </div>
      )}
    </div>
  );
}

export function CommentScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => { void document.fonts.ready.then(ready); }, [ready]);
  return (
    <main className="mx-auto h-full max-w-5xl overflow-y-auto px-(--layout-lg) py-(--layout-sm) md:py-(--layout-xl) face-app text-white">
      <h1 className="hidden md:block type-pane-title emphasis-strong">Comments</h1>
      {examples.map(example => (
        <section key={example.title} className="border-edge pt-(--layout-xs) md:mt-(--layout-lg) md:border-t md:pt-(--layout-md)">
          <h2 className="flex items-baseline gap-(--layout-sm) type-copy">
            <span className="emphasis-strong">{example.title}</span>
            <span className="text-muted type-detail">{example.target}</span>
          </h2>
          <div className="mt-(--layout-xs) grid gap-(--layout-xs) md:mt-(--layout-sm) md:grid-cols-2 md:gap-(--layout-xxl)">
            {['Current', 'Inline'].map(mode => (
              <div key={mode} className={example.title === 'Visualization' ? 'w-full max-w-80' : 'min-w-0'}>
                <p className="md:mb-(--layout-xs) text-muted type-detail">{mode}</p>
                {mode === 'Current' ? <Current {...example} />
                  : <Inline {...example} defaultExpanded={state === 'options' && example.title === 'Review'} />}
              </div>
            ))}
          </div>
        </section>
      ))}
    </main>
  );
}
