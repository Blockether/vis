import { useEffect, useState } from 'react';
import { DraftEditor } from '../components/ReviewDraft';
import { TrashIcon } from '../components/icons';
import { Button } from '../components/ui/button';
import { DraftVoiceContext } from '../lib/draft-voice';

const examples = [
  { title: 'Visualization', target: 'Water · 350 ml', text: '' },
  { title: 'Review', target: 'watering.ts · 42–44', text: 'Keep the last dose after a restart.' },
  { title: 'File', target: 'greenhouse.md · 18', text: 'Show the amount below the button label.\nKeep the confirmation visible after watering.' },
];

const sample = 'Show the dose in millilitres.';
const voice = { sid: 'look', client: { transcribeVoice: async () => ({ text: sample }) } };

// Look never requests a microphone or sends a recording to the gateway.
function sampleDictation(event: MouseEvent) {
  if (!(event.target instanceof Element) || !event.target.closest('[aria-label="Dictate"]')) return;
  event.stopPropagation();
  const field = event.target.closest('form')?.querySelector('textarea');
  if (!field) return;
  field.setRangeText(sample, field.selectionStart, field.selectionEnd, 'end');
  field.dispatchEvent(new Event('input', { bubbles: true }));
  field.focus();
}

function Example({ title, target, text }: typeof examples[number]) {
  const [saved, setSaved] = useState(text);
  const [open, setOpen] = useState(true);
  return (
    <section className="mt-(--layout-xl)">
      <h2 className="mb-(--layout-sm) flex items-baseline gap-(--layout-sm) type-copy">
        <span className="emphasis-strong">{title}</span>
        <span className="text-muted type-detail">{target}</span>
      </h2>
      {open ? (
        <div className="comment-panel">
          <DraftEditor memoryId={title} label={title} saved={saved} submitLabel={saved ? 'Save' : 'Comment'}
            action={title === 'Visualization' && saved && (
              <Button nativeClick type="button" variant="ghost" size="icon" aria-label="Remove selection"
                className="enabled:hover:text-err-ink" onClick={() => { setSaved(''); setOpen(false); }}>
                <TrashIcon className="size-3.5" />
              </Button>
            )}
            onClose={() => setOpen(false)}
            onSave={async body => { setSaved(body); return { status: 'saved' }; }} />
        </div>
      ) : (
        <Button variant="link" className="whitespace-pre-wrap break-words" onClick={() => setOpen(true)}>
          {saved || 'Add a comment…'}
        </Button>
      )}
    </section>
  );
}

export function CommentScene({ ready }: { ready: () => void }) {
  useEffect(() => {
    document.addEventListener('click', sampleDictation, true);
    void document.fonts.ready.then(ready);
    return () => document.removeEventListener('click', sampleDictation, true);
  }, [ready]);
  return (
    <main className="mx-auto h-full max-w-xl overflow-y-auto px-(--layout-lg) py-(--layout-xl) face-app text-white">
      <h1 className="type-pane-title emphasis-strong">Comments</h1>
      <DraftVoiceContext.Provider value={voice}>
        {examples.map(example => <Example key={example.title} {...example} />)}
      </DraftVoiceContext.Provider>
    </main>
  );
}
