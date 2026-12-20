import greenhouse from './greenhouse.html?raw';
import { useEffect, useState } from 'react';
import { DiffNodeView } from '../components/AppNodes';
import { FileLines } from '../components/FileView';
import { SessionHeader } from '../components/SessionHeader';
import { Visualization } from '../components/Visualization';
import { Input } from '../components/ui/input';
import { SearchInput } from '../components/ui/search-input';
import { DraftVoiceContext } from '../lib/draft-voice';
import type { FileComment } from '../lib/file-comments';
import type { LiveDiffNode } from '../lib/live-view';
import { VisualizationPrompt } from '../lib/visualization-prompt';

const path = 'watering.ts';
const lines = [
  'const threshold = 40;',
  'const dose = 350;',
  '',
  'export function water(moisture: number) {',
  '  if (moisture >= threshold) return 0;',
  '  return dose;',
  '}',
];
const file = { kind: 'text' as const, path, lines, first_line: 1, line: 1, is_truncated: false, size_bytes: lines.join('\n').length };
const patch = ['--- a/' + path, '+++ b/' + path, '@@ -1,7 +1,7 @@', ...lines.map((line, i) =>
  i === 1 ? '-const dose = 250;\n+' + line : ' ' + line)].join('\n');
function previewUrl() {
  const scheme = getComputedStyle(document.documentElement).colorScheme;
  const style = '<style>:root{color-scheme:' + scheme + '}</style>';
  return 'data:text/html;charset=utf-8,' + encodeURIComponent(style + greenhouse);
}
const sample = 'Show the dose in millilitres.';
const voice = { sid: 'look', client: { transcribeVoice: async () => ({ text: sample }) } };

// The sample stays in Look. Never record or send audio from this scene.
function sampleDictation(event: MouseEvent) {
  if (!(event.target instanceof Element) || !event.target.closest('[aria-label="Dictate"]')) return;
  event.stopPropagation();
  const field = event.target.closest('form')?.querySelector('textarea');
  if (!field) return;
  field.setRangeText(sample, field.selectionStart, field.selectionEnd, 'end');
  field.dispatchEvent(new Event('input', { bubbles: true }));
  field.focus();
}

function Review() {
  const [threads, setThreads] = useState<LiveDiffNode['threads']>([]);
  return <DiffNodeView node={{ id: 'irrigation', type: 'diff', label: 'Review', patch, threads }}
    actions={{ isReadOnly: false, draft: async (_, target) => {
      const id = target.threadId ?? String(threads.length);
      setThreads(current => [...current.filter(t => t.id !== id), {
        id, anchor: target.anchor ?? current.find(t => t.id === id)?.anchor, messages: [], draft: target.body ?? '',
      }]);
      return { status: 'saved' };
    } }} />;
}

function Source() {
  const [comments, setComments] = useState<FileComment[]>([]);
  return <FileLines file={file} path={path} notes={{
    comments,
    onAdd: comment => setComments(current => [...current, { ...comment, id: crypto.randomUUID() }]),
    onDrop: id => setComments(current => current.filter(c => c.id !== id)),
  }} />;
}

const targets = {
  visualization: ['Select elements'],
  review: ['Comment on watering.ts line 2', 'Add comment'],
  file: ['Mark line 2'],
};

function openEditor(state: string, ready: () => void) {
  const steps = [...(targets[state as keyof typeof targets] ?? [])];
  let frame = 0;
  const start = performance.now();
  function next() {
    if (performance.now() - start > 10000) throw new Error('Could not open the ' + state + ' comment');
    if (!steps.length && document.querySelector('.diff-draft textarea')) {
      void document.fonts.ready.then(ready);
      return;
    }
    const control = steps.length && document.querySelector<HTMLElement>(`[aria-label="${steps[0]}"]`);
    if (control) {
      steps.shift();
      control.click();
    }
    frame = requestAnimationFrame(next);
  }
  next();
  return () => cancelAnimationFrame(frame);
}

// These frames run Look itself. The parent reads each scene's ready flag.
const lookPermissions = 'allow-scripts allow-forms allow-same-origin';

function PhoneComparison({ ready }: { ready: () => void }) {
  const theme = document.documentElement.dataset.theme;
  useEffect(() => {
    const frames = document.querySelectorAll<HTMLIFrameElement>('iframe[data-comment-phone]');
    const timer = window.setInterval(() => {
      if (![...frames].every(frame => frame.contentDocument?.body?.dataset.lookReady)) return;
      clearInterval(timer);
      ready();
    }, 100);
    return () => clearInterval(timer);
  }, [ready]);
  return (
    <main className="flex h-full flex-wrap content-start justify-center gap-(--layout-lg) overflow-auto bg-panel-2 py-(--layout-lg)">
      {Object.keys(targets).map(name => (
        <iframe key={name} data-comment-phone sandbox={lookPermissions} title={name} width="375" height="667"
          className="max-w-full shrink-0 outline outline-edge"
          src={`?scene=Comment&state=${name}&theme=${theme}`} />
      ))}
    </main>
  );
}

export function CommentScene({ state, ready }: { state: string; ready: () => void }) {
  if (state === 'phones') return <PhoneComparison ready={ready} />;
  return <CommentView state={state} ready={ready} />;
}

function CommentView({ state, ready }: { state: string; ready: () => void }) {
  const [query, setQuery] = useState('');
  const [prompt, setPrompt] = useState('');
  const view = state in targets ? state : 'visualization';
  useEffect(() => {
    document.addEventListener('click', sampleDictation, true);
    const stop = openEditor(view, ready);
    return () => {
      stop();
      document.removeEventListener('click', sampleDictation, true);
    };
  }, [view, ready]);
  return (
    <main className="mx-auto h-full max-w-xl overflow-y-auto face-app text-white">
      <SessionHeader model={{ title: 'Panel domowej szklarni', sessionId: 'look', connected: true, artifacts: { count: 0, isOpen: false } }}
        commands={{ toggleArtifacts: () => {} }} />
      <nav className="flex items-center gap-(--layout-xl) border-b border-edge px-(--layout-md) type-copy">
        {Object.keys(targets).map(name => (
          <a key={name} className="flex min-h-(--layout-field) items-center capitalize text-muted aria-[current=page]:text-accent-ink"
            aria-current={view === name ? 'page' : undefined}
            href={`?scene=Comment&state=${name}&theme=${document.documentElement.dataset.theme}`}>{name}</a>
        ))}
      </nav>
      <DraftVoiceContext.Provider value={voice}>
        <section className="my-(--layout-md)">
          {view === 'visualization' && (
            <VisualizationPrompt.Provider value={(_, label) => setPrompt(label)}>
              <div className="mx-(--layout-sm) border border-edge">
                <Visualization name="Visualization" url={previewUrl()} />
              </div>
              {prompt && <p className="type-copy">{prompt}</p>}
            </VisualizationPrompt.Provider>
          )}
          {view === 'review' && <Review />}
          {view === 'file' && <Source />}
        </section>
      </DraftVoiceContext.Provider>
      <div className="mx-(--layout-sm) grid gap-(--layout-sm) border-t border-edge pt-(--layout-md)">
        <SearchInput aria-label="Search" placeholder="Search" value={query} onChange={e => setQuery(e.target.value)} onClear={() => setQuery('')} />
        <Input aria-label="File name" defaultValue={path} />
      </div>
    </main>
  );
}
