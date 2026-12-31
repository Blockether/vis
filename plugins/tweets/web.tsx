import 'vis/styles.css';
import { useMemo, useRef, useState } from 'react';
import twitterText from 'twitter-text';
import { Alert } from 'vis/components/Alert';
import { Button } from 'vis/components/Button';
import { Dialog, DialogContent } from 'vis/components/Dialog';
import { PencilIcon, PlusIcon, SaveIcon, SearchIcon, ShareIcon, TrashIcon } from 'vis/components/Icons';
import { Input } from 'vis/components/Input';
import { Textarea } from 'vis/components/Textarea';
import { iconSize } from 'vis/lib/ui/classes';
import { cn } from 'vis/lib/utils';
import { useReviewDraft } from '../sdk/frame';
import { maxDrafts, maxTextLength, type TweetsDraft, type TweetsViewProps } from './contract';

type Prompt = { kind: 'discard'; next?: TweetsDraft } | { kind: 'delete'; draft: TweetsDraft };

export default function Tweets({ state, busy, dispatch }: TweetsViewProps) {
  const review = useReviewDraft();
  const field = useRef<HTMLTextAreaElement>(null);
  const [original, setOriginal] = useState<TweetsDraft>();
  const [text, setText] = useState('');
  const [problem, setProblem] = useState('');
  const [prompt, setPrompt] = useState<Prompt>();
  const [query, setQuery] = useState('');
  const dirty = text !== (original?.text ?? '');
  const current = state.drafts.find(item => item.id === original?.id);
  const changed = original && original.version !== current?.version;
  const adding = !original || changed;
  const full = adding && state.drafts.length >= maxDrafts;
  const length = useMemo(() => [...text].length, [text]);
  const tooLong = length > maxTextLength;
  const post = useMemo(() => tooLong ? null : twitterText.parseTweet(text), [text, tooLong]);
  const canSave = !busy && (dirty || changed) && !!text.trim() && !full && !tooLong;
  const matches = state.drafts.filter(item => item.text.toLowerCase().includes(query.trim().toLowerCase()));

  function open(draft?: TweetsDraft) {
    setOriginal(draft);
    setText(draft?.text ?? '');
    setPrompt(undefined);
    setProblem('');
    field.current?.focus();
  }

  function select(next?: TweetsDraft) {
    if (busy) return;
    if (dirty) setPrompt({ kind: 'discard', next });
    else open(next);
  }

  async function save() {
    if (!canSave) return;
    setProblem('');
    try {
      await dispatch(original && !changed
        ? { kind: 'edit', id: original.id, version: original.version, text }
        : { kind: 'add', text });
      setQuery('');
      open();
    } catch (reason) {
      setProblem(reason instanceof Error ? reason.message : 'Could not save your draft.');
    }
  }

  async function confirm() {
    if (!prompt || busy) return;
    if (prompt.kind === 'discard') return open(prompt.next);
    const { id, version } = prompt.draft;
    setProblem('');
    try {
      await dispatch({ kind: 'delete', id, version });
      if (original?.id === id && !dirty) open();
    } catch (reason) {
      setProblem(reason instanceof Error ? reason.message : 'Could not delete the draft.');
    }
    setPrompt(undefined);
  }

  return <main className="h-full overflow-auto bg-panel text-fg type-body">
    <div className="mx-auto grid max-w-5xl items-start gap-(--layout-lg) edge-start edge-end py-(--layout-md) md:grid-cols-[3fr_2fr]">
      <section aria-label="Tweet editor" className="grid min-w-0 gap-(--layout-sm) md:sticky md:top-(--layout-md)">
        <div className="flex items-center justify-between gap-(--layout-sm)">
          <h2 className="flex items-center gap-(--layout-sm) type-title emphasis-heading">
            <PencilIcon className={iconSize.row} />{original ? 'Edit tweet' : 'New tweet'}
          </h2>
          {(original || text) && <Button variant="ghost" size="sm" disabled={busy}
            leadingIcon={<PlusIcon className={iconSize.row} />} onClick={() => select()}>New</Button>}
        </div>
        <Textarea ref={field} aria-label="Tweet text" placeholder="What’s happening?" value={text} readOnly={busy}
          className="min-h-36 w-full type-message" rows={6} onChange={event => setText(event.target.value)}
          onKeyDown={event => {
            if (event.key === 'Enter' && (event.metaKey || event.ctrlKey) && !event.nativeEvent.isComposing) {
              event.preventDefault();
              if (!event.repeat) void save();
            }
          }} />
        <div className="flex flex-wrap items-center gap-(--layout-sm)">
          <span className={cn('mr-auto type-ui tabular-nums', post && post.weightedLength <= 280 ? 'text-dialog-hint' : 'text-err-ink')}>
            {post ? post.weightedLength + ' / 280' : length + ' / ' + maxTextLength}
          </span>
          <Button variant="outline" disabled={!text.trim() || tooLong}
            leadingIcon={<ShareIcon className={iconSize.row} />}
            onClick={() => review(text, post?.valid ? 'x' : 'copy')}>Preview</Button>
          <Button disabled={!canSave} onClick={() => void save()} leadingIcon={<SaveIcon className={iconSize.row} />}>
            {changed ? 'Save a copy' : original ? 'Save changes' : 'Save draft'}
          </Button>
        </div>
        {tooLong ? <Alert>Shorten the draft to {maxTextLength} characters to save it.</Alert>
          : text.trim() && !post?.valid && <Alert>You can save or copy this draft. Edit it to open it in X.</Alert>}
        {changed && <Alert role="alert">
          {current ? 'This draft changed elsewhere.' : 'This draft was removed.'} Your text is still here.
          {current && <Button variant="link" onClick={() => select(current)}>Load latest</Button>}
        </Alert>}
        {full && <Alert>Delete a saved draft to make room.</Alert>}
        {problem && <Alert role="alert" variant="destructive" dismiss={{ label: 'Dismiss', onClick: () => setProblem('') }}>{problem}</Alert>}
      </section>
      <section aria-label="Saved drafts" className="grid min-w-0 gap-(--layout-sm)">
        <h2 className="flex items-center justify-between border-b border-edge pb-(--layout-sm) type-title emphasis-heading">
          Drafts <span className="type-ui text-dialog-hint emphasis-regular">{state.drafts.length}</span>
        </h2>
        {(state.drafts.length > 4 || query) && <Input aria-label="Search drafts" placeholder="Search drafts"
          icon={<SearchIcon className={iconSize.row} />} value={query} onChange={event => setQuery(event.target.value)} />}
        {!matches.length && <p className="text-dialog-hint">{query ? 'No matching drafts.' : 'Saved drafts will appear here.'}</p>}
        <ul className="min-w-0 divide-y divide-edge">
          {matches.map(item => <li key={item.id} className={cn('flex min-w-0 items-center gap-(--layout-sm) px-(--layout-xs)', original?.id === item.id && 'bg-hover')}>
            <Button variant="plain" className="min-h-(--layout-touch-target) min-w-0 flex-1 py-(--layout-sm) text-left"
              disabled={busy} onClick={() => select(item)}>
              <span className="line-clamp-3 whitespace-pre-wrap wrap-anywhere">{item.text}</span>
            </Button>
            <Button variant="ghost" size="icon" aria-label={'Delete draft ' + item.text.slice(0, 60)} disabled={busy}
              onClick={() => setPrompt({ kind: 'delete', draft: item })}><TrashIcon className={iconSize.action} /></Button>
          </li>)}
        </ul>
      </section>
    </div>
    {prompt && <Dialog variant="fit" onOpenChange={visible => { if (!visible && !busy) setPrompt(undefined); }}>
      <DialogContent title={prompt.kind === 'delete' ? 'Delete draft?' : 'Discard unsaved changes?'}
        onClose={busy ? undefined : () => setPrompt(undefined)} manageFocus>
        <div className="grid min-w-0 gap-(--layout-md) p-(--layout-edge)">
          <p className="max-h-[40dvh] overflow-auto whitespace-pre-wrap wrap-anywhere">{prompt.kind === 'delete' ? prompt.draft.text : text}</p>
          <div className="flex justify-end gap-(--layout-sm)">
            <Button variant="cancel" disabled={busy} onClick={() => setPrompt(undefined)}>Cancel</Button>
            <Button variant="danger" disabled={busy} onClick={() => void confirm()}>{prompt.kind === 'delete' ? 'Delete' : 'Discard'}</Button>
          </div>
        </div>
      </DialogContent>
    </Dialog>}
  </main>;
}
