import { useEffect } from 'react';
import { PlusIcon, MicIcon, SendIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { QueuedTurnsTray } from '@/scenes/QueuedTurnsTray/QueuedTurnsTray';
import { QueueEditDialog } from '@/scenes/QueueEditDialog/QueueEditDialog';
import { collapsePastePlaceholders, createComposerPaste, expandPastePlaceholders } from '@/lib/paste';
import { fakeClient } from './fake-client';

const noop = () => {};
const paste = createComposerPaste('Steps to reproduce:\n1. Paste a screenshot.\n2. Queue a message.\n3. Click the pencil.\n\nExpected: caret at end of message.');
const pastes = new Map([[paste.id, paste]]);
const text = `[IMAGE:aaaaaaaaaaaa] Tutaj też nie działa.\n${paste.token} Sprawdź proszę.`;
const preview = collapsePastePlaceholders(text, pastes);
const item = {
  turnId: 'q', request: expandPastePlaceholders(text, pastes), preview,
  attachments: [{ filename: 'screen.png', mediaType: 'image/png', sizeLabel: '' }],
};
const client = fakeClient({
  fetchTurnAttachments: async () => [{
    filename: 'screen.png', media_type: 'image/png', base64: 'iVBORw0KGgo=', reference: '[IMAGE:aaaaaaaaaaaa]',
  }],
  editQueuedTurn: async () => item,
});

export function QueueEditPage({ ready, state }: { ready: () => void; state: string }) {
  useEffect(() => {
    const timer = setTimeout(() => {
      if (state === 'paste') document.querySelector<HTMLElement>('[aria-label="Edit pasted block"]')?.click();
      requestAnimationFrame(() => requestAnimationFrame(ready));
    }, 420);
    return () => clearTimeout(timer);
  }, [ready, state]);
  return (
    <main className="mx-auto flex h-dvh max-w-5xl flex-col justify-end px-(--layout-md) pb-(--layout-md) face-app type-detail text-dialog-foreground sm:px-(--layout-xxl)">
      <div className="mb-(--layout-touch) text-dialog-hint">∴　Vis is working...　 I13 | 1m 51s</div>
      <QueuedTurnsTray client={client} sid="s" queued={[item]} running paused={null}
        open onOpenChange={noop} listId="queue"
        onEdit={async () => {}} onMove={noop} onSteer={() => {}} onGather={() => {}} onError={noop} />
      <div className="flex items-center icon-row border border-field-edge bg-input p-(--layout-xs)">
        <Button variant="ghost" size="icon" aria-label="Add attachment"><PlusIcon className="size-4" /></Button>
        <Button variant="ghost" size="icon" aria-label="Record audio"><MicIcon className="size-4" /></Button>
        A potem sprawdź wersję mobilną.<SendIcon className="ml-auto mr-(--layout-sm) size-4" />
      </div>
      <div className="py-(--layout-sm) type-caption text-dialog-hint">OPENAI-CODEX/GPT-6.3-ASTRA　　 BALANCED</div>
      <QueueEditDialog edit={{ sid: 's', item, token: 'look' }} client={client} limits={null} onSaved={noop} onClose={noop} />
    </main>
  );
}
