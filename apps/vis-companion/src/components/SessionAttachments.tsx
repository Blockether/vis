import { useCallback, useEffect, useState } from 'react';
import { Button } from '@/components/ui/button';
import { Dialog, DialogContent } from '@/components/ui/dialog';
import type { GatewayClient } from '../lib/gateway';
import type { HeldAttachment } from '../lib/types';
import type { SharedSpace } from '../lib/identity-chat';
import { AttachmentFileActions } from './AttachmentFileActions';
import { ShareToSpace } from './ShareToSpace';
import { SpaceConversation } from './SharedSpaceChat';

type SentFile = HeldAttachment & { id: string; turnId: string };
type ListState = { files: SentFile[] } | { error: string };

async function sentFiles(client: GatewayClient, sid: string, signal: AbortSignal): Promise<SentFile[]> {
  const files = new Map<string, SentFile>();
  let before: number | undefined;
  for (;;) {
    const page = await client.transcriptAttachmentPage(sid, before, signal);
    signal.throwIfAborted();
    for (const turn of [...page.turns].reverse()) {
      for (const file of turn.attachments ?? []) {
        if (file.id && file.source === 'user' && file.audience !== 'model') {
          files.set(JSON.stringify([turn.turn_id, file.id]), { ...file, id: file.id, turnId: turn.turn_id });
        }
      }
    }
    if (!page.hasMore || page.offset === 0) return [...files.values()];
    if (before !== undefined && page.offset >= before) throw new Error('The transcript window did not move.');
    before = page.offset;
  }
}

export function SessionAttachments({ client, sid, onClose }: {
  client: GatewayClient;
  sid: string;
  onClose: () => void;
}) {
  const [result, setResult] = useState<ListState>();
  const [selected, setSelected] = useState<string>();
  const [sharing, setSharing] = useState<SentFile>();
  const [sent, setSent] = useState<{ space: SharedSpace; id: number }>();
  useEffect(() => {
    const abort = new AbortController();
    void sentFiles(client, sid, abort.signal).then(
      (files) => { if (!abort.signal.aborted) setResult({ files }); },
      () => { if (!abort.signal.aborted) setResult({ error: 'Could not read the session attachments. Reopen to retry.' }); },
    );
    return () => abort.abort();
  }, [client, sid]);

  return (
    <Dialog onOpenChange={onClose}>
      <DialogContent title={sent ? 'Shared Space chat' : sharing ? 'Share to Space' : 'Attachments'} onClose={onClose} manageFocus>
        <div className="px-(--layout-gutter) py-(--layout-sm) face-app type-control-detail text-dialog-hint">
          {sent ? <>
            <p role="status">File shared to <bdi>{sent.space.name}</bdi>.</p>
            <Button variant="ghost" onClick={() => { setSent(undefined); setSharing(undefined); }}>Back to attachments</Button>
            <SpaceConversation space={sent.space} through={sent.id} />
          </> : sharing ? (
            <ShareToSpace source={{ session: sid, turn: sharing.turnId, attachment: sharing.id }}
              name={sharing.filename || 'Attachment'} onBack={() => setSharing(undefined)}
              onSent={(space, id) => setSent({ space, id })} />
          ) : !result ? <p role="status">Reading sent attachments…</p> : 'error' in result ? (
            <p role="alert">{result.error}</p>
          ) : result.files.length === 0 ? <p>No sent attachments.</p> : (
            <ul className="divide-y divide-edge">
              {result.files.map((file) => {
                const key = JSON.stringify([file.turnId, file.id]);
                return <AttachmentRow key={key} {...{ client, sid, file }}
                  preview={{ open: selected === key, toggle: () => setSelected(selected === key ? undefined : key) }}
                  onShare={client.isSignedIn ? () => { setSelected(undefined); setSharing(file); } : undefined} />;
              })}
            </ul>
          )}
        </div>
      </DialogContent>
    </Dialog>
  );
}

function AttachmentRow({ client, sid, file, preview, onShare }: {
  client: GatewayClient;
  sid: string;
  file: SentFile;
  preview: { open: boolean; toggle: () => void };
  onShare?: () => void;
}) {
  const name = file.filename || 'Attachment';
  const read = useCallback((signal: AbortSignal) =>
    client.fetchAttachmentBlob(sid, file.turnId, file.id, signal, file.size, { storedOnly: true }),
  [client, sid, file]);
  return (
    <li className="py-(--layout-sm)">
      <AttachmentFileActions name={name} mediaType={file.media_type} size={file.size} read={read} preview={preview}>
        {onShare && <Button variant="ghost" onClick={onShare} aria-label={`Share ${name} to Space`}>Share to Space</Button>}
      </AttachmentFileActions>
    </li>
  );
}
