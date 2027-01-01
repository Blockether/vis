import { useCallback, useContext, useEffect, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import type { GatewayClient } from '@/lib/gateway';
import type { HeldAttachment } from '@/lib/types';
import { AttachmentFileActions } from '@/components/AttachmentFileActions/AttachmentFileActions';
import { ShareToSpace } from '@/scenes/ShareToSpace/ShareToSpace';
import { OpenSharedSpace } from './pending-space-share';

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
  const openSpace = useContext(OpenSharedSpace);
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
      <DialogContent title={sharing ? 'Share to Space' : 'Attachments'} onClose={onClose} manageFocus>
        <div className="px-(--layout-gutter) py-(--layout-sm) face-app type-ui text-dialog-hint">
          {sharing && openSpace ? (
            <ShareToSpace source={{ session: sid, turn: sharing.turnId, attachment: sharing.id }}
              name={sharing.filename || 'Attachment'} onBack={() => setSharing(undefined)}
              onSent={(space, id) => { onClose(); openSpace(space, id); }} />
          ) : !result ? <p role="status">Reading sent attachments…</p> : 'error' in result ? (
            <p role="alert">{result.error}</p>
          ) : result.files.length === 0 ? <p>No sent attachments.</p> : (
            <ul className="divide-y divide-edge">
              {result.files.map((file) => {
                const key = JSON.stringify([file.turnId, file.id]);
                return <AttachmentRow key={key} {...{ client, sid, file }}
                  preview={{ open: selected === key, toggle: () => setSelected(selected === key ? undefined : key) }}
                  onShare={client.isSignedIn && openSpace ? () => { setSelected(undefined); setSharing(file); } : undefined} />;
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
    client.fetchAttachmentBlob(sid, file.turnId, file.id, signal, { storedOnly: true }),
  [client, sid, file]);
  return (
    <li className="py-(--layout-sm)">
      <AttachmentFileActions name={name} mediaType={file.media_type} size={file.size} read={read} preview={preview}>
        {onShare && <Button variant="outline" onClick={onShare} aria-label={`Share ${name} to Space`}>Share to Space</Button>}
      </AttachmentFileActions>
    </li>
  );
}
