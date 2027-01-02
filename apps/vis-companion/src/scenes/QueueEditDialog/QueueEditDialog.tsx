import { Input } from '@/components/Input';
import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import {
  attachmentsFromFiles, ATTACHMENTS_UNAVAILABLE, editedAttachment, hasAttachmentBytes,
  pendingFromGateway, rejectionNotice, type AttachmentLimits, type PendingAttachment,
} from '@/lib/attachments';
import { insertImageReferences, referencedAttachments } from '@/lib/composer-images';
import { isSubmitEnter, keepKeyboardInside } from '@/lib/keyboard';
import type { GatewayClient } from '@/lib/gateway';
import type { QueuedTurn } from '@/lib/types';
import {
  collapsePastePlaceholders, createComposerPaste, expandPastePlaceholders, insertPasteReference, queuedPastes,
  shouldCollapsePaste, type ComposerPaste,
} from '@/lib/paste';
import { ComposerEditor } from '@/components/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import type { ComposerMark } from '@/components/MarkChip';
import { SendIcon } from '@/components/Icons';
import { QueueEditTools } from '@/components/QueueEditTools';
import { Button } from '@/components/Button';
import { Chip } from '@/components/Chip';
import { useDialogFocus } from '@/lib/ui/use-dialog-focus';
import { Dialog } from '@/components/Dialog';

export type QueueEdit = { sid: string; item: QueuedTurn; token: string };
type Authored = { request: string; attachments: PendingAttachment[]; pastes: Map<string, ComposerPaste> };

async function release(client: GatewayClient, sid: string, tid: string, token: string, refresh: React.RefObject<Promise<void> | null>) {
  if (refresh.current) await refresh.current;
  await client.editQueuedTurn(sid, tid, token, 'cancel').catch(() => {});
}

export function QueueEditDialog({ client, edit, limits, onSaved, onClose }: {
  client: GatewayClient;
  edit: QueueEdit;
  limits: AttachmentLimits | null;
  onSaved: (row: QueuedTurn, authored: Authored) => void;
  onClose: () => void;
}) {
  const { item, sid, token } = edit;
  const tid = item.turnId;
  const frame = useRef<HTMLDialogElement>(null);
  const editor = useRef<ComposerEditorElement>(null);
  const inner = useRef<HTMLTextAreaElement>(null);
  const [initial] = useState(() => queuedPastes(item.request, item.preview));
  const [pastes, setPastes] = useState(initial.pastes);
  const [paste, setPaste] = useState<ComposerPaste>();
  const [text, setText] = useState(initial.text);
  const [files, setFiles] = useState<PendingAttachment[]>([]);
  const [ready, setReady] = useState(!item.attachments.length);
  const [busy, setBusy] = useState(false);
  const [voice, setVoice] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const mounted = useRef(false);
  const finishing = useRef(false);
  const refresh = useRef<Promise<void> | null>(null);
  const [saving, setSaving] = useState(false);

  useEffect(() => {
    mounted.current = true;
    let active = true;
    if (item.attachments.length) {
      void client.fetchTurnAttachments(sid, tid).then((rows) => {
        if (!active) return;
        const loaded = rows.filter(hasAttachmentBytes).map(pendingFromGateway);
        if (loaded.length < item.attachments.length) throw new Error('Some attachments could not be loaded.');
        setFiles(loaded);
        setReady(true);
      }).catch((cause) => { if (active) setError(cause.message); });
    }
    // Serialize the last refresh with release. A late hold would take the row back.
    const timer = window.setInterval(() => {
      if (finishing.current || refresh.current) return;
      refresh.current = client.editQueuedTurn(sid, tid, token, 'hold')
        .then(() => {})
        .catch((cause) => { if (active) setError(cause.message); })
        .finally(() => { refresh.current = null; });
    }, 20_000);
    return () => {
      active = false;
      mounted.current = false;
      clearInterval(timer);
      // Strict Mode can remount the same lease immediately. A disconnected
      // client cannot release it, so the gateway also expires abandoned holds.
      queueMicrotask(() => {
        if (!mounted.current && !finishing.current) void release(client, sid, tid, token, refresh);
      });
    };
  }, [client, item, sid, tid, token]);

  useLayoutEffect(() => {
    const field = paste ? inner.current : editor.current;
    if (!field) return;
    if (!paste && field.value !== text) field.value = text;
    if (document.activeElement !== field) {
      field.focus();
      field.setSelectionRange(field.value.length, field.value.length);
    }
  }, [paste, text]);

  function write(value: string, caret: number) {
    setText(value);
    const field = editor.current;
    if (!field) return;
    field.value = value;
    field.focus();
    field.setSelectionRange(caret, caret);
  }

  function insert(value: string) {
    const field = editor.current;
    if (!field) return;
    const at = field.selectionStart;
    write(field.value.slice(0, at) + value + field.value.slice(field.selectionEnd), at + value.length);
  }

  async function addFiles(incoming: File[]) {
    if (!incoming.length || busy || !ready || paste) return;
    if (!limits) return setError(ATTACHMENTS_UNAVAILABLE);
    if (incoming.length + files.length > limits.maxFiles) return setError(`At most ${limits.maxFiles} attachments.`);
    setBusy(true);
    await attachmentsFromFiles(incoming, limits).then((result) => {
      setError(rejectionNotice(result.rejected));
      const field = editor.current;
      if (!field || !result.attachments.length) return;
      const next = insertImageReferences(field.value, field.selectionStart, result.attachments);
      setFiles((current) => [...current, ...next.attachments]);
      write(next.text, next.caret);
    }).catch((cause: Error) => setError(cause.message)).finally(() => setBusy(false));
  }

  function removeFile(id: string) {
    const token = files.find((file) => file.id === id)?.reference;
    if (token) setText(text.replaceAll(token, ''));
    setFiles(files.filter((file) => file.id !== id));
  }

  const marks: ComposerMark[] = [
    ...files.flatMap((file): ComposerMark[] => file.reference ? [{
      kind: 'image', id: file.id, token: file.reference, name: file.filename, src: file.previewUrl,
    }] : []),
    ...Array.from(pastes.values(), (p): ComposerMark => ({
      kind: 'paste', id: p.id, token: p.token, name: 'pasted block',
    })),
  ];
  const blocked = saving || busy || voice || !ready || (!expandPastePlaceholders(text, pastes).trim() && !files.some((file) => !file.reference));
  async function finish(save: boolean) {
    if (finishing.current) return;
    if (paste) {
      if (save) {
        const next = createComposerPaste(inner.current?.value ?? paste.content, paste.id);
        setPastes(new Map(pastes).set(next.id, next));
        setText(text.replaceAll(paste.token, next.content ? next.token : ''));
      }
      setPaste(undefined);
      return;
    }
    if (!save) return onClose();
    if (blocked) return;
    finishing.current = true;
    setSaving(true);
    const value = (editor.current?.value ?? text).trim();
    const attachments = referencedAttachments(value, files);
    const request = expandPastePlaceholders(value, pastes) || 'Please inspect the attached file(s).';
    const displayRequest = collapsePastePlaceholders(value, pastes);
    await Promise.resolve(refresh.current).then(() =>
      client.editQueuedTurn(sid, tid, token, 'save', { request, displayRequest, attachments }),
    ).then((row) => {
      if (!mounted.current) return;
      onSaved(row, { request: value, pastes, attachments });
      onClose();
    }).catch((cause: Error) => {
      finishing.current = false;
      if (!mounted.current) return release(client, sid, tid, token, refresh);
      setError(cause.message);
    }).finally(() => {
      if (mounted.current && !finishing.current) setSaving(false);
    });
  }

  const dialogKey = useDialogFocus(frame, () => void finish(false), (event) => {
    if ((event.target === editor.current || event.ctrlKey || event.metaKey) && isSubmitEnter(event.nativeEvent)) {
      event.preventDefault();
      event.stopPropagation();
      void finish(true);
    }
  });
  const cancel = () => void finish(false);
  const apply = () => void finish(true);
  const fieldClass = 'block min-h-0 w-full max-h-[60dvh] overflow-y-auto overscroll-contain whitespace-pre-wrap break-words bg-input p-(--layout-lg) pr-(--layout-touch) type-composer-copy rhythm-editor outline-none';
  return (
    <Dialog variant="fit" onOpenChange={cancel} className="items-center bg-queue-scrim px-(--layout-md)" paneClassName="max-w-2xl sm:max-w-2xl">
      <dialog open data-shadow="dialog" ref={frame} tabIndex={-1} inert={saving} aria-modal="true" aria-label={paste ? 'Edit paste' : 'Edit queued message'}
        className="relative flex min-h-0 w-full flex-col border border-dialog-edge bg-panel face-app text-dialog-foreground shadow-float outline-none"
        onDragOver={(event) => event.preventDefault()}
        onDrop={(event) => {
          event.preventDefault();
          event.stopPropagation();
          void addFiles(Array.from(event.dataTransfer.files));
        }}
        onKeyDown={dialogKey}
        onMouseDown={keepKeyboardInside}
      >
        <div className="absolute right-(--layout-gutter) top-(--layout-gutter) flex text-dialog-hint"><Button variant="close" className="edge-end-action text-cancel" aria-label="Cancel" onClick={cancel} /></div>
        {paste ? (
          <Input multiline bare ref={inner} aria-label="Paste text" defaultValue={paste.content} spellCheck={false}
            className={`${fieldClass} h-(--layout-queue-paste) resize-none`} />
        ) : (
          <ComposerEditor editorRef={editor} marks={marks} disabled={false} placeholder=""
            aria-label="Queued message text" className={`${fieldClass} basis-(--layout-queue-editor) grow`}
            commands={{
              openPaste: (id) => { if (!voice && !busy) setPaste(pastes.get(id)); },
              removePaste: (id) => {
                const p = pastes.get(id);
                if (p) setText(text.replaceAll(p.token, ''));
              },
              removeAttachment: removeFile,
              editAttachment: async (id, blob) => {
                const previous = files.find((file) => file.id === id);
                if (!previous || !limits) throw new Error(ATTACHMENTS_UNAVAILABLE);
                const next = await editedAttachment(previous, blob, limits);
                setFiles((current) => current.map((file) => file.id === id ? next : file));
              },
            }}
            onEdit={(field) => setText(field.value)}
            onCaret={() => {}} onFocus={() => {}} onKeyDown={() => {}} onCopy={() => {}}
            onPaste={(event) => {
              const incoming = Array.from(event.clipboardData.files ?? []);
              const content = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
              if (incoming.length) {
                event.preventDefault();
                void addFiles(incoming);
              } else if (shouldCollapsePaste(content)) {
                event.preventDefault();
                const next = createComposerPaste(content);
                setPastes(new Map(pastes).set(next.id, next));
                const inserted = insertPasteReference(event.currentTarget, next, files);
                write(inserted.text, inserted.caret);
              }
            }}
          />
        )}
        {!paste && <div className="flex max-h-[25dvh] flex-wrap gap-(--layout-xs) overflow-y-auto px-(--layout-gutter) empty:hidden mouse:pb-(--layout-sm)">
          {files.filter((file) => !file.reference).map((file) => (
            <Chip key={file.id} className="pointer-coarse:my-(--layout-input-reach)" disabled={saving}
              removeLabel={`Remove ${file.filename}`} onRemove={() => removeFile(file.id)}>
              {file.filename}
            </Chip>
          ))}
        </div>}
        {error && <div role="alert" className="max-h-20 overflow-y-auto px-(--layout-md) type-composer-caption text-warn">{error}</div>}
        <footer className="flex min-h-[calc(var(--layout-touch-target)+var(--layout-pixel))] shrink-0 items-center icon-row border-t border-edge-strong bg-panel-2 px-(--layout-gutter) py-(--layout-sm) text-dialog-hint type-composer-caption">
          {!paste && <QueueEditTools client={client} sid={sid} onFiles={addFiles} onText={insert} onError={setError} onBusy={setVoice} />}
          <div className="flex-1" />
          <Button variant="plain" size="icon" className="text-accent-ink" aria-label={paste ? 'Apply' : 'Save'}
            disabled={!paste && blocked} onClick={apply}><SendIcon className="size-(--icon-action)" /></Button>
        </footer>
      </dialog>
    </Dialog>
  );
}
