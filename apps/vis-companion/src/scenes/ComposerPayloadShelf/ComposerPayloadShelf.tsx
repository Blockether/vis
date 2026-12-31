import { useState } from 'react';
import { createPortal } from 'react-dom';
import { DocOverlay } from '@/scenes/DocArtifact/DocArtifact';
import { LocalAttachmentPreview } from '@/components/Markdown/Markdown';
import { overlayLayer } from '@/lib/ui/layers';
import type { PendingAttachment } from '@/lib/attachments';
import type { ComposerComment } from '@/lib/composer-comments';
import { isAudioMediaType, isVideoMediaType, originLabel } from '@/lib/attachments';
import { artifactMedia, attachmentBytes } from '@/lib/artifacts';
import { keepKeyboard } from '@/lib/keyboard';
import { MicIcon } from '@/components/Icons/Icons';
import { ExpandableImage } from '@/components/ImageViewer/ImageViewer';
import { ClipVideo } from '@/components/ClipVideo/ClipVideo';
import { Button } from '@/components/Button/Button';

export type ComposerPayloadCommands = {
  editAttachment: (id: string, edited: Blob) => void | Promise<void>;
  removeAttachment: (id: string) => void;
  removeComment?: (comment: ComposerComment) => void;
};

const shelfRow =
  'flex gap-(--layout-compact) overflow-x-auto overscroll-x-contain max-sm:edge-inner sm:px-(--layout-compact) py-(--layout-xs) [scrollbar-width:thin]';
const shelfItem =
  'flex min-h-8.5 min-w-0 shrink-0 items-center gap-(--layout-compact) overflow-hidden bg-code px-(--layout-hairline) py-(--layout-pixel) face-app type-composer-detail text-dialog-foreground';

function canPreviewDraft(file: PendingAttachment) {
  return ['text/markdown', 'text/plain'].includes(file.media_type)
    && file.previewUrl.startsWith(`data:${file.media_type};base64,`);
}

function DraftDocument({ file }: { file: PendingAttachment }) {
  const [open, setOpen] = useState(false);
  const origin = originLabel(file);
  return <>
    <Button nativeClick variant="plain" aria-label={`Preview ${file.filename}`}
      title={[file.filename, origin].filter(Boolean).join(' · ')}
      className="flex min-w-0 flex-1 items-center gap-(--layout-compact) pl-(--layout-xs) mouse:hover:text-accent"
      onClick={() => setOpen(true)}>
      <span className="text-dialog-hint">{artifactMedia(file)}</span>
      <span className="flex min-w-0 flex-col text-left">
        <span className="truncate">{file.filename}</span>
        {origin && <span className="truncate text-dialog-hint">{origin}</span>}
      </span>
    </Button>
    {open && createPortal(
      <LocalAttachmentPreview>
        <DocOverlay name={file.filename} mime={file.media_type} sizeLabel={[attachmentBytes(file.size), origin].filter(Boolean).join(' · ')}
          url={file.previewUrl} failed={false} onClose={() => setOpen(false)} />
      </LocalAttachmentPreview>,
      overlayLayer().host,
    )}
  </>;
}

/** Staged content that has no marker in the composer's text: files, clips, recordings and comments. */
export function ComposerPayloadShelf({
  attachments,
  comments = [],
  commands,
}: {
  attachments: readonly PendingAttachment[];
  /** The saved app comments that the next message adds. */
  comments?: readonly ComposerComment[];
  commands: Omit<ComposerPayloadCommands, 'editAttachment'> & Partial<Pick<ComposerPayloadCommands, 'editAttachment'>>;
}) {
  return (
    <>
      {comments.length > 0 && (
        <div aria-label="Comments" className={shelfRow}>
          {comments.map((comment) => (
            <span
              key={comment.key}
              title={comment.detail ? `${comment.label}: ${comment.detail}` : comment.label}
              className={`${shelfItem} max-w-[min(18rem,100%)]`}
            >
              <span className="min-w-0 truncate pl-(--layout-xs)">{comment.reference}</span>
              {comment.detail && (
                <span className="min-w-0 flex-1 truncate text-dialog-hint">{comment.detail}</span>
              )}
              <Button variant="close"
                aria-label={`Remove comment on ${comment.label}`}
                onMouseDown={keepKeyboard}
                onClick={() => commands.removeComment?.(comment)}
              />
            </span>
          ))}
        </div>
      )}

      {attachments.length > 0 && (
        <div className={shelfRow}>
          {attachments.map((attachment) => (
            <div
              key={attachment.id}
              className={`${shelfItem} group relative max-w-40 transition-[opacity,transform,translate,scale,rotate] starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none`}
            >
              {isVideoMediaType(attachment.media_type) ? (
                <ClipVideo
                  src={attachment.previewUrl}
                  className="size-8 shrink-0 object-cover"
                  muted
                />
              ) : canPreviewDraft(attachment) ? (
                <DraftDocument file={attachment} />
              ) : !attachment.media_type.startsWith('image/') ? (
                <span className="flex min-w-0 flex-1 items-center gap-(--layout-compact) pl-(--layout-xs)">
                  {isAudioMediaType(attachment.media_type) ? (
                    <MicIcon className="size-(--icon-row) shrink-0" />
                  ) : (
                    <span className="text-dialog-hint">{artifactMedia(attachment)}</span>
                  )}
                  <span className="truncate" title={attachment.filename}>
                    {attachment.filename}
                  </span>
                </span>
              ) : (
                <ExpandableImage
                  src={attachment.previewUrl}
                  alt={attachment.filename}
                  loading="eager"
                  className="size-8 shrink-0 object-cover"
                  frameClassName="min-w-0 flex-1 face-app type-composer-detail text-dialog-foreground"
                  onApply={commands.editAttachment ? edited => commands.editAttachment?.(attachment.id, edited) : undefined}
                >
                  <span className="flex min-w-0 flex-col">
                    {attachment.reference && (
                      <span className="truncate text-dialog-hint">{attachment.reference}</span>
                    )}
                    <span className="truncate" title={attachment.filename}>
                      {attachment.filename}
                    </span>
                  </span>
                </ExpandableImage>
              )}
              <Button variant="close"
                aria-label={`Remove ${attachment.filename}`}
                onMouseDown={keepKeyboard}
                onClick={() => commands.removeAttachment(attachment.id)}
              />
            </div>
          ))}
        </div>
      )}
    </>
  );
}
