import { CodeCommentsContext } from './code-comments';
import { memo, useContext, useEffect, useMemo, useState } from 'react';

import { commentLines, fileCommentsPrompt } from '@/lib/file-comments';
import type { FilePreview } from '@/lib/wire.generated';
import { FileLines, type LineComments } from '@/scenes/FileView/FileView';
import type { DocumentChrome } from '@/components/MarkdownArtifact/MarkdownArtifact';
import { readArtifactText } from '@/components/TextArtifact/text-reader';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';

/** The lines of a text as the window the file reader paints. */
function codeWindow(name: string, text: string): Extract<FilePreview, { kind: 'text' }> {
  const lines = text.replace(/\r\n?/g, '\n').replace(/\n$/, '').split('\n');
  return { kind: 'text', path: name, size_bytes: text.length, line: 1, first_line: 1, lines, is_truncated: false };
}

/**
 * CODE, READ AS CODE: line numbers, the colours of its language, and comments on
 * lines. It is the reader of the file panel, so a comment here is one of the same
 * comments, and "Prepare prompt" puts them all into the message box.
 */
export const CodeArtifact = memo(function CodeArtifact({
  source,
  name,
  chrome,
  onClose,
}: {
  source: Blob | string;
  name: string;
  chrome: DocumentChrome;
  /** Close the reader, so the message box with the prompt is in view. */
  onClose?: () => void;
}) {
  const shared = useContext(CodeCommentsContext);
  const [loaded, setLoaded] = useState<{ source: Blob | string; text: string } | null>(null);
  const [failed, setFailed] = useState<Blob | string | null>(null);
  useEffect(() => {
    let alive = true;
    readArtifactText(source)
      .then((text) => {
        if (alive) setLoaded({ source, text });
      })
      .catch(() => {
        if (alive) setFailed(source);
      });
    return () => {
      alive = false;
    };
  }, [source]);
  const text = loaded?.source === source ? loaded.text : null;
  const file = useMemo(() => (text === null ? null : codeWindow(name, text)), [name, text]);
  if (file === null) {
    return chrome({
      actions: null,
      note: '',
      body: (
        <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
          {failed === source ? 'Cannot read this artifact.' : 'Loading…'}
        </Text>
      ),
    });
  }
  const mine = shared?.comments.filter((comment) => comment.path === name) ?? [];
  const notes: LineComments | undefined = shared
    ? { comments: mine, onAdd: shared.onAdd, onDrop: shared.onDrop }
    : undefined;
  return chrome({
    actions: null,
    note: '',
    body: (
      <>
        <div className="min-h-0 min-w-0 flex-1 overflow-auto overscroll-contain bg-code py-(--layout-xs) face-code type-trace-detail">
          <FileLines file={file} path={name} notes={notes} />
        </div>
        {shared && mine.length > 0 && (
          <div className="flex min-h-9 shrink-0 items-center gap-(--layout-md) border-t border-edge-strong edge-start edge-end pb-(--layout-safe-bottom) mouse:min-h-8">
            <p className="min-w-0 flex-1 truncate face-app type-document-caption text-dialog-hint">
              {mine.length === 1 ? `1 comment · ${commentLines(mine[0])}` : `${mine.length} comments`}
            </p>
            <Button
              variant="default"
              size="inline"
              title="Put every comment into the message box"
              onClick={() => {
                shared.onPrompt(fileCommentsPrompt(mine));
                onClose?.();
              }}
            >
              Prepare prompt
            </Button>
          </div>
        )}
      </>
    ),
  });
});
