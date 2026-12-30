import { memo, type ReactElement, type ReactNode, useEffect, useState } from 'react';

import { MarkdownDocument } from '@/components/MarkdownDocument/MarkdownDocument';
import { readArtifactText } from '@/components/TextArtifact/text-reader';
import { Text } from '@/components/Text/Text';

export type DocumentChrome = (parts: {
  actions: ReactNode;
  note: string;
  body: ReactNode;
}) => ReactElement;
/**
 * A NOTE, READ AS PROSE.
 *
 * Opening a note renders it — headings as headings, through the shared
 * `MarkdownDocument`, so there is one renderer and one set of type decisions in the
 * app. A `.txt` or a `.log` is read verbatim instead. The reader only reads: a
 * conversation about a change belongs in an app attachment, whose threads the
 * host stores and the agent answers.
 */
export const MarkdownArtifact = memo(function MarkdownArtifact({
  source,
  plain,
  chrome,
  onOpenAttachment,
}: {
  source: Blob | string;
  /** A `.txt`/`.log` note: the same reader, showing the file verbatim. */
  plain?: boolean;
  /** The band and the frame this document is read inside. */
  chrome: DocumentChrome;
  onOpenAttachment?: (attachmentId: string) => void;
}) {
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
  if (text === null) {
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
  return chrome({
    actions: null,
    note: '',
    body: (
      <div className="min-h-0 min-w-0 flex-1 overflow-y-auto bg-panel">
        {plain ? (
          <div className="px-(--layout-gutter) py-(--layout-md)"><PlainText text={text} /></div>
        ) : (
          <MarkdownDocument onOpenAttachment={onOpenAttachment}>{text}</MarkdownDocument>
        )}
      </div>
    ),
  });
});

/**
 * PLAIN TEXT IS A DOCUMENT TOO.
 *
 * A `.txt` or a `.log` has no headings to render, so each LINE is a block of its own.
 */
const PlainText = memo(function PlainText({ text }: { text: string }) {
  return (
    <div className="face-app type-document-copy text-foreground">
      {text.split('\n').map((line, at) => (
        <p key={at} className="min-h-[18px] break-words whitespace-pre-wrap">{line}</p>
      ))}
    </div>
  );
});
