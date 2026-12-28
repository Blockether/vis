import { Markdown } from './Markdown';

/** A whole Markdown file, read as a document. Each place that opens one uses this frame. */
export function MarkdownDocument({
  children,
  onOpenAttachment,
}: {
  children: string;
  onOpenAttachment?: (attachmentId: string) => void;
}) {
  return (
    <article className="min-w-0 bg-panel px-(--layout-gutter) py-(--layout-md) face-interface type-document-copy text-foreground">
      <Markdown onOpenAttachment={onOpenAttachment}>{children}</Markdown>
    </article>
  );
}
