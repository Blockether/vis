import './MarkdownDocument.css';
import { useSyncExternalStore } from 'react';
import { Markdown, type DocumentSource } from '@/components/Markdown/Markdown';

function watchTheme(update: () => void) {
  const observer = new MutationObserver(update);
  observer.observe(document.documentElement, { attributes: true, attributeFilter: ['data-theme'] });
  return () => observer.disconnect();
}

function scheme() {
  return getComputedStyle(document.documentElement).colorScheme === 'dark' ? 'dark' : 'light';
}

/** A whole Markdown file, read as a document. Each place that opens one uses this frame. */
export function MarkdownDocument({
  children,
  source,
  onOpenAttachment,
}: {
  children: string;
  source?: DocumentSource;
  onOpenAttachment?: (attachmentId: string) => void;
}) {
  const mode = useSyncExternalStore(watchTheme, scheme, () => 'light' as const);
  return (
    <article className="min-h-full min-w-0 bg-document markdown-document p-(--layout-action) face-interface type-document-copy text-foreground">
      <Markdown documentMode={mode} source={source} onOpenAttachment={onOpenAttachment}>{children}</Markdown>
    </article>
  );
}
