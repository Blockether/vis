import { useAbortableLoad } from '@/lib/use-abortable-load';
import { memo, useCallback, useState } from 'react';
import { Text } from '@/components/Text/Text';
import { readArtifactText } from '@/lib/text-reader';
import { TextBody } from '@/components/TextBody/TextBody';

/** The artifact, loaded then rendered. Mirrors `DocFrame`'s contract. */
export const TextFrame = memo(function TextFrame({
  url,
  mime,
  name,
  fill = false,
  raw = false,
}: {
  url: string;
  mime: string;
  name: string;
  /** Opened rather than previewed: fill the box and scroll inside it. */
  fill?: boolean;
  /** Paint markdown as its own source rather than as a rendered document. */
  raw?: boolean;
}) {
  const [result, setResult] = useState<{ url: string; text: string | null }>();
  useAbortableLoad(useCallback(async (signal: AbortSignal) => {
    const text = await readArtifactText(url, signal).catch(() => null);
    if (!signal.aborted) setResult({ url, text });
  }, [url]));
  const text = result?.url === url ? result.text : undefined;
  const failed = text === null;

  if (text == null) {
    return (
      <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
        {failed ? 'Cannot read this artifact.' : 'Loading…'}
      </Text>
    );
  }
  const body = <TextBody text={text} mime={mime} name={name} raw={raw} />;
  if (!fill) return body;
  return <div className="min-h-0 min-w-0 flex-1 overflow-y-auto px-(--layout-gutter) py-(--layout-section)">{body}</div>;
});
