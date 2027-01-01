import './manualAssets';
import { useMemo, useState } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/Button/Button';

type Article = { content: string; side: string };

// The same trusted vis-manual output is used for static rendering and navigation.
// Keep React's Copy actions outside the static HTML so hydration preserves each code block.
export function Manual({ content, side }: Article) {
  const [node, setNode] = useState<HTMLDivElement | null>(null);
  const prose = useMemo(() => ({ __html: content }), [content]);
  const toc = useMemo(() => ({ __html: side }), [side]);
  const examples = node ? Array.from(node.querySelectorAll<HTMLElement>('.code-example')) : [];
  return <div className="manual-content flex items-start gap-(--layout-xl) py-(--layout-xxl)">
    <div className="min-w-0 flex-1" ref={setNode} dangerouslySetInnerHTML={prose} />
    {examples.map((block, index) => createPortal(
      <div data-code-copy className="absolute right-(--layout-lg) flex h-[1lh] items-center">
        <Button className="[&_svg]:size-(--icon-action)" copy={block.querySelector('code')!.textContent} label="Copy code" />
      </div>, block, String(index),
    ))}
    <div className="sticky top-(--layout-lg) hidden w-52 shrink-0 empty:hidden xl:block" dangerouslySetInnerHTML={toc} />
  </div>;
}
