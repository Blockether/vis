import './manualAssets';
import { useLayoutEffect, useRef } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/Button/Button';

type Article = {
  article: HTMLElement;
  toc: HTMLElement | null;
  footer: HTMLElement | null;
  examples: HTMLElement[];
};

export function Manual({ article, toc, footer, examples }: Article) {
  const content = useRef<HTMLDivElement>(null);
  const side = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const page = content.current!;
    page.append(article);
    if (toc && toc.children.length > 1) side.current!.append(toc);
    if (footer) page.append(footer);
    return () => {
      article.remove();
      toc?.remove();
      footer?.remove();
    };
  }, [article, toc, footer]);
  return <div className="manual-content flex items-start gap-(--layout-xl) py-(--layout-xxl)">
    <div className="min-w-0 flex-1" ref={content} />
    {examples.map((block, index) => createPortal(
      <div data-code-copy className="absolute right-(--layout-lg) flex h-[1lh] items-center">
        <Button className="[&_svg]:size-(--icon-action)" copy={block.querySelector('code')!.textContent} label="Copy code" />
      </div>, block, String(index),
    ))}
    <div className="sticky top-(--layout-lg) hidden w-52 shrink-0 empty:hidden xl:block" ref={side} />
  </div>;
}
