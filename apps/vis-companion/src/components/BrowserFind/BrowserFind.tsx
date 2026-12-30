import { useEffect, useRef, useState, type RefObject } from 'react';
import { Button, CloseButton } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { KeyArrowIcon } from '@/components/Icons/Icons';
import type { PageHandle } from '@/components/DesktopPage/DesktopPage';

type Props = {
  native: RefObject<PageHandle | null>;
  searchFrame(text: string, backwards: boolean, signal: AbortSignal): Promise<string>;
  close(): void;
};

export function BrowserFind({ native, searchFrame, close }: Props) {
  const field = useRef<HTMLInputElement>(null);
  const [result, report] = useState('');
  const pending = useRef<AbortController | null>(null);
  const delay = useRef<number | undefined>(undefined);

  useEffect(() => {
    const page = native.current;
    const input = field.current;
    input?.focus();
    return () => {
      clearTimeout(delay.current);
      pending.current?.abort();
      if (page) void page.perform({ kind: 'stopFind' }).catch(() => {});
      else if (pending.current) void searchFrame('', false, new AbortController().signal).catch(() => {});
    };
  }, [native, searchFrame]);

  function search(backwards: boolean, typing = false) {
    clearTimeout(delay.current);
    const text = field.current?.value.trim() ?? '';
    pending.current?.abort();
    const controller = new AbortController();
    const signal = controller.signal;
    pending.current = controller;
    report('');
    async function run() {
      try {
        const page = native.current;
        let message = '';
        if (page) {
          if (!text) await page.perform({ kind: 'stopFind' });
          else {
            const found = await page.perform({ kind: 'findInPage', text, backwards });
            message = found ? 'Found' : 'No matches';
          }
        } else message = await searchFrame(text, backwards, signal);
        if (!signal.aborted && text) report(message);
      } catch (reason) {
        if (!signal.aborted) report(reason instanceof Error ? reason.message : 'Find is unavailable on this page.');
      }
    }
    if (typing && text) delay.current = window.setTimeout(run, 140);
    else void run();
  }

  return <div className="flex flex-wrap items-center icon-row gap-y-(--layout-xs) edge-start edge-end py-(--layout-xs) border-b border-edge">
    <Input ref={field} type="search" aria-label="Find in page" placeholder="Find in page" className="flex-1" htmlSize={1}
      maxLength={512} autoComplete="off" onChange={() => search(false, true)} onKeyDown={event => {
        if (event.key !== 'Enter' && event.key !== 'Escape') return;
        event.preventDefault();
        event.stopPropagation();
        if (event.key === 'Escape') close();
        else search(event.shiftKey);
      }} />
    <span role="status" className="max-w-full break-words type-ui text-dialog-hint">{result}</span>
    <Button size="icon" variant="ghost" aria-label="Previous match" title="Previous match" onClick={() => search(true)}><KeyArrowIcon direction="up" /></Button>
    <Button size="icon" variant="ghost" aria-label="Next match" title="Next match" onClick={() => search(false)}><KeyArrowIcon direction="down" /></Button>
    <CloseButton aria-label="Close find" onClick={close} />
  </div>;
}
