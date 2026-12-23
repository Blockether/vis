import { useState } from 'react';
import { Button } from './ui/button';

/** Copies one short-lived code. The code itself never appears on the screen. */
export function CopyButton({ text, children }: { text: string; children: string }) {
  const [result, setResult] = useState<{ text: string; copied: boolean } | null>(null);
  async function copy() {
    try {
      await navigator.clipboard.writeText(text);
      setResult({ text, copied: true });
    } catch {
      setResult({ text, copied: false });
    }
  }
  const shown = result?.text === text ? result : null;
  return <>
    <Button type="button" variant="outline" onClick={() => void copy()}>{children}</Button>
    {shown && (shown.copied ? <output>Copied</output> : <p role="alert">Could not copy. Try again.</p>)}
  </>;
}
