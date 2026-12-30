import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { Toast } from './Toast';

export const group = 'Feedback';

const levels = ['default', 'success', 'warning', 'destructive'] as const;

export default function ToastExample() {
  const [dismissed, setDismissed] = useState<readonly string[]>([]);
  const isShown = !dismissed.includes('paged');
  const dismiss = (id: string) => setDismissed([...dismissed, id]);
  const [isCounting, setCounting] = useState(false);
  const [index, setIndex] = useState(0);
  const turn = (step: number) => setIndex((index + step + levels.length) % levels.length);
  return (
    <Example component="Toast" summary="A short notice with pages and a time limit.">
      <div className="grid w-full gap-(--layout-md) sm:grid-cols-2">
        {levels.filter((variant) => !dismissed.includes(variant)).map((variant) => (
          <Toast key={variant} variant={variant} title={variant} source="Vis" onDismiss={() => dismiss(variant)}>Notice level: {variant}.</Toast>
        ))}
        {isShown && (
          <Toast variant={levels[index]} onDismiss={() => dismiss('paged')}
            page={{ index, total: levels.length, onPrevious: () => turn(-1), onNext: () => turn(1) }}
            countdown={isCounting ? { durationMs: 8000, remainingMs: 8000 } : undefined}>
            Turn the pages or dismiss this notice.
          </Toast>
        )}
      </div>
      <Button onClick={() => setCounting(!isCounting)} disabled={!isShown}>{isCounting ? 'Hide countdown' : 'Run countdown'}</Button>
      <Button onClick={() => setDismissed([])} disabled={!dismissed.length}>Show dismissed</Button>
    </Example>
  );
}
