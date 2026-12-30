import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { Alert } from './Alert';

export const group = 'Feedback';

const levels = ['default', 'success', 'warning', 'destructive'] as const;
const column = 'flex w-full min-w-0 flex-col gap-(--layout-sm)';

export default function AlertExample() {
  const [isShown, setShown] = useState(true);
  return (
    <Example component="Alert" summary="A message that stays in the page.">
      <div className={column}>
        {(['info', ...levels] as const).map((variant) => <Alert key={variant} variant={variant}>This is the {variant} alert.</Alert>)}
        {isShown ? (
          <>
            <Alert dismiss={{ label: 'Dismiss message', onClick: () => setShown(false) }}>You can dismiss this message.</Alert>
            <Alert variant="warning" title="Gateway offline" dismiss={{ label: 'Dismiss warning', onClick: () => setShown(false) }}>
              Changes wait until it returns.
            </Alert>
          </>
        ) : <Button className="self-start" onClick={() => setShown(true)}>Show dismissed</Button>}
      </div>
    </Example>
  );
}
