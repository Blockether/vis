import { useState } from 'react';
import { Button } from '@/components/Button';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Alert } from './Alert';

export const group = 'Feedback';

const messages = {
  Default: ['default', 'Draft ready', 'Review your changes.'],
  Info: ['info', 'Update available', 'Restart to update.'],
  Success: ['success', 'Saved', 'Your changes are live.'],
  Warning: ['warning', 'Gateway offline', 'Changes will sync later.'],
  Error: ['destructive', 'Save failed', 'Try again.'],
} as const;

export default function AlertExample() {
  const tone = useVariants('Default', 'Info', 'Success', 'Warning', 'Error');
  const [title, setTitle] = useState(true);
  const [dismissible, setDismissible] = useState(true);
  const [shown, setShown] = useState(true);
  const [variant, heading, body] = messages[tone.selected];
  return (
    <Example component="Alert" summary="Choose a message tone, add a title or allow dismissal."
      variants={{ ...tone, onSelect: id => { tone.onSelect(id); setShown(true); } }}>
      <Preview controls={<>
        <Checkbox checked={title} onCheckedChange={setTitle}>Title</Checkbox>
        <Checkbox checked={dismissible} onCheckedChange={setDismissible}>Dismissible</Checkbox>
      </>}>
        {shown ? (
          <Alert variant={variant} className="w-full" title={title ? heading : undefined}
            dismiss={dismissible ? { label: 'Dismiss message', onClick: () => setShown(false) } : undefined}>
            {body}
          </Alert>
        ) : <Button onClick={() => setShown(true)}>Show message</Button>}
      </Preview>
    </Example>
  );
}
