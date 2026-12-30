import { useState } from 'react';
import { LogIcon } from '@/components/Icons/Icons';
import { ViewParagraph } from '@/components/ViewParagraph/ViewParagraph';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { ViewCollapsible } from './ViewCollapsible';

export const group = 'Transcript';

export default function ViewCollapsibleExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="ViewCollapsible" summary="A part of a view that folds.">
      <div className="w-full min-w-0">
        <ViewCollapsible label="Details" description="What the failed check wrote" icon={<LogIcon className={iconSize.row} />} isOpen={isOpen} onToggle={() => setOpen(!isOpen)}>
          <ViewParagraph>The build needs a newer compiler.</ViewParagraph>
        </ViewCollapsible>
      </div>
    </Example>
  );
}
