import { LogIcon } from '@/components/Icons/Icons';
import { ViewParagraph } from '@/components/ViewParagraph/ViewParagraph';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { ViewSection } from './ViewSection';

export const group = 'Transcript';

export default function ViewSectionExample() {
  return (
    <Example component="ViewSection" summary="A named part of a view.">
      <div className="w-full min-w-0">
        <ViewSection label="Checks" description="The checks of the last change" icon={<LogIcon className={iconSize.row} />}>
          <ViewParagraph>All checks pass except one.</ViewParagraph>
        </ViewSection>
      </div>
    </Example>
  );
}
