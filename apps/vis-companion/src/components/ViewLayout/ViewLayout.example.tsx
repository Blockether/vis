import { useState } from 'react';
import { LogIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { ViewCollapsible, ViewFlex, ViewGrid, ViewHeading, ViewParagraph, ViewSection } from './ViewLayout';

export const group = 'Transcript';

const names = ['Types', 'Tests', 'Lint', 'Build'];
const cells = names.map((name) => <div key={name} className="border border-edge px-(--layout-md) py-(--layout-sm) type-ui">{name}</div>);

export default function ViewLayoutExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="ViewLayout" summary="The containers and the text of a view that a tool shows.">
      <Row label="ViewFlex">
        <div className="grid w-full min-w-0 gap-(--layout-lg)">
          <ViewFlex direction="row" is_wrapping gap="sm">{cells}</ViewFlex>
          <ViewFlex direction="row" is_wrapping gap="sm" justify="between">{cells.slice(0, 2)}</ViewFlex>
          <ViewFlex gap="xs">{cells.slice(0, 2)}</ViewFlex>
        </div>
      </Row>
      <Row label="ViewGrid"><div className="w-full min-w-0"><ViewGrid columns={3} min_width="xs" gap="sm">{cells}</ViewGrid></div></Row>
      <Row label="ViewSection">
        <div className="w-full min-w-0">
          <ViewSection label="Checks" description="The checks of the last change" icon={<LogIcon className={iconSize.row} />}>
            <ViewParagraph>All checks pass except one.</ViewParagraph>
          </ViewSection>
        </div>
      </Row>
      <Row label="ViewCollapsible">
        <div className="w-full min-w-0">
          <ViewCollapsible label="Details" description="What the failed check wrote" icon={<LogIcon className={iconSize.row} />} isOpen={isOpen} onToggle={() => setOpen(!isOpen)}>
            <ViewParagraph>The build needs a newer compiler.</ViewParagraph>
          </ViewCollapsible>
        </div>
      </Row>
      <Row label="ViewHeading">
        <div className="grid min-w-0 gap-(--layout-sm)">
          <ViewHeading level={1}>First level</ViewHeading>
          <ViewHeading level={2}>Second level</ViewHeading>
          <ViewHeading>Third level</ViewHeading>
        </div>
      </Row>
      <Row label="ViewParagraph">
        <ViewParagraph>One query now reads all rows, so the list opens at once. The order of the rows stays the same as before.</ViewParagraph>
      </Row>
    </Example>
  );
}
