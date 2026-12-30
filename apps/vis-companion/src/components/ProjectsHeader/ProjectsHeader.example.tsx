import { useState } from 'react';
import { MachineProjectsButton } from '@/components/MachineSwitcher/MachineSwitcher';
import { Example } from '@/design/Example';
import { ProjectsHeader } from './ProjectsHeader';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function ProjectsHeaderExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="ProjectsHeader" summary="The heading over the projects. It opens or folds all of them.">
      <div className={frame}>
        <ProjectsHeader onFoldAll={setOpen}><MachineProjectsButton machine="tower" onPress={() => setOpen(true)} /></ProjectsHeader>
        <p className="px-(--layout-gutter) py-(--layout-sm) type-ui text-dialog-hint">{isOpen ? 'All projects are open.' : 'All projects are closed.'}</p>
      </div>
    </Example>
  );
}
