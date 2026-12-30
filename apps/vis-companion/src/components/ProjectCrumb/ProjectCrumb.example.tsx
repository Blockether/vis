import { useState } from 'react';
import { Example } from '@/design/Example';
import { ProjectCrumb } from './ProjectCrumb';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';
const projects = [{ name: 'companion', hasNews: true }, { name: 'gateway', hasNews: false }];

export default function ProjectCrumbExample() {
  const [open, setOpen] = useState<string | null>('companion');
  return (
    <Example component="ProjectCrumb" summary="The name of a project. It folds the sessions of the project.">
      <div className={frame}>
        {projects.map(({ name, hasNews }) => (
          <div key={name} className="flex">
            <ProjectCrumb name={name} hasNews={hasNews} disclosure={{ isOpen: open === name, onToggle: () => setOpen(open === name ? null : name), label: `Sessions of ${name}` }} />
          </div>
        ))}
        <div className="flex"><ProjectCrumb name="without sessions" hasNews={false} disclosure={null} /></div>
      </div>
    </Example>
  );
}
