import type { ComponentProps } from 'react';
import { Example, Row } from '@/design/Example';
import { ProjectSharing } from './ProjectSharing';

export const group = 'Spaces';

type Access = ComponentProps<typeof ProjectSharing>['access'];

const done = async () => {};
const closed: Access = { project: 'Companion', person: 'Guest', shared: false, files: false, setFiles: done, share: done, withdraw: done };
const refuse = async () => { throw new Error('No answer'); };
// The control starts again for a new object, so each one lives outside the component.
const shared: Access = { ...closed, project: 'Gateway', shared: true };
const withFiles: Access = { ...shared, project: 'Contract', files: true };
const refused: Access = { ...withFiles, project: 'A project with a long name that does not fit in one line of a phone', setFiles: refuse, withdraw: refuse };

const states = [['private', closed], ['read-only', shared], ['with files', withFiles], ['no answer', refused]] as const;

export default function ProjectSharingExample() {
  return (
    <Example component="ProjectSharing" summary="Lets one person read a project. Files need their own consent.">
      {states.map(([label, access]) => (
        <Row key={label} label={label}>
          <div className="w-full min-w-0"><ProjectSharing access={access} /></div>
        </Row>
      ))}
    </Example>
  );
}
