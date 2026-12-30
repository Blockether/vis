import type { ComponentProps } from 'react';
import { Example, Row } from '@/design/Example';
import { RemoveMember } from './RemoveMember';

export const group = 'Spaces';

type Access = ComponentProps<typeof RemoveMember>['access'];

// The control starts again for a new object, so each one lives outside the component.
const guest: Access = { person: 'Guest', human: '3f9a'.repeat(16), role: 'Member', surface: 'Browser', remove: async () => true };
const unnamed: Access = { ...guest, person: null, human: 'b41c'.repeat(16) };
const refused: Access = { ...guest, person: 'Second guest', remove: async () => false };

const states = [
  { label: 'named', access: guest },
  { label: 'no name', access: unnamed },
  { label: 'no answer', access: refused },
  { label: 'folded', access: { ...guest }, collapsible: true },
];

export default function RemoveMemberExample() {
  return (
    <Example component="RemoveMember" summary="Ends the access of one person to this gateway, after a question.">
      {states.map(({ label, ...props }) => (
        <Row key={label} label={label}>
          <div className="w-full min-w-0"><RemoveMember {...props} /></div>
        </Row>
      ))}
    </Example>
  );
}
