import { useState } from 'react';
import { Example } from '@/design/Example';
import type { EnrollmentPrompt } from '@/lib/enrollment';
import { Enrollment } from './Enrollment';

export const group = 'Spaces';

const hour = 3_600_000;
const returnCode = `vis://applicant#${'3f9a'.repeat(16)}`;

/** An invitation that answers by itself. Nothing leaves the page. */
function invitation(fields: Partial<EnrollmentPrompt> = {}): EnrollmentPrompt {
  return {
    mode: 'person', inviter: 'Studio owner', machine: 'Studio', expiresAt: Date.now() + hour,
    dismiss: () => {}, pendingQr: () => returnCode, join: async () => true, ...fields,
  };
}

/** Close starts the same invitation again. */
function Invite({ fields }: { fields?: Partial<EnrollmentPrompt> }) {
  const [prompt, setPrompt] = useState(() => invitation(fields));
  return (
    <div className="min-w-0 border border-edge p-(--layout-gutter)">
      <Enrollment prompt={prompt} onClose={() => setPrompt(invitation(fields))} />
    </div>
  );
}

export default function EnrollmentExample() {
  return (
    <Example component="Enrollment" summary="An invitation to a machine. A person joins, then shows the code to the inviter.">
      <div className="grid w-full items-start gap-(--layout-lg) @md/preview:grid-cols-2">
        <Invite fields={{ displayName: '' }} />
        <Invite fields={{ existingIdentity: true, uncertainJoin: true }} />
        <Invite fields={{ existingIdentity: true, machine: 'Studio that does not answer', join: async () => false }} />
        <Invite fields={{ expiresAt: 0 }} />
      </div>
    </Example>
  );
}
