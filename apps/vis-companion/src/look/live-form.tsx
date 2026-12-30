import { fireEvent, screen } from '@testing-library/react';
import { useEffect } from 'react';
import { LivePanel } from '../components/LivePanel';
import { ResizablePanel } from '../components/ConversationPanel';
import { liveViewFromWire } from '../lib/live-view';
import type { ViewOutcome } from '../lib/wire.generated';
import { fakeClient } from './fake-client';
import type { SceneView } from './registry';

const NAMES = { short: 'Registry token', long: 'PACKAGE_REGISTRY_ACCESS_TOKEN_OF_THE_PRODUCTION_DEPLOYMENT' };

const form = (label: string) => liveViewFromWire({
  id: 'form', seq: 0, title: 'Deploy', placement: 'panel', extension: 'deploy',
  nodes: [
    { id: 'name', type: 'plaintext', label: 'Name', value: 'shop' },
    { id: 'token', type: 'password', label, description: 'Read access is enough.' },
    { id: 'note', type: 'multiline', label: 'Note' },
    { id: 'go', type: 'button', label: 'Start', action: 'submit' },
  ],
})!;

/** The gateway refuses each secret of a live view: `refuse_secrets` in `views/operator.rs`. */
const client = (label: string) => fakeClient({
  viewAction: async (_sid, _view, action): Promise<ViewOutcome> =>
    action.action === 'submit' || (action.action === 'change' && action.node_id === 'token')
      ? { is_accepted: false, reason: 'invalid', errors: {
          token: `A live view cannot take the secret of the field "${label}". The extension must ask for it with hitl.ask.`,
        } }
      : { is_accepted: true },
});

/** A form of an extension in the side panel. States: form, change and submit (a refused secret), long (a long name). */
export const LiveFormScene: SceneView = ({ state, ready }) => {
  const label = state === 'long' ? NAMES.long : NAMES.short;
  useEffect(() => {
    let isShown = true;
    void (async () => {
      if (state !== 'form') {
        const token = await screen.findByLabelText(label);
        fireEvent.change(token, { target: { value: 'typed' } });
        if (state === 'submit') fireEvent.click(screen.getByRole('button', { name: 'Start' }));
        else fireEvent.blur(token);
        await screen.findByText(/must ask for it with hitl\.ask/);
      }
      if (isShown) ready();
    })();
    return () => { isShown = false; };
  }, [ready, state, label]);
  const panel = <LivePanel views={[form(label)]} client={client(label)} sid="look" onClose={() => undefined} />;
  return (
    <div className="fixed inset-0 flex justify-end bg-ink text-white">
      {window.innerWidth >= 768 ? <ResizablePanel>{panel}</ResizablePanel> : <div className="min-w-0 flex-1">{panel}</div>}
    </div>
  );
};
