import type { RuntimeQuestion } from './session-runtime-picker';
import { Button, DialogFrame, Modal } from './ui';

/** The runtime question of `useSessionRuntimePicker`, while one is open. */
export function SessionRuntimePicker({
  question,
  within = 'app',
}: {
  question: RuntimeQuestion | null;
  within?: 'app' | 'session';
}) {
  if (!question) return null;
  const close = () => question.finish(null);
  return (
    <Modal onDismiss={close} size="fit" within={within}>
      <DialogFrame title="Choose a session runtime" onClose={close} manageFocus>
        <div className="flex flex-col gap-2 p-3">
          {question.options.map((runtime) => (
            <Button key={runtime.id} onClick={() => question.finish({ runtimeId: runtime.id })}>
              {runtime.display_name}
            </Button>
          ))}
        </div>
      </DialogFrame>
    </Modal>
  );
}
