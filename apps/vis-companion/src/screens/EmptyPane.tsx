import type { ReactNode } from 'react';
import { sessionBarClass } from '../components/session-bar';
import { Text } from '@/components/ui/text';

/**
 * What the desk's transcript column holds while no session is open.
 *
 * The list beside it is the whole answer to "what now": open a row, or press the
 * `+` a project header carries. This pane gives a short cue and offers no second
 * door — a create here would have to ask which project it meant, which is the chooser the list is.
 */
export function EmptyPane({ navigation }: { navigation: ReactNode }) {
  return (
    <section
      aria-label="No session open"
      className="flex h-full min-h-0 min-w-0 flex-1 flex-col transition-[opacity,transform,translate,scale,rotate] duration-(--vis-sheet-duration) starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none"
    >
      <header data-session-header data-tauri-drag-region className={`pane-header-height gap-0 window-top:min-h-(--layout-touch) ${sessionBarClass()}`}>
        {navigation}
        <h1 className="self-center pl-(--layout-lg) first:edge-start type-pane-heading emphasis-heading text-white">Chat</h1>
      </header>
      <div className="grid min-h-0 flex-1 place-items-center px-(--layout-lg) py-(--layout-xxl) text-center">
        <Text as="p" variant="description">Open a session from the list.</Text>
      </div>
    </section>
  );
}
