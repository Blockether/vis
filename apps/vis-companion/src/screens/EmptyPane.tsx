import { PANE_BAR } from '../components/SessionHeader';
import { SidebarToggle } from '@/components/ui/button';
import { Text } from '@/components/ui/text';

/**
 * What the desk's transcript column holds while no session is open.
 *
 * The list beside it is the whole answer to "what now": open a row, or press the
 * `+` a project header carries. This pane gives a short cue and offers no second
 * door — a create here would have to ask which project it meant, which is the chooser the list is.
 *
 * Its one control is the list's own toggle, on the leading edge of a band the
 * height of a session's header, so the control stands still when a session opens.
 */
export function EmptyPane({ sidebar }: { sidebar?: { isShown: boolean; onToggle: () => void } }) {
  return (
    <section
      aria-label="No session open"
      className="flex h-full min-h-0 min-w-0 flex-1 flex-col transition-[opacity,transform,translate,scale,rotate] duration-300 starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none"
    >
      {sidebar && (
        <div className={`${PANE_BAR} mouse:pt-0`}>
          <SidebarToggle open={sidebar.isShown} onOpenChange={sidebar.onToggle} />
        </div>
      )}
      <div className="grid min-h-0 flex-1 place-items-center px-4 py-6 text-center">
        <Text as="p" variant="description">Open a session from the list.</Text>
      </div>
    </section>
  );
}
