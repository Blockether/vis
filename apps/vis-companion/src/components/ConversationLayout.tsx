import type { ReactNode, Ref } from 'react';
import { sessionBarClass } from './session-bar';

// Keep overlays inside their conversation, never over the dock next to it.
export function ConversationLayout({ header, transcript, composer, panel, covered, surfaceRef, label }: {
  header: ReactNode;
  transcript: ReactNode;
  composer?: ReactNode;
  panel?: ReactNode;
  covered?: boolean;
  surfaceRef?: Ref<HTMLElement>;
  label?: string;
}) {
  return (
    <div className="relative flex h-full min-h-0 min-w-0 w-full">
      <section inert={covered} ref={surfaceRef} aria-label={label} data-conversation data-hover-note-bounds
        data-session-surface={surfaceRef ? true : undefined}
        className={`relative flex h-full min-h-0 min-w-0 flex-1 flex-col bg-ink ${surfaceRef ? 'overflow-hidden' : 'overflow-y-auto wrap-anywhere'}`}>
        {header}
        {transcript}
        {composer}
      </section>
      {panel}
    </div>
  );
}

export function ConversationHeader({ navigation, title, actions, children }: {
  navigation?: ReactNode;
  title: ReactNode;
  actions: ReactNode;
  children?: ReactNode;
}) {
  return (
    <header data-session-header data-tauri-drag-region
      className={`z-10 pane-header-height gap-0 window-top:min-h-(--layout-touch) ${sessionBarClass()}`}>
      {navigation}
      <div className="flex min-w-0 flex-1 items-center gap-(--layout-xs) px-(--layout-md) py-(--layout-xs) mouse:py-0">
        {title}
      </div>
      <div className={`edge-end flex min-w-0 shrink items-center gap-(--layout-icon-gap) self-center pl-(--layout-xs) ${navigation ? 'max-w-1/2' : ''}`}>
        {actions}
      </div>
      {children}
    </header>
  );
}
