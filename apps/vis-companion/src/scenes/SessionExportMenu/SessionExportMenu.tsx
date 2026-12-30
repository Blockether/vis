import { useEffect, useRef, type ReactNode } from 'react';
import { type MenuPosition } from '@/lib/anchored-menu';
import type { GatewayClient } from '@/lib/gateway';
import { SESSION_EXPORT_FORMATS, type ExportWay, type ExportedSession, type SessionExportFormat } from '@/lib/session-export';
import { DownloadIcon, ShareIcon } from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuBack, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';

/** An export that the gateway made, and that waits for the way to keep it. */
export type MadeExport = { session: ExportedSession; format: SessionExportFormat; blob: Blob; ways: ExportWay[] };

/** What each way to keep an export does, as the hint of its row. */
const WAY_HINTS: Record<ExportWay, string> = {
  Save: 'In Downloads/Vis Artifacts',
  Download: 'To the downloads of this browser',
  Share: 'To another app or another device',
};

/** One choice of the export, as a menu under the control that opened it. */
function ChoiceMenu({
  label,
  heading,
  at,
  onDismiss,
  onBack,
  children,
}: {
  label: string;
  heading: string;
  at: MenuPosition;
  onDismiss: () => void;
  onBack?: () => void;
  children: ReactNode;
}) {
  const choices = useRef<HTMLDivElement>(null);
  useEffect(() => {
    choices.current?.querySelector('button')?.focus();
  }, []);
  // Escape belongs to the open menu. The session screen under it reads Escape as "stop the
  // turn", so the menu takes the key before that listener gets it.
  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      onDismiss();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [onDismiss]);
  return (
    <DropdownMenu open onOpenChange={onDismiss}><DropdownMenuContent label={label} at={at}>
      {onBack ? <DropdownMenuBack onSelect={onBack} /> : (
        <DropdownMenuLabel closeLabel={`Close ${label}`} onClose={onDismiss}>
          {heading}
        </DropdownMenuLabel>
      )}
      <div ref={choices} className="[&>*:last-child]:border-b-0">
        {children}
      </div>
    </DropdownMenuContent></DropdownMenu>
  );
}

/** The formats of a session export, as one menu under the control that opened it. */
export function SessionExportMenu({
  title,
  at,
  onPick,
  onDismiss,
  onBack,
}: {
  /** The title of the session that the menu exports. */
  title: string;
  at: MenuPosition;
  onPick: (format: SessionExportFormat) => void;
  onDismiss: () => void;
  onBack?: () => void;
}) {
  const name = title.trim() || 'this session';
  return (
    <ChoiceMenu label={`Export ${name}`} heading="Export as…" onBack={onBack} at={at} onDismiss={onDismiss}>
      {SESSION_EXPORT_FORMATS.map((format) => (
        <DropdownMenuItem
          key={format.id}
          title={format.title}
          hint={format.hint}
          icon={<DownloadIcon className="size-(--icon-row)" />}
          onSelect={() => onPick(format.id)}
        />
      ))}
    </ChoiceMenu>
  );
}

export function ExportChoices({ made, asked, drop, close, onKeep, onPick }: {
  made: (MadeExport & { at: MenuPosition }) | null;
  asked: { client: GatewayClient; session: ExportedSession; at: MenuPosition; onBack?: () => void } | null;
  drop: () => void;
  close: () => void;
  onKeep: (made: MadeExport, way: ExportWay) => void;
  onPick: (client: GatewayClient, session: ExportedSession, format: SessionExportFormat, at: MenuPosition) => void;
}) {
  return made ? (
    <ChoiceMenu label="Keep the export" heading="The export is ready" at={made.at} onDismiss={drop}>
      {made.ways.map((way) => (
        <DropdownMenuItem
          key={way}
          title={way}
          hint={WAY_HINTS[way]}
          icon={way === 'Share' ? <ShareIcon className="size-(--icon-row)" /> : <DownloadIcon className="size-(--icon-row)" />}
          onSelect={() => {
            drop();
            onKeep(made, way);
          }}
        />
      ))}
    </ChoiceMenu>
  ) : asked ? (
    <SessionExportMenu
      title={asked.session.title}
      at={asked.at}
      onDismiss={close}
      onBack={asked.onBack && (() => {
        close();
        asked.onBack?.();
      })}
      onPick={(format) => {
        close();
        onPick(asked.client, asked.session, format, asked.at);
      }}
    />
  ) : null;
}
