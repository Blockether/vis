import { iconSize } from '@/lib/ui/classes';
import { useEffect, useState } from "react";

import type { GatewayClient } from "@/lib/gateway";
import { canOpenOnHost } from "@/lib/host";
import type { FileOpeners } from '@/lib/wire.generated';
import { AppMark } from "@/components/AppMark/AppMark";
import { ChevronIcon } from "@/components/Icons/Icons";
import { Button } from "@/components/Button/Button";
import { DropdownMenu } from "@/components/DropdownMenu/DropdownMenu";

/**
 * OPEN THE FILE ON THE GATEWAY HOST, IN THE APP THE READER CHOOSES.
 *
 * The gateway lists what its machine has: the file manager, editors, terminals.
 * The button opens the file in the last choice. The arrow beside it picks
 * another, and that one becomes the choice. A phone has no control here: the app
 * would open on a machine that nobody watches.
 */

const CHOICE_KEY = "vis.fileOpener";

function savedChoice(): string | null {
  try {
    return localStorage.getItem(CHOICE_KEY);
  } catch {
    return null;
  }
}

function saveChoice(id: string): void {
  try {
    localStorage.setItem(CHOICE_KEY, id);
  } catch {
    /* private mode: the choice lasts for this view only */
  }
}

/** The openers of the session's gateway host, or `null` while they load. */
function useOpeners(client: GatewayClient, sid: string): FileOpeners['openers'][number][] | null {
  const [openers, setOpeners] = useState<FileOpeners['openers'][number][] | null>(null);
  useEffect(() => {
    const abort = new AbortController();
    client
      .fileOpeners(sid, abort.signal)
      .then((rows) => {
        if (!abort.signal.aborted) setOpeners(rows);
      })
      .catch((cause: unknown) => {
        if (abort.signal.aborted) return;
        console.warn("[vis] file openers", cause);
        setOpeners([]);
      });
    return () => abort.abort();
  }, [client, sid]);
  return openers;
}

export function OpenInMenu({
  client,
  sid,
  path,
  compact = false,
  line,
  onFailure,
}: {
  client: GatewayClient;
  sid: string;
  path: string;
  compact?: boolean;
  line?: number;
  /** Show why the file did not open; `null` clears the last failure. */
  onFailure: (failure: string | null) => void;
}) {
  const isHost = canOpenOnHost();
  const openers = useOpeners(client, sid);
  const [choice, setChoice] = useState(savedChoice);
  const [isOpening, setIsOpening] = useState(false);
  if (!isHost || !openers || openers.length === 0) return null;
  const chosen = openers.find((opener) => opener.id === choice) ?? openers[0];

  const open = (opener: FileOpeners['openers'][number]) => {
    setIsOpening(true);
    onFailure(null);
    void client
      .openPath(sid, path, { editor: opener.id, line })
      .catch((cause: unknown) => onFailure((cause as Error).message))
      .finally(() => setIsOpening(false));
  };
  const pick = (id: string) => {
    const opener = openers.find((row) => row.id === id);
    if (!opener) return;
    saveChoice(id);
    setChoice(id);
    open(opener);
  };

  return (
    // One control: the chosen app opens the file, the arrow picks another.
    // It takes the ink of its bar, so it reads on the panel and on the yellow title band.
    // In a bar of icons the pair stands close, so it reads as one.
    <div className={compact ? "flex items-center gap-(--layout-xs) text-dialog-hint" :
      "flex h-6 shrink-0 items-stretch self-center text-current mouse:h-5"}>
      <Button
        variant={compact ? "ghost" : "plain"}
        size={compact ? "icon" : undefined}
        title={`Open in ${chosen.label}`}
        aria-label={`Open in ${chosen.label}`}
        disabled={isOpening}
        className={compact ? "text-dialog-hint after:w-full" :
          "flex items-center gap-(--layout-compact) px-(--layout-compact) face-app type-badge opacity-[var(--secondary-opacity)] enabled:hover:opacity-100 transition-[background-color,opacity] enabled:hover:bg-current/10 focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--disabled-action-opacity) motion-reduce:transition-none"}
        onClick={() => open(chosen)}
      >
        <AppMark id={chosen.id} />
        {!compact && <span className="truncate">{chosen.label}</span>}
      </Button>
      <DropdownMenu
        variant={compact ? "outline" : "band"}
        label="Open in"
        align="end"
        className={compact ? "narrow-glyph text-dialog-hint after:w-full" :
          "w-6 text-current enabled:hover:text-accent-ink mouse:w-5"}
        icon={<ChevronIcon open className={compact ? iconSize.action : iconSize.mark} />}
        disabled={isOpening}
        items={openers.map((opener) => ({
          id: opener.id,
          label: opener.label,
          icon: <AppMark id={opener.id} />,
          checked: opener.id === chosen.id,
        }))}
        onSelect={pick}
      />
    </div>
  );
}
