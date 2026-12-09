import { useEffect, useState } from "react";

import type { GatewayClient } from "../lib/gateway";
import { canOpenOnHost } from "../lib/host";
import type { FileOpener } from "../lib/types";
import { ArrowOutIcon, ChevronIcon } from "./icons";
import { Button } from "@/components/ui/button";
import { DropdownMenu } from "@/components/ui/dropdown-menu";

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
function useOpeners(client: GatewayClient, sid: string): FileOpener[] | null {
  const [openers, setOpeners] = useState<FileOpener[] | null>(null);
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
  line,
  onFailure,
}: {
  client: GatewayClient;
  sid: string;
  path: string;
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

  const open = (opener: FileOpener) => {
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
    <div className="flex items-stretch self-stretch">
      <Button
        variant="band"
        size="icon"
        title={`Open in ${chosen.label}`}
        aria-label={`Open in ${chosen.label}`}
        disabled={isOpening}
        onClick={() => open(chosen)}
      >
        <ArrowOutIcon />
      </Button>
      <DropdownMenu
        variant="band"
        label="Open in"
        icon={<ChevronIcon open className="size-3" />}
        disabled={isOpening}
        items={openers.map((opener) => ({
          id: opener.id,
          label: opener.label,
          checked: opener.id === chosen.id,
        }))}
        onSelect={pick}
      />
    </div>
  );
}
