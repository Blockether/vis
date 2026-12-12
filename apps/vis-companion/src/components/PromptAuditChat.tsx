import { useCallback, useEffect, useRef, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import type { TranscriptTurn } from '../lib/types';
import { attemptStep } from '../lib/prompt-audit';
import { SessionRootsContext } from '../lib/session-roots';
import { Button } from './ui/button';
import { Spinner } from './ui/spinner';
import { Text } from './ui/text';
import { Textarea } from './ui/textarea';
import { StoredTurnRow } from './TranscriptRows';

/** How long the pane waits for the auditor's answer before it stops asking. */
const FOLLOW_MS = 800;
const FOLLOW_TRIES = 90;

/**
 * The talk pane of the prompt audit. It shows the turns of the auditor session that the
 * popup made (route 5) and sends into it through the normal turn route. Until the turn is stored the pane waits; a stored turn draws with the
 * same rows as the session screen, so there is no second chat here.
 */
export function PromptAuditChat({
  client,
  room,
  root,
  ask,
}: {
  client: GatewayClient;
  /** The auditor session that the popup made with route 5. */
  room: string;
  /** The project root of the audited session, for the paths of the auditor's turns. */
  root?: string;
  /** A part that the person asked about: its text lands in the composer. */
  ask?: { key: string; text: string } | null;
}) {
  const auditor = room;
  const [turns, setTurns] = useState<TranscriptTurn[]>([]);
  const [text, setText] = useState('');
  const [waiting, setWaiting] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const live = useRef(true);
  const asked = useRef<string | undefined>(undefined);

  useEffect(() => {
    live.current = true;
    return () => {
      live.current = false;
    };
  }, []);

  const read = useCallback(
    async (room: string) => {
      const rows = await client.transcript(room, undefined, 12, true);
      if (live.current) setTurns(rows);
      return rows;
    },
    [client],
  );

  useEffect(() => {
    void read(auditor).catch((cause: unknown) => setError((cause as Error).message));
  }, [auditor, read]);

  // A part that the person asked about comes into the composer once, and the pane keeps it.
  useEffect(() => {
    if (!ask || ask.key === asked.current) return;
    asked.current = ask.key;
    setText(`About ${ask.key}\n\n${ask.text.trim().slice(0, 600)}\n\n`);
  }, [ask]);

  /** The pane keeps reading until the turn that it sent is stored. */
  const follow = async (room: string, tid: string) => {
    for (let attempt = 0; attempt < FOLLOW_TRIES; attempt += 1) {
      await new Promise((resolve) => setTimeout(resolve, FOLLOW_MS));
      if (!live.current) return;
      const rows = await read(room);
      const row = rows.find((turn) => turn.turn_id === tid);
      if (row && row.status && row.status !== 'running') return;
    }
  };

  const send = async () => {
    const message = text.trim();
    if (!message || waiting) return;
    setText('');
    setWaiting(true);
    setError(null);
    const problem = await attemptStep(async () => {
      const turn = await client.submitTurn(auditor, message);
      await follow(auditor, turn.turn_id);
    });
    if (!live.current) return;
    setWaiting(false);
    if (problem) setError(`Could not reach the auditor: ${problem}`);
  };

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <div className="min-h-0 flex-1 overflow-y-auto px-3 py-2" role="region" aria-label="Auditor transcript">
        {turns.length === 0 && !waiting && (
          <Text variant="description" className="block py-2">
            Ask the auditor about a part, or what to change first.
          </Text>
        )}
        <SessionRootsContext.Provider value={root ? [root] : []}>
          {turns.map((turn) => (
            <StoredTurnRow
              key={turn.turn_id}
              turn={turn}
              agentName="Auditor"
              settled
              whole
              client={client}
              sid={auditor}
            />
          ))}
        </SessionRootsContext.Provider>
        {waiting && (
          <p className="flex items-center gap-2 py-2 text-ui text-dialog-hint" role="status">
            <Spinner /> Auditor is reading the prompt...
          </p>
        )}
      </div>
      {error && (
        <Text variant="meta" ink="error" className="block px-3 pb-1">
          {error}
        </Text>
      )}
      <div className="flex shrink-0 items-end gap-2 border-t border-edge-strong p-2">
        <Textarea
          aria-label="Message the auditor"
          className="min-h-9 flex-1 py-1.5"
          rows={2}
          value={text}
          placeholder="Ask about the prompt"
          onChange={(event) => setText(event.target.value)}
          onKeyDown={(event) => {
            if (event.key !== 'Enter' || event.shiftKey) return;
            event.preventDefault();
            void send();
          }}
        />
        <Button variant="default" disabled={!text.trim() || waiting} onClick={() => void send()}>
          Ask
        </Button>
      </div>
    </div>
  );
}
