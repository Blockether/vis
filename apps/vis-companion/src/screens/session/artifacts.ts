import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import {
  artifactsFromIndex, collapseArtifactVersions, collectArtifacts, findArtifactByAttachmentId,
  mergeArtifacts, type SessionArtifact,
} from '../../lib/artifacts';
import type { GatewayClient } from '../../lib/gateway';
import type { SessionParts } from './model';

export function useArtifacts({
  route: { client, sid },
  conversation: { turns },
  historyOffset: { earlierRemaining },
}: Pick<SessionParts, 'route' | 'conversation' | 'historyOffset'>) {
  const [artifactsOpen, setArtifactsOpen] = useState(false);
  const [promptAuditSid, setPromptAuditSid] = useState<string | null>(null);
  // The prompt audit is a developer tool: only a gateway built without a release tag serves it.
  const [devGateway, setDevGateway] = useState(false);
  useEffect(() => {
    const ctrl = new AbortController();
    client.health(ctrl.signal, 60_000)
      .then((health) => { if (!ctrl.signal.aborted) setDevGateway(health?.protocol?.dev === true); })
      .catch(() => {});
    return () => ctrl.abort();
  }, [client]);
  const [linkedAttachmentId, setLinkedAttachmentId] = useState<string | null>(null);
  const [artifactLookup, setArtifactLookup] = useState<{ name: string; fallback?: () => void } | null>(null);
  // Read the full index only for the gallery or an unresolved file link.
  const [indexedArtifacts, setIndexedArtifacts] = useState<SessionArtifact[]>([]);
  const artifactIndex = useRef<{ client: GatewayClient; sid: string; turns: number; rows: SessionArtifact[] } | null>(null);
  useEffect(() => {
    if (!artifactsOpen && !artifactLookup) {
      artifactIndex.current = null;
      return;
    }
    const control = new AbortController();
    const held = artifactIndex.current;
    const read = held?.client === client && held.sid === sid && held.turns === turns.length
      ? Promise.resolve(held.rows)
      : client.sessionArtifacts(sid, control.signal).then(artifactsFromIndex);
    void read.then((rows) => {
      if (control.signal.aborted) return;
      artifactIndex.current = { client, sid, turns: turns.length, rows };
      setIndexedArtifacts(rows);
      if (!artifactLookup) return;
      setArtifactLookup(null);
      const match = rows.find((row) => row.name === artifactLookup.name && row.attachmentId);
      if (match?.attachmentId) {
        setLinkedAttachmentId(match.attachmentId);
        setArtifactsOpen(true);
      } else {
        artifactLookup.fallback?.();
      }
    }).catch(() => {
      if (control.signal.aborted || !artifactLookup) return;
      setArtifactLookup(null);
      artifactLookup.fallback?.();
    });
    return () => control.abort();
  }, [artifactLookup, artifactsOpen, client, sid, turns.length]);
  // Everything this session PRODUCED, flattened out of the turns that made it,
  // then collapsed so a NAME is one artifact with a version history rather than
  // one row per file written. The transcript paints each artifact where it was
  // made, which is right and is also why "show me that chart again" is otherwise
  // a scroll hunt.
  const artifacts = useMemo(
    () =>
      collapseArtifactVersions(
        mergeArtifacts(collectArtifacts(turns, earlierRemaining), indexedArtifacts),
      ),
    [turns, earlierRemaining, indexedArtifacts],
  );
  const linkedArtifact = useMemo(
    () => (linkedAttachmentId ? findArtifactByAttachmentId(artifacts, linkedAttachmentId) : null),
    [artifacts, linkedAttachmentId],
  );
  const openLinkedArtifact = useCallback((attachmentId: string) => {
    setLinkedAttachmentId(attachmentId);
    setArtifactsOpen(true);
  }, []);
  // Keep the provider stable while the byte-free index fills in; a link reads
  // the latest name map when pressed rather than remounting the transcript.
  const artifactLinks = useMemo(
    () => ({
      byName: new Map<string, string>(),
      open: openLinkedArtifact,
      openByName: (name: string, fallback?: () => void) => setArtifactLookup({ name, fallback }),
    }),
    [openLinkedArtifact],
  );
  useLayoutEffect(() => {
    artifactLinks.byName.clear();
    for (const artifact of artifacts) {
      if (artifact.attachmentId) artifactLinks.byName.set(artifact.name, artifact.attachmentId);
    }
  }, [artifacts, artifactLinks]);
  const closeArtifacts = useCallback(() => {
    setArtifactsOpen(false);
    setLinkedAttachmentId(null);
  }, []);

  return {
    artifactsOpen, setArtifactsOpen, promptAuditSid, setPromptAuditSid, devGateway, setLinkedAttachmentId,
    artifacts, linkedArtifact, openLinkedArtifact, artifactLinks, closeArtifacts,
  };
}
