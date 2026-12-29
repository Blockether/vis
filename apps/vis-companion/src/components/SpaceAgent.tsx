import { useRef, useState, type FormEvent } from 'react';
import { isSpaceAgentQuestion } from '../lib/space-agent';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Textarea } from './ui/textarea';

type AudienceMember = { id: string; label: string };

export interface SpaceAgentScope {
  // A new revision is required when the login, target or audience changes.
  scope: string;
  space: string;
  agent: string;
  audience: readonly AudienceMember[];
}

export interface SpaceAgentAsk {
  scope: string;
  space: string;
  agent: string;
  question: string;
  message?: number;
}

export interface SpaceAgentReview extends SpaceAgentScope {
  ticket: string;
  body: string;
}

export interface SpaceAgentDecision {
  scope: string;
  space: string;
  ticket: string;
  decision: 'approve' | 'reject';
}

export interface SpaceAgentHistoryEntry {
  kind: 'agent';
  id: number;
  agent: string;
  body: string;
}

export interface SpaceAgentPort {
  // The port validates the current scope and binds each ticket to the exact body and audience.
  // Resolve only after acceptance. Rejection means the UI cannot confirm the outcome.
  ask: (request: SpaceAgentAsk) => Promise<void>;
  decide: (request: SpaceAgentDecision) => Promise<void>;
}

export interface SpaceAgentProps {
  context: SpaceAgentScope & { agentLabel?: string };
  port: SpaceAgentPort;
  access?: { role: 'member'; fileRequired: boolean; sent: boolean } | { role: 'owner'; sent: boolean };
  // An already-reviewed file offered for explicit inclusion, not an automatic attachment.
  file?: { scope: string; message: number; label: string };
  // Supply an owner-only review and approved history for the current scope.
  ownerReview?: SpaceAgentReview;
  history?: { scope: string; entries: readonly SpaceAgentHistoryEntry[] };
}

type ActionStatus = 'pending' | 'accepted' | 'unknown';

const bodyClass = 'whitespace-break-spaces [overflow-wrap:anywhere]';

function isMessageId(id: number) {
  return Number.isSafeInteger(id) && id > 0;
}

export function SpaceAgent(props: SpaceAgentProps) {
  const { scope, space, agent, audience } = props.context;
  return <ScopedSpaceAgent key={JSON.stringify([scope, space, agent, audience])} {...props} />;
}

function ScopedSpaceAgent({ context, port, access, file, ownerReview, history }: SpaceAgentProps) {
  const { scope, space, agent, audience, agentLabel } = context;
  const offeredFile = file?.scope === scope && isMessageId(file.message) ? file : undefined;
  const approvedHistory = history?.scope === scope
    ? history.entries.filter(entry => entry.kind === 'agent' && entry.agent === agent && isMessageId(entry.id))
    : [];
  const [addressing, setAddressing] = useState(false);
  const [askStatus, setAskStatus] = useState<ActionStatus>();
  const askLock = useRef(false);
  const [decisions, setDecisions] = useState<ReadonlyMap<string, ActionStatus>>(() => new Map());
  const decisionLocks = useRef(new Set<string>());
  const review = access?.role !== 'member' && ownerReview && ownerReview.scope === scope && ownerReview.space === space &&
    ownerReview.agent === agent && ownerReview.audience.length === audience.length &&
    ownerReview.audience.every(({ id, label }, index) => id === audience[index]?.id && label === audience[index]?.label) ? ownerReview : undefined;
  const reviewStatus = review && decisions.get(review.ticket);

  async function ask(question: string, message: number | undefined) {
    if (access?.role === 'owner' || access?.sent || askLock.current || !isSpaceAgentQuestion(question) ||
        (message !== undefined && message !== offeredFile?.message) ||
        (access?.fileRequired && message === undefined)) return;
    askLock.current = true;
    setAskStatus('pending');
    try {
      await port.ask({ scope, space, agent, question, ...(message === undefined ? {} : { message }) });
      setAskStatus('accepted');
      setAddressing(false);
    } catch {
      setAskStatus('unknown');
    }
  }

  async function decide(decision: SpaceAgentDecision['decision']) {
    if (!review || access?.sent || decisionLocks.current.has(review.ticket)) return;
    const { ticket } = review;
    decisionLocks.current.add(ticket);
    function mark(status: ActionStatus) {
      setDecisions(previous => new Map(previous).set(ticket, status));
    }
    mark('pending');
    try {
      await port.decide({ scope, space, ticket, decision });
      mark('accepted');
    } catch {
      mark('unknown');
    }
  }

  return (
    <section aria-label="Space agent">
      <p>Target: {agentLabel || 'Agent'}</p>
      {access?.role === 'owner' ? null : addressing ? (
        <AskForm
          key={offeredFile && JSON.stringify([offeredFile.message, offeredFile.label])}
          audience={audience}
          file={offeredFile}
          locked={access?.sent || askStatus === 'pending' || askStatus === 'unknown'}
          fileRequired={access?.fileRequired}
          onAsk={ask}
          onCancel={() => { if (!askLock.current) setAddressing(false); }}
        />
      ) : (
        <Button type="button" disabled={access?.sent || (access?.role === 'member' && askStatus === 'accepted')} onClick={() => {
          askLock.current = false;
          setAskStatus(undefined);
          setAddressing(true);
        }}>Address agent</Button>
      )}
      {askStatus === 'pending' && <p role="status">Sending question…</p>}
      {askStatus === 'accepted' && <p role="status">Question accepted.</p>}
      {askStatus === 'unknown' && <p role="status">Question outcome not confirmed. Check its status before trying again.</p>}

      {review && (
        <section aria-label="Owner review">
          <h3>Review agent reply</h3>
          <Audience labels={review.audience} />
          <div aria-label="Exact reply text" role="group" className={bodyClass}>{review.body}</div>
          <Button type="button" disabled={access?.sent || reviewStatus !== undefined} onClick={() => void decide('approve')}>
            Approve publication
          </Button>
          <Button type="button" disabled={access?.sent || reviewStatus !== undefined} onClick={() => void decide('reject')}>
            Reject reply
          </Button>
          {reviewStatus === 'pending' && <p role="status">Recording decision…</p>}
          {reviewStatus === 'accepted' && <p role="status">Decision accepted.</p>}
          {reviewStatus === 'unknown' && <p role="status">Decision outcome not confirmed. Check its status before trying again.</p>}
        </section>
      )}

      {approvedHistory.length > 0 && (
        <ol aria-label="Approved agent history">
          {approvedHistory.map(entry => (
            <li key={entry.id}>
              <strong>Approved agent reply</strong>
              <p className={bodyClass}>{entry.body}</p>
            </li>
          ))}
        </ol>
      )}
    </section>
  );
}

function AskForm({ audience, file, locked, fileRequired, onAsk, onCancel }: {
  audience: readonly AudienceMember[];
  file: SpaceAgentProps['file'];
  locked: boolean;
  fileRequired?: boolean;
  onAsk: (question: string, message: number | undefined) => Promise<void>;
  onCancel: () => void;
}) {
  const [question, setQuestion] = useState('');
  const [includeFile, setIncludeFile] = useState(false);
  const ready = !locked && isSpaceAgentQuestion(question) && (!fileRequired || (file !== undefined && includeFile));

  function submit(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    if (ready) void onAsk(question, includeFile ? file?.message : undefined);
  }

  return (
    <form aria-label="Address agent" onSubmit={submit}>
      <Audience labels={audience} />
      <label>
        Question for the agent
        <Textarea value={question} disabled={locked} onChange={event => setQuestion(event.target.value)} />
      </label>
      {file && (
        <Checkbox checked={includeFile} disabled={locked} onCheckedChange={setIncludeFile}>
          Include reviewed file: {file.label}
        </Checkbox>
      )}
      <Button type="submit" disabled={!ready}>Send question</Button>
      <Button type="button" disabled={locked} onClick={onCancel}>Cancel</Button>
    </form>
  );
}

function Audience({ labels }: { labels: readonly AudienceMember[] }) {
  return labels.length ? (
    <ul aria-label="Audience">{labels.map(({ id, label }) => <li key={id}><bdi>{label}</bdi></li>)}</ul>
  ) : <p>Audience: none</p>;
}
