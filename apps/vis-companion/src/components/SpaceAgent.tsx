import { useCallback, useRef, useState, type FormEvent } from 'react';
import { isSpaceAgentQuestion, type SpaceAgentFileReader } from '../lib/space-agent';
import type { SpaceAgentEntry, SpaceAgentFile } from '../lib/wire.generated';
import { AttachmentFileActions } from './AttachmentFileActions';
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

export type SpaceAgentHistoryEntry = SpaceAgentEntry & { kind: 'agent' };

export interface SpaceAgentPort {
  // Resolve only after acceptance. Rejection means the UI cannot confirm the outcome.
  ask: (request: SpaceAgentAsk) => Promise<void>;
}

interface SpaceAgentMemberProps {
  role: 'member';
  port: SpaceAgentPort;
  fileRequired: boolean;
  sent: boolean;
  // An already-reviewed file offered for explicit inclusion, not an automatic attachment.
  file?: { scope: string; message: number; label: string };
}

export type SpaceAgentProps = {
  context: SpaceAgentScope & { agentLabel?: string };
  history?: { scope: string; entries: readonly SpaceAgentHistoryEntry[]; readFile?: SpaceAgentFileReader };
} & (SpaceAgentMemberProps | { role: 'owner' });

type ActionStatus = 'pending' | 'accepted' | 'unknown';

const bodyClass = 'whitespace-break-spaces [overflow-wrap:anywhere]';

function isMessageId(id: number) {
  return Number.isSafeInteger(id) && id > 0;
}

export function SpaceAgent(props: SpaceAgentProps) {
  const { scope, space, agent, audience } = props.context;
  return <ScopedSpaceAgent key={JSON.stringify([scope, space, agent, audience])} {...props} />;
}

function ScopedSpaceAgent(props: SpaceAgentProps) {
  const { context: { scope, agent, agentLabel }, history } = props;
  const publishedHistory = history?.scope === scope
    ? history.entries.filter(entry => entry.kind === 'agent' && entry.agent === agent && isMessageId(entry.id))
    : [];

  return (
    <section aria-label="Space agent">
      <p>Target: {agentLabel || 'Agent'}</p>
      {props.role === 'member' && <MemberQuestion {...props} />}
      {publishedHistory.length > 0 && (
        <ol aria-label="Published agent history">
          {publishedHistory.map(entry => (
            <li key={entry.id}>
              <strong>Published agent reply</strong>
              <p className={bodyClass}>{entry.body}</p>
              {entry.files && (
                <ul aria-label="Reply attachments">
                  {entry.files.map((file, index) => (
                    <PublishedFile key={file.name} message={entry.id} index={index} file={file} readFile={history?.readFile} />
                  ))}
                </ul>
              )}
            </li>
          ))}
        </ol>
      )}
    </section>
  );
}

function PublishedFile({ message, index, file, readFile }: {
  message: number;
  index: number;
  file: SpaceAgentFile;
  readFile?: SpaceAgentFileReader;
}) {
  const read = useCallback((signal: AbortSignal) => {
    if (!readFile) return Promise.reject(new Error('Attachment read is unavailable.'));
    return readFile(message, index, file, signal);
  }, [message, index, file, readFile]);
  const details = <span><bdi>{file.media_type}</bdi> · {file.size} {file.size === 1 ? 'byte' : 'bytes'}</span>;
  return (
    <li className={bodyClass}>
      {readFile ? (
        <AttachmentFileActions name={file.name} mediaType={file.media_type} size={file.size} read={read}>
          {details}
        </AttachmentFileActions>
      ) : <><bdi>{file.name}</bdi> · {details}</>}
    </li>
  );
}

function MemberQuestion({ context, port, file, fileRequired, sent }: SpaceAgentMemberProps & Pick<SpaceAgentProps, 'context'>) {
  const { scope, space, agent, audience } = context;
  const offeredFile = file?.scope === scope && isMessageId(file.message) ? file : undefined;
  const [addressing, setAddressing] = useState(false);
  const [askStatus, setAskStatus] = useState<ActionStatus>();
  const askLock = useRef(false);

  async function ask(question: string, message: number | undefined) {
    if (sent || askLock.current || !isSpaceAgentQuestion(question) ||
        (message !== undefined && message !== offeredFile?.message) ||
        (fileRequired && message === undefined)) return;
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

  return (
    <>
      {addressing ? (
        <AskForm
          key={offeredFile && JSON.stringify([offeredFile.message, offeredFile.label])}
          audience={audience}
          file={offeredFile}
          locked={sent || askStatus === 'pending' || askStatus === 'unknown'}
          fileRequired={fileRequired}
          onAsk={ask}
          onCancel={() => { if (!askLock.current) setAddressing(false); }}
        />
      ) : (
        <Button type="button" disabled={sent || askStatus === 'accepted'} onClick={() => {
          askLock.current = false;
          setAskStatus(undefined);
          setAddressing(true);
        }}>Address agent</Button>
      )}
      {askStatus === 'pending' && <p role="status">Sending question…</p>}
      {askStatus === 'accepted' && <p role="status">Question accepted.</p>}
      {askStatus === 'unknown' && <p role="status">Question outcome not confirmed. Check its status before trying again.</p>}
    </>
  );
}

function AskForm({ audience, file, locked, fileRequired, onAsk, onCancel }: {
  audience: readonly AudienceMember[];
  file: SpaceAgentMemberProps['file'];
  locked: boolean;
  fileRequired: boolean;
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
