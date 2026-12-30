import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { OpenSessionContext } from '@/lib/open-session';
import { FileUrlLink, LinkedText, SessionLink, WebLink } from './LinkedText';

export const group = 'Text';

const SESSION = '0f8c1d52-3b7e-4c19-9a64-5d2e7b80c1f3';
const PULL = 'https://github.com/blockether/vis/pull/412';
const LONG = 'https://example.com/guides/install/linux/packages/troubleshooting/missing-libraries?version=2&from=search';
const text = 'type-ui min-w-0 text-white wrap-anywhere';

export default function LinkedTextExample() {
  const [opened, setOpened] = useState('Press a file or a session.');
  const openFile = (path: string, line?: number) => setOpened(`Opened: ${path}${line === undefined ? '' : `, line ${line}`}`);
  return (
    <Example component="LinkedText" summary="Plain text with its web pages, files and sessions as links.">
      <OpenSessionContext.Provider value={(sid) => setOpened(`Opened session: ${sid}`)}>
        <Row label="typed text">
          <p className={text}>
            <LinkedText openPath={openFile} text={`See ${PULL} and file:///srv/app/src/router.ts#L12, then ask vis_session_id#${SESSION} again.`} />
          </p>
        </Row>
        <Row label="web pages">
          <WebLink href={PULL} label={PULL} />
          <WebLink href="https://example.com/guides" label="the guides" />
        </Row>
        <Row label="long page"><p className={text}><WebLink href={LONG} label={LONG} /></p></Row>
        <Row label="files">
          <FileUrlLink path="/srv/app/src/router.ts" line={12} label="router.ts · L12" openPath={openFile} />
          <FileUrlLink path="/srv/app/docs/" label="docs" openPath={openFile} />
        </Row>
        <Row label="cannot open"><span className={text}><FileUrlLink path="/srv/app/notes.md" label="notes.md" openPath={null} /></span></Row>
        <Row label="session"><SessionLink sid={SESSION} label="Fix the session list" /></Row>
      </OpenSessionContext.Provider>
      <p role="status" className="type-ui text-dialog-hint wrap-anywhere">{opened}</p>
    </Example>
  );
}
