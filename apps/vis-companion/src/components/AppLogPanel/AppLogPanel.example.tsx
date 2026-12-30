import { Example, Row } from '@/design/Example';
import { APP_LOG } from '@/test-data/app-log';
import { AppLogPanel } from './AppLogPanel';

export const group = 'Feedback';

const frame = 'w-full min-w-0 border border-edge-strong';

export default function AppLogPanelExample() {
  return (
    <Example component="AppLogPanel" summary="The debug log of an app, with a filter for each level.">
      <Row label="in a transcript"><div className={frame}><AppLogPanel log={APP_LOG} title="Sales report" isPane={false} /></div></Row>
      <Row label="in a pane"><div className={`flex h-96 flex-col ${frame}`}><AppLogPanel log={APP_LOG} title="Release check" isPane /></div></Row>
    </Example>
  );
}
