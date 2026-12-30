import { useState, type ReactNode } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { ErrorBoundary, ErrorFallback } from './ErrorBoundary';

export const group = 'Feedback';

function Broken(): ReactNode {
  throw new Error('Cannot read the size of the chart');
}

/** The error screen takes the whole window, as in the app. */
const onScreen = (content: ReactNode) => createPortal(<div className="fixed inset-0 z-50 overflow-auto">{content}</div>, document.body);

export default function ErrorBoundaryExample() {
  const [shown, setShown] = useState<'boundary' | 'fallback'>();
  return (
    <Example component="ErrorBoundary" summary="Catches an error of the screen and offers a reload.">
      <Row label="no error">
        <ErrorBoundary><p className="type-ui">This part draws normally.</p></ErrorBoundary>
      </Row>
      <Row label="ErrorBoundary">
        <Button variant="danger" onClick={() => setShown('boundary')}>Break the screen</Button>
        <span className="type-ui text-dialog-hint">Reload loads this page again.</span>
      </Row>
      <Row label="ErrorFallback"><Button variant="outline" onClick={() => setShown('fallback')}>Show the error screen</Button></Row>
      {shown === 'boundary' && onScreen(<ErrorBoundary><Broken /></ErrorBoundary>)}
      {shown === 'fallback' && onScreen(
        <ErrorFallback message="Request failed: the gateway closed the connection" onReload={() => setShown(undefined)} />,
      )}
    </Example>
  );
}
