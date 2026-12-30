import { Example } from '@/design/Example';
import { PanelLoading } from './PanelLoading';

export const group = 'Feedback';

export default function PanelLoadingExample() {
  return (
    <Example component="PanelLoading" summary="The body of a panel while its content loads. The label is for screen readers.">
      <div className="w-full max-w-sm border border-edge"><PanelLoading label="Loading files" /></div>
    </Example>
  );
}
