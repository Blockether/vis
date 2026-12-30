import { useState } from 'react';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { Example, Row } from '@/design/Example';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { Visualization, VisualizationPreview } from './Visualization';

export const group = 'Canvas';

const url = 'data:text/html;charset=utf-8,' + encodeURIComponent(`
<section data-variant="List">
  <h3>Release checklist</h3>
  <ul><li>Build the app</li><li>Run the checks</li><li class="done">Write the notes (finished)</li></ul>
</section>
<section data-variant="Table">
  <h3>Release checklist</h3>
  <table><tr><td>Build the app</td><td>open</td></tr><tr><td>Run the checks</td><td>open</td></tr></table>
</section>
<script>
  const list = document.querySelector('[data-variant=List]');
  const look = { size: 16, done: true };
  const tweak = new Tweak({ container: list, onChange() {
    list.style.fontSize = look.size + 'px';
    list.querySelector('.done').hidden = !look.done;
  } });
  tweak.addSlider(look, 'size', { label: 'Text size', min: 12, max: 24, unit: 'px' });
  tweak.addToggle(look, 'done', { label: 'Show finished' });
</script>`);

export default function VisualizationExample() {
  const [prompt, setPrompt] = useState('');
  const [failed, setFailed] = useState(true);
  const [isFull, setFull] = useState(false);
  const close = () => setFull(false);
  return (
    <Example component="Visualization" summary="A page that an agent wrote, in a closed frame with its variants and settings.">
      <Row label="default">
        <VisualizationPrompt.Provider value={(_text, label) => setPrompt(label)}>
          <div className="w-full border border-edge"><Visualization name="Release checklist" url={url} expand={() => setFull(true)} /></div>
        </VisualizationPrompt.Provider>
        {prompt && <span role="status" className="type-ui text-dialog-hint">Added to the prompt: {prompt}</span>}
      </Row>
      <Row label="loading">
        <div className="h-24 w-full overflow-hidden border border-edge"><Visualization name="Loading" url={null} /></div>
      </Row>
      <Row label="error, then retry">
        <div className="w-full border border-edge">
          <VisualizationPreview source="checklist.visualize.html" url={failed ? null : url} failed={failed}
            retry={() => setFailed(false)} open={() => setFull(true)} />
        </div>
      </Row>
      {isFull && (
        <Dialog variant="screen" onOpenChange={close}>
          <DialogContent title="Release checklist" manageFocus onClose={close}>
            <Visualization name="Release checklist" url={url} fill onClose={close} />
          </DialogContent>
        </Dialog>
      )}
    </Example>
  );
}
