import { createRoot } from 'react-dom/client';
import { SCENES } from './registry';
import '../index.css';

// `look.html?scene=<name>&state=<state>`: paint one scene, then mark the page ready.
const params = new URLSearchParams(location.search);
const scene = SCENES[params.get('scene') ?? ''];
const root = createRoot(document.getElementById('root')!);
if (!scene) {
  root.render(<pre>{`Scenes: ${Object.keys(SCENES).join(', ')}`}</pre>);
} else {
  (window as { __lookStates?: readonly string[] }).__lookStates = scene.states;
  const state = params.get('state') ?? scene.states[0];
  root.render(scene.render(state, () => { document.body.dataset.lookReady = state; }));
}
