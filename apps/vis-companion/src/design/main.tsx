import { createRoot } from 'react-dom/client';
import { DEFAULT_THEME, THEMES } from '../lib/themes.generated';
import { SCENES } from '../look/registry';
import '../index.css';

const params = new URLSearchParams(location.search);
const theme = THEMES.find(item => item.id === params.get('theme')) ?? DEFAULT_THEME;
document.documentElement.dataset.theme = theme.id;
const host = document.getElementById('root')!;
const scene = params.get('scene');
if (scene) {
  const { showScene } = await import('../look/scene');
  if (!Object.hasOwn(SCENES, scene)) throw new Error('Unknown scene ' + scene);
  await showScene(SCENES[scene], host, params.get('state') ?? undefined);
} else {
  const { Design } = await import('./Design');
  createRoot(host).render(<Design initial={theme} />);
}
