import { createRoot } from 'react-dom/client';
import { normalizeThemePref } from '../lib/storage';
import { followSystemTheme, paintThemePref } from '../lib/theme';
import { SCENES } from '../look/registry';
import '../index.css';

const params = new URLSearchParams(location.search);
const theme = normalizeThemePref(params.get('theme'));
paintThemePref(theme);
followSystemTheme();
const host = document.getElementById('root')!;
const scene = params.get('scene');
if (scene) {
  const { showScene } = await import('../look/scene');
  const available = import.meta.env.MODE === 'layout'
    ? { ...SCENES, ...(await import('../look/layout-fixtures')).fixtures }
    : SCENES;
  if (!Object.hasOwn(available, scene)) throw new Error('Unknown scene ' + scene);
  const view = available[scene];
  const state = params.get('state') ?? view.states[0];
  if (!view.states.includes(state)) throw new Error('Unknown state ' + state);
  await showScene(view, host, state);
} else {
  const { Design } = await import('./Design');
  createRoot(host).render(<Design initial={theme} />);
}
