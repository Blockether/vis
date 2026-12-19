import { createElement } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { SCENES, type SceneView } from './registry';
import { DEFAULT_THEME } from '../lib/themes.generated';
import '../index.css';

// `look.html?scene=<name>&state=<state>&theme=<theme>` paints one scene state, then marks
// the page ready. `npm run look` loads a scene once with `state=__list` and then switches
// states with `window.__lookShow(state, theme)`: no reload, so modules load once.
type LookWindow = Window & {
  __lookScenes?: readonly string[];
  __lookStates?: readonly string[];
  __lookShow?: (state: string, theme: string) => Promise<void>;
};
const look = window as LookWindow;
const params = new URLSearchParams(location.search);
const theme = params.get('theme') || DEFAULT_THEME.id;
document.documentElement.dataset.theme = theme;
const scene = SCENES[params.get('scene') ?? ''];
const host = document.getElementById('root')!;
look.__lookScenes = Object.keys(SCENES);

type Attributes = Map<string, string>;
const attributes = (element: Element): Attributes => new Map([...element.attributes].map((a) => [a.name, a.value]));
/** Put back the attributes an element had before a scene: menus lock the body, for example. */
function restoreAttributes(element: Element, saved: Attributes) {
  for (const { name } of [...element.attributes]) if (!saved.has(name)) element.removeAttribute(name);
  for (const [name, value] of saved) if (element.getAttribute(name) !== value) element.setAttribute(name, value);
}

if (!scene) {
  createRoot(host).render(<pre>{`Scenes: ${Object.keys(SCENES).join(', ')}`}</pre>);
} else {
  look.__lookStates = scene.states;
  const view: SceneView = await scene.load();
  // What the page holds before any state. A switch removes everything a state added:
  // harness roots and menus on the body, style layers in the head, a fake `fetch`.
  const bodyNodes = new Set(document.body.childNodes);
  const headNodes = new Set(document.head.childNodes);
  const bodyAttributes = attributes(document.body);
  const htmlAttributes = attributes(document.documentElement);
  const realFetch = globalThis.fetch;
  let root: Root | null = null;
  let shown = 0;
  const reset = async () => {
    root?.unmount();
    root = null;
    const strays = [...document.body.childNodes].filter((node) => !bodyNodes.has(node));
    // Harness scenes mount through Testing Library; unmount those roots before their nodes go.
    if (strays.length > 0) (await import('@testing-library/react')).cleanup();
    for (const node of [...document.body.childNodes]) if (!bodyNodes.has(node)) node.remove();
    // Vite adds a style tag for each CSS module it loads: those stay.
    for (const node of [...document.head.childNodes]) {
      if (!headNodes.has(node) && !(node instanceof HTMLStyleElement && node.dataset.viteDevId)) node.remove();
    }
    restoreAttributes(document.body, bodyAttributes);
    restoreAttributes(document.documentElement, htmlAttributes);
    globalThis.fetch = realFetch;
    (document.activeElement as HTMLElement | null)?.blur?.();
    window.scrollTo(0, 0);
  };
  look.__lookShow = async (state, theme) => {
    const turn = ++shown;
    await reset();
    document.documentElement.dataset.theme = theme;
    root = createRoot(host);
    // A fresh key remounts the scene: scenes set themselves up once, on mount.
    root.render(
      createElement(view, {
        key: turn,
        state,
        ready: () => {
          if (turn === shown) document.body.dataset.lookReady = state;
        },
      }),
    );
  };
  const state = params.get('state') ?? scene.states[0];
  if (state !== '__list') await look.__lookShow(state, theme);
}
