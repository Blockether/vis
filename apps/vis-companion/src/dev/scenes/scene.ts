import { createElement } from 'react';
import { createRoot } from 'react-dom/client';
import type { Scene } from './registry';

/** Isolate full-screen examples with their own focus, viewport and portals. */
export async function showScene(scene: Scene, host: HTMLElement, state = scene.states[0]) {
  const view = await scene.load();
  createRoot(host).render(createElement(view, {
    state,
    ready: () => { document.body.dataset.sceneReady = state; },
  }));
}
