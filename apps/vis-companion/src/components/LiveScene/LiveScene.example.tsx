import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { liveViewFromWire } from '@/lib/live-view';
import { LiveScene } from './LiveScene';

export const group = 'Canvas';

/** A scene takes plain colours, so read them from the theme. */
function sceneAt(turn: number) {
  const palette = getComputedStyle(document.documentElement);
  const color = (role: string) => palette.getPropertyValue('--palette-' + role).trim();
  const node = liveViewFromWire({ id: 'scene', title: 'Scene', seq: turn, nodes: [{
    id: 'shapes', type: 'scene', label: 'Four shapes', width: 16, height: 6, background: color('bg'), tick_ms: 400,
    objects: [
      { id: 'box', mesh: 'box', x: 2.5, y: 3, rx: 25, ry: 35 + 90 * turn, scale: 1.2, color: color('link-fg') },
      { id: 'cone', mesh: 'cone', x: 6, y: 3 + turn % 2, scale: 1.4, color: color('ok') },
      { id: 'sphere', mesh: 'sphere', x: 9.5, y: 3 - turn % 2, scale: 1.2, color: color('err') },
      { id: 'light', mesh: 'octahedron', x: 13, y: 3, ry: 45 * turn, scale: 1.4, color: color('primary'), is_emissive: true },
    ],
  }] })?.nodes[0];
  if (node?.type !== 'scene') throw new Error('Expected a scene');
  return node;
}

export default function LiveSceneExample() {
  const [turn, setTurn] = useState(0);
  const [node, setNode] = useState(() => sceneAt(0));
  function move() {
    setTurn(turn + 1);
    setNode(sceneAt(turn + 1));
  }
  return (
    <Example component="LiveScene" summary="A 3D scene that an agent draws. Each object moves smoothly to its new place.">
      <div className="w-full border border-edge"><LiveScene node={node} /></div>
      <Button variant="outline" onClick={move}>Move the shapes</Button>
    </Example>
  );
}
