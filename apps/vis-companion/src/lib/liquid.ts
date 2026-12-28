import { useLayoutEffect, useRef, type RefObject } from 'react';

/**
 * The liquid of a slider. Its front is a column of points on a string: when the front speeds up
 * or stops, the points stay behind and swing back. Deeper layers follow the same place on softer
 * springs, so a move shows them inside the light. At rest every layer is flat and in one place.
 */

/** Points down the front. */
const POINTS = 13;
const STEP_S = 1 / 240;
/** The farthest a point is drawn from its layer, in px. It nears this softly, so no kink shows. */
const SWING_PX = 11;
/** The hard limit of the string itself. */
const BEND_PX = 24;
/** Front first. A softer spring trails more; a lower damping swings past and back. */
const SPRINGS = [
  { pull: 700, damping: 44 },
  { pull: 190, damping: 13 },
  { pull: 85, damping: 8 },
] as const;
const TENSION = 1100;
const RETURN = 230;
const DRAG = 6.5;
const SLOSH = 0.17;

type Layer = { x: number; speed: number; bend: Float64Array; bendSpeed: Float64Array };
export type Liquid = { layers: Layer[] };

/** A flat liquid with its front at `x` px. */
export function liquidAt(x: number): Liquid {
  return {
    layers: SPRINGS.map(() => ({ x, speed: 0, bend: new Float64Array(POINTS), bendSpeed: new Float64Array(POINTS) })),
  };
}

/** The top of the front swings most, and the foot swings a little the other way. */
const REACH = Array.from({ length: POINTS }, (_, index) => {
  const y = index / (POINTS - 1);
  return 1 - 1.4 * y + 0.4 * Math.sin(Math.PI * y);
});

/** Move the liquid toward `target` px for `seconds`. True while it still moves. */
export function flow({ layers }: Liquid, target: number, seconds: number): boolean {
  let isMoving = false;
  // A page that slept must not replay the time it lost.
  for (let left = Math.min(seconds, 0.05); left > 0; left -= STEP_S) {
    const dt = Math.min(left, STEP_S);
    layers.forEach((layer, depth) => {
      const { pull, damping } = SPRINGS[depth]!;
      const push = pull * (target - layer.x) - damping * layer.speed;
      layer.speed += push * dt;
      layer.x += layer.speed * dt;
      const { bend, bendSpeed } = layer;
      for (let i = 0; i < POINTS; i++) {
        const tension = (bend[Math.max(0, i - 1)]! + bend[Math.min(POINTS - 1, i + 1)]! - 2 * bend[i]!) * TENSION;
        bendSpeed[i]! += (tension - RETURN * bend[i]! - DRAG * bendSpeed[i]! - SLOSH * push * REACH[i]!) * dt;
      }
      for (let i = 0; i < POINTS; i++) {
        bend[i] = Math.max(-BEND_PX, Math.min(BEND_PX, bend[i]! + bendSpeed[i]! * dt));
      }
    });
  }
  for (const { x, speed, bend, bendSpeed } of layers) {
    isMoving ||= Math.abs(target - x) > 0.2 || Math.abs(speed) > 4
      || bend.some((value, index) => Math.abs(value) > 0.2 || Math.abs(bendSpeed[index]!) > 4);
  }
  return isMoving;
}

/** The front of a layer from top to foot, `offset` px from its place, as polygon points. */
function front({ x, bend }: Layer, offset = 0): string[] {
  return Array.from(bend, (value, index) =>
    `${(x + SWING_PX * Math.tanh(value / SWING_PX) + offset).toFixed(2)}px ${((index / (POINTS - 1)) * 100).toFixed(2)}%`);
}

/**
 * Pour the `[data-liquid]` layers of `row` to the share `at` of its width. The styles place a
 * layer at rest, so the hook writes only while the liquid moves, and never with reduced motion.
 */
export function useLiquid(row: RefObject<HTMLElement | null>, at: number) {
  const liquid = useRef<Liquid | null>(null);
  const place = useRef(at);
  const target = useRef(at);
  const frame = useRef(0);
  useLayoutEffect(() => {
    target.current = at;
    const box = row.current;
    if (!box || frame.current || at === place.current) return;
    const width = box.clientWidth;
    if (!width || window.matchMedia?.('(prefers-reduced-motion: reduce)').matches) {
      place.current = at;
      return;
    }
    const parts = [...box.querySelectorAll<HTMLElement>('[data-liquid]')];
    const state = (liquid.current = liquidAt(place.current * width));
    const paint = () => {
      for (const part of parts) {
        const kind = part.dataset.liquid!;
        const layer = state.layers[kind === 'edge' ? 0 : Number(kind)]!;
        part.style.clipPath = kind === 'edge'
          ? `polygon(${[...front(layer, -3), ...front(layer).reverse()].join(',')})`
          : `polygon(0 0,${front(layer).join(',')},0 100%)`;
      }
    };
    let last = performance.now();
    const step = (now: number) => {
      const isMoving = flow(state, target.current * width, Math.max(0, now - last) / 1000);
      last = now;
      if (isMoving) {
        paint();
        frame.current = requestAnimationFrame(step);
        return;
      }
      frame.current = 0;
      place.current = target.current;
      for (const part of parts) part.style.clipPath = '';
    };
    // The styles already stand at the new place: hold the old one until the first frame.
    paint();
    frame.current = requestAnimationFrame(step);
  }, [row, at]);
  useLayoutEffect(() => () => {
    cancelAnimationFrame(frame.current);
    frame.current = 0;
  }, []);
}
