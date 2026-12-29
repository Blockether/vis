/**
 * Fixed page sizes for the browser panel.
 *
 * A preset sets the layout size and the User-Agent header only. The engine stays that of the host.
 * Touch, pixel ratio, safe areas, browser bars and client hints do not change by themselves.
 * Sizes are the full portrait screen. The page area in a real mobile browser is shorter.
 */
export type BrowserViewport = {
  /** Unique, and shown as the name. */
  id: string;
  /** CSS pixels. */
  width: number;
  /** CSS pixels. */
  height: number;
  agent: 'desktop' | 'iphone' | 'ipad' | 'android';
};

export const viewports: readonly BrowserViewport[] = [
  { id: 'iPhone SE', width: 375, height: 667, agent: 'iphone' },
  { id: 'iPhone 13 mini', width: 375, height: 812, agent: 'iphone' },
  { id: 'iPhone 15 Pro', width: 393, height: 852, agent: 'iphone' },
  { id: 'iPhone 16 Pro', width: 402, height: 874, agent: 'iphone' },
  { id: 'iPhone 16 Pro Max', width: 440, height: 956, agent: 'iphone' },
  { id: 'Galaxy S24', width: 360, height: 780, agent: 'android' },
  { id: 'Pixel 8', width: 412, height: 915, agent: 'android' },
  { id: 'iPad mini', width: 744, height: 1133, agent: 'ipad' },
  { id: 'iPad Air 11"', width: 820, height: 1180, agent: 'ipad' },
  { id: 'iPad Pro 13"', width: 1032, height: 1376, agent: 'ipad' },
  { id: 'Desktop 1280', width: 1280, height: 720, agent: 'desktop' },
  { id: 'Desktop 1366', width: 1366, height: 768, agent: 'desktop' },
  { id: 'Desktop 1440', width: 1440, height: 900, agent: 'desktop' },
  { id: 'Desktop 1920', width: 1920, height: 1080, agent: 'desktop' },
  { id: 'Desktop 2560', width: 2560, height: 1440, agent: 'desktop' },
];

/**
 * The displayed size of a device inside the panel. One scale serves both axes, so the page keeps
 * its shape. It never grows past its real size. A panel without room gives zero.
 * The sizes are not rounded, so that they match the scale exactly.
 */
export function fitViewport(
  outerWidth: number,
  outerHeight: number,
  device: BrowserViewport,
): { width: number; height: number; scale: number } {
  const scale = Math.max(0, Math.min(1, outerWidth / device.width, outerHeight / device.height));
  return { width: device.width * scale, height: device.height * scale, scale };
}

/** The User-Agent to send for a device. Null keeps the default of the engine. */
export function userAgentFor(device: BrowserViewport | null): string | null {
  switch (device?.agent) {
    case 'iphone':
      return 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_6 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.6 Mobile/15E148 Safari/604.1';
    case 'ipad':
      // The mobile-site form. Safari on an iPad says Macintosh by default, which hides the tablet.
      return 'Mozilla/5.0 (iPad; CPU OS 18_6 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.6 Mobile/15E148 Safari/604.1';
    case 'android':
      // Chrome sends "Android 10; K" for every phone and hides the model.
      return 'Mozilla/5.0 (Linux; Android 10; K) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Mobile Safari/537.36';
    case 'desktop':
    case undefined:
      return null;
  }
}
