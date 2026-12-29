import { describe, expect, it } from 'vitest';
import { type BrowserViewport, fitViewport, userAgentFor, viewports } from './browser-viewport';

const ofAgent = (agent: BrowserViewport['agent']) => viewports.filter((device) => device.agent === agent);

describe('viewports', () => {
  it('offers the agreed mix of devices under unique names', () => {
    expect(ofAgent('ipad')).toHaveLength(3);
    expect(ofAgent('iphone')).toHaveLength(5);
    expect(ofAgent('android')).toHaveLength(2);
    expect(new Set(viewports.map((device) => device.id)).size).toBe(viewports.length);
  });

  it('gives each desktop its own width', () => {
    const widths = ofAgent('desktop').map((device) => device.width);
    expect(widths.length).toBeGreaterThan(1);
    expect(new Set(widths).size).toBe(widths.length);
  });

  it('holds handhelds in portrait and desktops in landscape', () => {
    for (const device of viewports) {
      expect(device.width > device.height, device.id).toBe(device.agent === 'desktop');
    }
  });
});

describe('fitViewport', () => {
  const device: BrowserViewport = { id: 'Test', width: 400, height: 800, agent: 'iphone' };

  it('shrinks to the width of a narrow panel', () => {
    expect(fitViewport(200, 1000, device)).toEqual({ width: 200, height: 400, scale: 0.5 });
  });

  it('shrinks to the height of a low panel', () => {
    expect(fitViewport(1000, 200, device)).toEqual({ width: 100, height: 200, scale: 0.25 });
  });

  it('does not enlarge a device in a large panel', () => {
    expect(fitViewport(4000, 4000, device)).toEqual({ width: 400, height: 800, scale: 1 });
  });

  it('gives zero, never a negative size, when the panel has no room', () => {
    expect(fitViewport(0, 600, device)).toEqual({ width: 0, height: 0, scale: 0 });
    expect(fitViewport(-20, 600, device).scale).toBe(0);
  });

  it('keeps every preset in shape and inside an odd panel', () => {
    for (const preset of viewports) {
      const fit = fitViewport(613, 487, preset);
      expect(fit.width / fit.height, preset.id).toBeCloseTo(preset.width / preset.height, 8);
      expect(fit.width, preset.id).toBeLessThanOrEqual(613 + 1e-6);
      expect(fit.height, preset.id).toBeLessThanOrEqual(487 + 1e-6);
    }
  });
});

describe('userAgentFor', () => {
  it('keeps the default without a device and for desktops', () => {
    expect(userAgentFor(null)).toBeNull();
    for (const device of ofAgent('desktop')) expect(userAgentFor(device), device.id).toBeNull();
  });

  it('names the platform and the browser of each handheld', () => {
    for (const device of ofAgent('iphone')) {
      expect(userAgentFor(device), device.id).toMatch(/\(iPhone; CPU iPhone OS .*Version\/.* Mobile\/.* Safari\//);
    }
    for (const device of ofAgent('ipad')) {
      expect(userAgentFor(device), device.id).toMatch(/\(iPad; CPU OS .*Version\/.* Mobile\/.* Safari\//);
    }
    for (const device of ofAgent('android')) {
      expect(userAgentFor(device), device.id).toMatch(/\(Linux; Android .*Chrome\/.* Mobile Safari\//);
    }
  });
});
