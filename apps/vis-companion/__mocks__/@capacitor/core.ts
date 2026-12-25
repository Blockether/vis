import { phone } from '../../src/test-phone';

export const Capacitor = {
  getPlatform: () => phone.platform,
  isNativePlatform: () => phone.platform !== 'web',
  isPluginAvailable: (name: string) => name in phone.plugins,
};

/** Modules register at import, before a test sets its plugins. Look each method up on use. */
export const registerPlugin = (name: string) =>
  new Proxy({}, { get: (_, method) => Reflect.get(phone.plugins[name] ?? {}, method) });
