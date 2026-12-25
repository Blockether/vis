import { phone } from '../../src/test-phone';

export const Preferences = {
  get: async ({ key }: { key: string }) => ({ value: phone.store.get(key) ?? null }),
  set: async ({ key, value }: { key: string; value: string }) => {
    phone.store.set(key, value);
  },
  remove: async ({ key }: { key: string }) => {
    phone.store.delete(key);
  },
};
