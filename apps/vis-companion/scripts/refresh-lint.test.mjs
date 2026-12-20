import { expect, it } from 'vitest';
import { badExports } from './refresh-exports.mjs';

it('allows components, types and stable literal values in a refresh boundary', () => {
  expect(badExports(`
    import type { Props } from './props';
    export type { Props };
    export { type State } from './state';
    export interface Options { color: string }
    export const SIZE = -1 as const;
    export const URL = 'https://example.com/a;b';
    export function Page() { return <div /> }
    export const Input = React.forwardRef<HTMLInputElement, Props>((props, ref) => <input ref={ref} />);
    export const Row = memo(function Row() { return null });
    export class Boundary extends React.Component { render() { return null } }
    export default function Dialog() { return <Page /> }
  `)).toEqual([]);
});

it('catches values missed by line-based checks and aliases that hide a helper', () => {
  expect(badExports(`
    export class CommandRegistry {}
    export const Context = createContext(null), list = [];
    export const { first } = options;
    export const speed = 3 + 4;
    export async function useLookup() {}
    const read = () => true;
    export { read as Reader };
    export { getData as Record } from './data';
    export * from './more';
    export default { key: 'id' };
  `)).toEqual(['CommandRegistry', 'Context', 'list', 'first', 'speed', 'useLookup', 'Reader', 'Record', '*', 'default']);
});

it('keeps mutable exports and component names bound to constants out of TSX', () => {
  expect(badExports("export let count = 0; export const Dialog = 'dialog';")).toEqual(['count', 'Dialog']);
});

it('rejects invalid source instead of accepting an incomplete module', () => {
  expect(() => badExports('export const Thing = (')).toThrow();
});
