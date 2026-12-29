import { expect, it } from 'vitest';
import { dock, groups, initial, layout, remove, visible, type Edge } from './workspace';

it.each<[Edge, number, number]>([
  ['top', 0, 0], ['bottom', 0, 50], ['left', 0, 0], ['right', 50, 0],
])('docks at the %s edge and collapses the empty group on close', (edge, x, y) => {
  const root = initial(['files', 'browser'], 'files');
  const browser = root.tabs[1];
  const split = dock(root, browser, root, edge);
  const target = layout(split).find(({ node }) => 'tabs' in node && node.active === browser.id);
  expect(target?.box).toMatchObject({ x, y });
  expect(remove(split, browser.id)).toEqual(remove(root, browser.id));
});

it('preserves order when moving a tab between nested groups', () => {
  const root = initial(['files', 'review', 'browser'], 'files');
  const [files, review, browser] = root.tabs;
  const right = dock(root, browser, root, 'right');
  const nested = dock(right, review, groups(right)[1], 'bottom');
  expect(groups(visible(nested, ['files', 'browser'])!)).toEqual(groups(right).map(group => ({
    ...group, tabs: group.tabs.filter(tab => tab.kind !== 'review'),
  })));
  const merged = dock(nested, files, groups(nested)[1], undefined, browser.id);
  expect(groups(merged).map(group => group.tabs)).toEqual([[files, browser], [review]]);
  expect(groups(merged)[0].active).toBe(files.id);
});
