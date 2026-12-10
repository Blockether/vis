// React production internals, used only in the opt-in heap diagnostic. Use a perf
// build for readable names. Count slots, not bytes; heap snapshots own the byte totals.
export function censusHistoryFibers(transcript) {
  return transcript.evaluate((root) => {
    const slotsOf = (fiber) => fiber.updateQueue?.memoCache?.data?.reduce((n, row) => n + row.length, 0) ?? 0;
    function hookCount(fiber) {
      let count = 0;
      for (let hook = fiber.memoizedState; hook && 'next' in hook && 'memoizedState' in hook; hook = hook.next) count++;
      return count;
    }
    function contextCount(fiber) {
      let count = 0;
      for (let dep = fiber.dependencies?.firstContext; dep; dep = dep.next) count++;
      return count;
    }
    const rows = [...root.querySelectorAll('[data-turn-id]')];
    const totals = {};
    for (const row of rows) {
      const key = Object.keys(row).find((key) => key.startsWith('__reactFiber$'));
      if (!key) throw new Error('Cannot find a React fiber on the transcript row');
      const host = row[key];
      const current = host.alternate?.child && host.alternate.stateNode === row ? host.alternate : host;
      function visit(fiber, owner) {
        const type = fiber.type;
        let name = typeof type === 'function' ? type.displayName ?? type.name : type?.displayName ?? type?.render?.name;
        if (fiber.tag === 11 || fiber.tag === 0 || fiber.tag === 14 || fiber.tag === 15) {
          name ||= type?.type?.name || 'Anonymous';
        }
        const label = name ? name : owner;
        const stat = totals[label] ??= { components: 0, owned_fibers: 0, hooks: 0, context_reads: 0, compiler_slots: 0, alternates: 0 };
        if (name) stat.components++;
        else stat.owned_fibers++;
        stat.hooks += hookCount(fiber);
        stat.context_reads += contextCount(fiber);
        stat.compiler_slots += slotsOf(fiber);
        if (fiber.alternate) stat.alternates++;
        for (let child = fiber.child; child; child = child.sibling) visit(child, label);
      }
      visit(current.return, '(row)');
    }
    const components = Object.entries(totals).sort(([, a], [, b]) =>
      (b.hooks + b.compiler_slots) - (a.hooks + a.compiler_slots));
    return { rows: rows.length, components: Object.fromEntries(components) };
  });
}
