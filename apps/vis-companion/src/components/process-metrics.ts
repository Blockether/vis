import type { RunningProcesses } from '../lib/wire.generated';

// Drop a leading `cd dir &&` and `VAR=value` words so the row names the program that runs.
export function commandName(label: string) {
  let rest = label.trim();
  for (;;) {
    const next = rest.replace(/^cd\s+\S+\s*(&&|;)\s*/, '').replace(/^[A-Za-z_][A-Za-z0-9_]*=\S*\s+/, '');
    if (next === rest) return rest || label;
    rest = next;
  }
}

// ps counts 100% per busy core. Show every CPU value as a share of all cores, so rows and meters agree.
export function shareOfCores(snapshot: RunningProcesses): RunningProcesses {
  const cores = snapshot.host_cpu_count;
  if (!cores) return snapshot;
  const share = (value: number | null) => (value === null ? null : value / cores);
  return {
    ...snapshot,
    host_cpu_percent: snapshot.host_cpu_percent == null ? snapshot.host_cpu_percent : snapshot.host_cpu_percent / cores,
    gateway: { ...snapshot.gateway, cpu_percent: share(snapshot.gateway.cpu_percent) },
    other: { ...snapshot.other, cpu_percent: share(snapshot.other.cpu_percent) },
    processes: snapshot.processes.map((row) => ({ ...row, cpu_percent: share(row.cpu_percent) })),
  };
}
