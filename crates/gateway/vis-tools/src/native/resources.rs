//! The resource panel never sends a command to a session actor.
use super::{ShellContext, process_usage::resource_table, processes::workers};
use vis_contract::runtime::{GatewayUsage, OtherUsage, RunningProcess, RunningProcesses};
use vis_gateway_core::services::ResourceReport;

impl ShellContext {
    pub fn resource_report(&self) -> ResourceReport {
        ResourceReport::new(&self.measure(resource_table))
    }

    fn measure(
        &self,
        sample: impl FnOnce(&[u32]) -> super::process_usage::ResourceTable,
    ) -> RunningProcesses {
        let shells = self.resource_roots();
        let runtimes = workers().roots();
        let pids: Vec<_> = shells
            .iter()
            .chain(&runtimes)
            .map(|root| root.pid)
            .collect();
        let mut table = sample(&pids);
        table.partial |= !self.registry().unchanged(&shells) || !workers().unchanged(&runtimes);
        let roots = shells.into_iter().chain(runtimes);
        let mut processes = Vec::with_capacity(pids.len());
        for root in roots {
            // A PID can change hands during ps. Never attach a new owner's sample.
            if !root.live() {
                table.partial = true;
                continue;
            }
            let usage = table.roots.remove(&root.pid);
            table.partial |= usage.is_none();
            processes.push(RunningProcess {
                session_id: root.session_id.as_str().into(),
                id: root.id,
                label: root.label,
                pid: root.pid.into(),
                is_tty: root.is_tty,
                cpu_percent: usage.map(|u| u.cpu_percent),
                rss_bytes: usage.map(|u| u.rss_bytes),
            });
        }
        RunningProcesses {
            processes,
            partial: table.partial,
            host_memory_bytes: table.host_memory_bytes,
            host_used_bytes: table.host_used_bytes,
            host_cpu_count: table.host_cpu_count,
            host_cpu_percent: table.host_cpu_percent,
            host_swap_bytes: table.host_swap_bytes,
            host_swap_used_bytes: table.host_swap_used_bytes,
            gateway: GatewayUsage {
                pid: Some(std::process::id().into()),
                cpu_percent: table.gateway.map(|u| u.cpu_percent),
                rss_bytes: table.gateway.map(|u| u.rss_bytes),
            },
            other: OtherUsage {
                cpu_percent: table.other.map(|u| u.cpu_percent),
                rss_bytes: table.other.map(|u| u.rss_bytes),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resource_publication_during_scan_marks_report_partial() {
        let context = ShellContext::default();
        let mut guard = None;
        let report = context.measure(|roots| {
            assert!(roots.is_empty());
            guard = Some(context.registry().test_watch("session", "p1"));
            Default::default()
        });
        assert!(report.partial);
        drop(guard);
    }
}
