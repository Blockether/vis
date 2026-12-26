//! One line before each step gives the size of the context, and the price and time of the
//! turn. The model then decides itself how much to print and when a fold is worth it. In the
//! first line of a result the same numbers changed nothing. A sent line never changes.

use super::{Message, Role, TurnPolicy, cost, text_message};
use vis_engine::context::short_count;

/// What is known before a step. The rest is left out.
#[derive(Clone, Copy, Default)]
struct Meter {
    /// The tokens of the context, and the size above which Vis summarizes it.
    context: Option<(u64, Option<u64>)>,
    cost: Option<f64>,
    elapsed_ms: Option<u64>,
}

impl TurnPolicy {
    /// The line for the step `iteration`. The step ID is in the result above it.
    pub(super) async fn meter(&self, iteration: u64) -> Option<Message> {
        let slot = self.state.lock().await;
        let started = slot.queue.get(&self.turn_id).and_then(|t| t.started_at);
        let seen = slot.observations.get(&self.turn_id);
        let spent = seen.and_then(|seen| seen.cost).map(cost::Breakdown::total);
        let route = seen.and_then(|seen| seen.selected.as_ref());
        let has_price = route.is_some_and(|r| self.host.0.factories.pricing(r).is_some());
        drop(slot);
        let cost = spent.or(has_price.then_some(0.0));
        let now = self.host.wall_ms();
        let meter = Meter {
            context: self.context_size(),
            cost: cost.map(|cost| self.spent_before + cost),
            elapsed_ms: started.map(|at| now.saturating_sub(at)),
        };
        let text = Some(meter.to_string()).filter(|text| !text.is_empty())?;
        let mut message = text_message(Role::User, text);
        message.parts.mark_context(iteration);
        Some(message)
    }
}

impl std::fmt::Display for Meter {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let context = self.context.map(|(tokens, budget)| {
            let budget = budget.map_or_else(String::new, |n| format!("/{}", short_count(n)));
            format!("ctx {}{budget} tok", short_count(tokens))
        });
        let cost = self.cost.map(|cost| format!("${cost:.2}"));
        let parts = [context, cost, self.elapsed_ms.map(timer)];
        f.write_str(&parts.into_iter().flatten().collect::<Vec<_>>().join(" · "))
    }
}

fn timer(elapsed_ms: u64) -> String {
    let seconds = elapsed_ms / 1000;
    let (hours, minutes, seconds) = (seconds / 3600, seconds / 60 % 60, seconds % 60);
    if hours > 0 {
        format!("{hours}h{minutes:02}m{seconds:02}s")
    } else {
        format!("{minutes}m{seconds:02}s")
    }
}

#[cfg(test)]
mod tests {
    use super::Meter;

    #[test]
    fn the_line_names_only_what_is_known() {
        let mut meter = Meter {
            context: Some((84_100, Some(250_000))),
            cost: Some(0.414),
            elapsed_ms: Some(365_900),
        };
        assert_eq!(meter.to_string(), "ctx 84k/250k tok · $0.41 · 6m05s");
        meter.elapsed_ms = Some(3_725_000);
        meter.context = None;
        assert_eq!(meter.to_string(), "$0.41 · 1h02m05s");
        assert_eq!(Meter::default().to_string(), "");
    }
}
