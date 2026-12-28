//! The heap requests of the running turn that a client attaches to.

use vis_contract::{
    event::{StepText, StepTextField, StepUpdated, TurnStarted},
    steps::{Step, StepStatus},
};
use vis_events::{AttachLimits, Event, LiveTurn, Payload};
use vis_testkit::heap::{Counting, used};

#[global_allocator]
static HEAP: Counting = Counting;

const PIECE: &str = "a word ";

fn piece(number: u64) -> Event {
    let text = StepText {
        turn_id: "t".into(),
        step_id: "t:1".into(),
        base_revision: number,
        revision: number + 1,
        field: StepTextField::Thinking,
        offset: (number - 1) * PIECE.len() as u64,
        text: PIECE.into(),
        run: None,
    };
    Event::new("s", number, 0, Payload::StepText(text))
}

/// A long answer arrives in thousands of pieces. A copy of the text for each piece takes
/// seconds of the processor.
#[test]
fn a_piece_of_a_streamed_text_does_not_copy_the_text_before_it() {
    let limits = AttachLimits::default();
    let step = Step::new("t:1".into(), 1, 1, StepStatus::Running, Vec::new());
    let open = StepUpdated {
        turn_id: "t".into(),
        step,
        previous: None,
    };
    let mut turn = None;
    for payload in [
        Payload::TurnStarted(TurnStarted::new("t".into()).into()),
        Payload::StepUpdated(open.into()),
    ] {
        LiveTurn::apply(&mut turn, &Event::new("s", 0, 0, payload), limits);
    }
    let pieces: Vec<Event> = (1..=1000).map(piece).collect();
    let ((), heap) = used(|| {
        for piece in &pieces {
            LiveTurn::apply(&mut turn, piece, limits);
        }
    });
    let turn = turn.unwrap();
    let step = turn.step().unwrap();
    assert_eq!(step.text(StepTextField::Thinking), PIECE.repeat(1000));
    assert!(heap.bytes <= 30_000, "{heap:?}");
}
