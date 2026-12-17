//! Ordered barriers and expected outcomes for model and adapter tests.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Step {
    ReadA,
    ReadB,
    CommitA,
    CommitB,
    Queue,
    Dispatch,
    Revoke,
    Finish,
}
use Step::{CommitA, CommitB, Dispatch, Finish, Queue, ReadA, ReadB, Revoke};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Outcome {
    Allow,
    Deny,
    Revoked,
    Cancel,
    Withhold,
}
use Outcome::{Allow, Cancel, Deny, Revoked, Withhold};

pub type Trace = [(Step, Outcome); 4];

/// All merges preserving the order of each reader and its commit.
pub const ADMISSION: [Trace; 6] = [
    [
        (ReadA, Allow),
        (CommitA, Allow),
        (ReadB, Deny),
        (CommitB, Deny),
    ],
    [
        (ReadB, Allow),
        (CommitB, Allow),
        (ReadA, Deny),
        (CommitA, Deny),
    ],
    [
        (ReadA, Allow),
        (ReadB, Allow),
        (CommitA, Allow),
        (CommitB, Deny),
    ],
    [
        (ReadA, Allow),
        (ReadB, Allow),
        (CommitB, Allow),
        (CommitA, Deny),
    ],
    [
        (ReadB, Allow),
        (ReadA, Allow),
        (CommitA, Allow),
        (CommitB, Deny),
    ],
    [
        (ReadB, Allow),
        (ReadA, Allow),
        (CommitB, Allow),
        (CommitA, Deny),
    ],
];

/// Revoke at every boundary of queue, dispatch and finish.
pub const REVOCATION: [Trace; 4] = [
    [
        (Revoke, Revoked),
        (Queue, Deny),
        (Dispatch, Deny),
        (Finish, Withhold),
    ],
    [
        (Queue, Allow),
        (Revoke, Revoked),
        (Dispatch, Deny),
        (Finish, Withhold),
    ],
    [
        (Queue, Allow),
        (Dispatch, Allow),
        (Revoke, Cancel),
        (Finish, Withhold),
    ],
    [
        (Queue, Allow),
        (Dispatch, Allow),
        (Finish, Allow),
        (Revoke, Revoked),
    ],
];
