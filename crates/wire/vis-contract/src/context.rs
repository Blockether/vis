//! What the host knows about a session now (`session_context` of `gateway.json`): the answer of
//! the context route, the first facts of the prompt, and the source of the context that a block
//! reads. `vis-gen` writes the structs from `contract/schema`.

include!("context_gen.rs");
