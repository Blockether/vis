// Pinned projection of the decision model catalog.
// Keep manifest order. The three fields are model id, revision and INT8 variant.

#[rustfmt::skip]
pub(super) const PINNED: &[(&str, &str, bool)] = &[
    ("laya-typed-decisions", "dd079950600224fb459af2a0cb1d74e1e57ee9cf", true),
    ("gliner2.5-base", "7f1ae80f150e9d3e262ec1684d0d78208e2595d0", false),
    ("gliner2.5-small", "7132dc4561c3f94563c6147e75ffa8ef34c4964a", true),
    ("gliner2.5-multi", "2ca71aafb3446d9014e1c55c7ff51c9bc7209c47", false),
    ("gliner2.5-decide", "bbe10ff77ebb238777c17d3a8ac9260e30929057", false),
    ("gliner2.5-decide-1b", "688cd7ba8917a0855ad3ce929cba5a9998932e79", false),
    ("gliner2.5-multi-decide", "a35a0cd3b7a0f00f2effc576f454cd48fa98aa5f", false),
    ("decision2.0-eos-0.8b", "3594047d69f476f1d01cf84c593e213fc3a4dfe0", false),
    ("decision2.0-kai-0.6b", "cd49ea3813fd8ba0928a9a23ef6c9a0f2f0cd764", true),
    ("d3-edge", "18d61df78684675463af9ae732872478845c5a79", false),
    ("d3-lite", "a8d25a91ef75552803f7009d25b7bd435991abd9", false),
];
