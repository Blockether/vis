//! The kind of a decision question for the native models D1 and D3.
use vis_gateway_core::ports::QuestionKind;
use vis_inference_c::decision::Kind;

pub(crate) const fn native(kind: QuestionKind) -> Kind {
    match kind {
        QuestionKind::Choice => Kind::Choice,
        QuestionKind::Score => Kind::Score,
        QuestionKind::Noul => Kind::Noul,
    }
}
