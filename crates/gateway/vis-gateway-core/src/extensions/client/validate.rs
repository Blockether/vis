//! The checks of a client extension and of the result of its call against the contract.

use super::{Expected, invalid_manifest, names_collide, public};
use crate::{
    ApiError,
    rules::{Fault, Shape},
};
use serde_json::Value;
use vis_contract::{
    extensions::{ClientCallResult, ClientExtension, ClientExtensions, ClientTool},
    gateway::ManifestField,
};

/// What only an installed extension can declare.
const FORBIDDEN: &[ManifestField] = &[
    ManifestField::Activation,
    ManifestField::Automations,
    ManifestField::Ctx,
    ManifestField::Detachable,
    ManifestField::Env,
    ManifestField::GlobalApp,
    ManifestField::Grants,
    ManifestField::Keybindings,
    ManifestField::NetworkFilters,
    ManifestField::OpHooks,
    ManifestField::Providers,
    ManifestField::SessionApp,
    ManifestField::Settings,
    ManifestField::SlashCommands,
];

/// The field of a declaration that the gateway refuses.
#[derive(Clone, Copy)]
pub(super) enum Refused {
    /// A client extension cannot have it.
    Forbidden(ManifestField),
    Wrong(ManifestField),
    /// A field that the contract does not name. Its name stays out of the answer.
    Unknown,
}

impl Refused {
    fn of(fault: &Fault) -> Self {
        let named = fault.values.first().map(|(_, name)| name.as_str());
        if fault.keyword == "additionalProperties" {
            let named = named.and_then(ManifestField::from_wire);
            let named = named.filter(|name| FORBIDDEN.contains(name));
            return named.map_or(Self::Unknown, Self::Forbidden);
        }
        let missing = named.filter(|_| fault.keyword == "required");
        let is_place = |key: &&str| !key.bytes().all(|c| c.is_ascii_digit());
        let mut place = fault.path.split('/').filter(is_place);
        // The keys below these two are not fields of a declaration.
        let whole = |key: &&str| matches!(*key, "contract" | "activity");
        let whole = place.clone().find(whole);
        let name = whole.or(missing).or(place.next_back());
        name.map_or(Some(ManifestField::Extensions), ManifestField::from_wire)
            .map_or(Self::Unknown, Self::Wrong)
    }
}

fn is_broad(op: &str) -> bool {
    op.split_once('*').is_some_and(|(prefix, _)| {
        let mut b = prefix.bytes();
        !(b.next().is_some_and(|c| c.is_ascii_alphabetic())
            && b.find(|c| !c.is_ascii_alphanumeric() && !b"_-".contains(c))
                .is_some_and(|c| b"./".contains(&c)))
    })
}

/// The extensions of a request.
pub(super) fn manifest(wire: Value) -> Result<Vec<ClientExtension>, ApiError> {
    if let Some(fault) = Shape::ClientExtensions.fault(&wire) {
        return Err(invalid_manifest(Refused::of(&fault)));
    }
    let ClientExtensions { extensions } =
        serde_json::from_value(wire).map_err(|_| invalid_manifest(Refused::Unknown))?;
    let mut gates = extensions.iter().flat_map(|spec| &spec.gates).flatten();
    if gates.clone().any(|gate| is_broad(&gate.op)) {
        return Err(public(
            400,
            "client_gate_too_broad",
            "A client gate must name an operation or a narrow pattern, such as linear.*",
        ));
    }
    let tools = extensions.iter().flat_map(|spec| &spec.symbols);
    let is_own = |tool: &ClientTool| {
        let contract = &tool.contract;
        contract.name == tool.name && contract.tag == tool.tag
    };
    if !tools.clone().all(is_own) {
        return Err(invalid_manifest(Refused::Wrong(ManifestField::Contract)));
    }
    if gates.any(|gate| {
        let mut tools = tools.clone();
        tools.any(|tool| names_collide(&tool.name, &gate.symbol))
    }) {
        return Err(public(
            400,
            "invalid_client_gate",
            "A gate callable must have its own name, not the name of a tool",
        ));
    }
    Ok(extensions)
}

/// One load warning per tool parameter whose name carries a time unit, as
/// `(extension name, text)`. The extension still loads.
pub(super) fn duration_warnings(specs: &[ClientExtension]) -> Vec<(String, String)> {
    let mut warnings = Vec::new();
    for spec in specs {
        for tool in &spec.symbols {
            let problems = tool.params.iter();
            let problems =
                problems.filter_map(|name| vis_contract::naming::duration_parameter(name));
            warnings.extend(problems.map(|problem| {
                let text = format!("Tool {}: {problem}", tool.name);
                (spec.name.clone(), text)
            }));
        }
    }
    warnings
}

/// A screenshot is exactly one upload ID on success. Other calls cannot publish files.
pub(super) fn result(expected: Expected, end: &ClientCallResult) -> Result<(), ApiError> {
    let valid = match end {
        ClientCallResult::Success(answer) if expected == Expected::Screenshot => {
            matches!(answer.attachments.as_deref(), Some([id]) if !id.trim().is_empty() && id.len() <= 100)
        }
        ClientCallResult::Success(answer) => {
            answer.attachments.as_deref().is_none_or(<[_]>::is_empty)
        }
        ClientCallResult::Failure(answer) => {
            answer.attachments.as_deref().is_none_or(<[_]>::is_empty)
        }
    };
    if !valid {
        return Err(public(
            400,
            "invalid_client_result",
            "Only a successful screenshot may supply a single upload ID.",
        ));
    }
    Ok(())
}
