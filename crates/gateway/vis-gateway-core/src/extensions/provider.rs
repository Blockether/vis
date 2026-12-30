use vis_contract::extension::{Provider, ProviderSlot};

/// The function that an extension names for this slot of its provider.
#[must_use]
pub fn provider_handler(provider: &Provider, slot: ProviderSlot) -> Option<&str> {
    let callbacks = provider.callbacks.as_ref()?;
    let handler = match slot {
        ProviderSlot::GetTokenFn => &callbacks.get_token_fn,
        ProviderSlot::DetectFn => &callbacks.detect_fn,
        ProviderSlot::StatusFn => &callbacks.status_fn,
        ProviderSlot::LogoutFn => &callbacks.logout_fn,
        ProviderSlot::LimitsFn => &callbacks.limits_fn,
        ProviderSlot::RefreshTokenFn => &callbacks.refresh_token_fn,
        ProviderSlot::AuthFn => &callbacks.auth_fn,
        ProviderSlot::AuthPromptFn => &callbacks.auth_prompt_fn,
        ProviderSlot::EnrichModelsFn => &callbacks.enrich_models_fn,
        ProviderSlot::OnSelectedFn => &callbacks.on_selected_fn,
    };
    handler.as_deref()
}
