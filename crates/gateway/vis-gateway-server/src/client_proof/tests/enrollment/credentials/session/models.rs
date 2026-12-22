use super::*;
use session::models::Access;
use vis_gateway_core::store::ModelPin;
use vis_llm::native::{ConfiguredModel, ConfiguredProvider, ProviderConfig};

#[test]
fn gateway_models_are_scoped_by_client_and_session_on_every_use() {
    council::with_clients(|clients| {
        let store = SqliteStore::memory().unwrap();
        let alice = clients.client(0);
        let bob = clients.client(1);
        let gateway = alice.target.gateway;
        let pins = Pins(
            gateway,
            [alice.target, bob.target]
                .map(|t| {
                    (
                        t.human,
                        session::provision(&store, gateway, t.human).unwrap(),
                    )
                })
                .to_vec(),
        );
        let sessions = Sessions {
            authority: alice.authority,
            store: &store,
            members: &pins,
        };
        let input = NewSession {
            root: "/shared".into(),
            ..Default::default()
        };
        let a = sessions
            .create(alice.credential, alice.target, alice.parties, &input)
            .unwrap();
        let b = sessions
            .create(bob.credential, bob.target, bob.parties, &input)
            .unwrap();
        let config = ProviderConfig {
            providers: ["primary", "other"]
                .map(|id| ConfiguredProvider {
                    id: id.into(),
                    api_key: Some("SECRET_CANARY".into()),
                    api_key_command: Some(vec!["ENV_CANARY".into()]),
                    base_url: Some("https://config.invalid".into()),
                    models: vec![ConfiguredModel {
                        name: "same".into(),
                        ..Default::default()
                    }],
                    ..Default::default()
                })
                .to_vec(),
            ..Default::default()
        };
        let [first, second] = ["primary", "other"].map(|provider| ModelPin {
            provider: provider.into(),
            model: "same".into(),
        });
        let mut access = Access::default();
        let list = |access: &Access| {
            sessions
                .models(alice.credential, alice.target, alice.parties, access, &a)
                .list()
        };
        assert!(list(&access).unwrap().is_empty());
        access
            .replace(
                &config,
                [(alice.target, first.clone()), (bob.target, second.clone())],
            )
            .unwrap();
        let visible = list(&access).unwrap();
        assert_eq!(visible, std::slice::from_ref(&first));
        assert_eq!(
            serde_json::to_value(&visible).unwrap(),
            serde_json::json!([{"provider":"primary","model":"same"}])
        );
        let select = |access: &Access, id: &str, pin: &ModelPin| {
            sessions
                .models(alice.credential, alice.target, alice.parties, access, id)
                .select(pin)
        };
        assert!(select(&access, &b, &first).is_err());
        assert!(select(&access, &a, &second).is_err());
        assert!(
            sessions
                .models(alice.credential, bob.target, bob.parties, &access, &b)
                .list()
                .is_err()
        );
        sessions
            .models(bob.credential, bob.target, bob.parties, &access, &b)
            .select(&second)
            .unwrap();
        store
            .session_set_model_pref(&a, Some("other"), Some("same"), Some("ACCOUNT_CANARY"))
            .unwrap();
        select(&access, &a, &first).unwrap();
        let pref = store.session_get(&a).unwrap().unwrap().model_pref.unwrap();
        assert_eq!(pref.provider.as_deref(), Some("primary"));
        assert!(pref.account.is_none());
        let calls = std::cell::Cell::new(0);
        let attempt = |access: &Access, pin: &ModelPin| {
            sessions
                .models(alice.credential, alice.target, alice.parties, access, &a)
                .with_model(pin, |_| {
                    calls.set(calls.get() + 1);
                    Ok(())
                })
        };
        attempt(&access, &first).unwrap();
        assert!(attempt(&access, &second).is_err());
        access
            .replace(&config, [(bob.target, second.clone())])
            .unwrap();
        assert!(attempt(&access, &first).is_err());
        assert!(select(&access, &a, &first).is_err());
        assert!(list(&access).unwrap().is_empty());
        assert!(
            access
                .replace(&ProviderConfig::default(), [(bob.target, second.clone())])
                .is_err()
        );
        assert!(
            sessions
                .models(bob.credential, bob.target, bob.parties, &access, &b)
                .list()
                .unwrap()
                .is_empty()
        );
        access
            .replace(&config, [(alice.target, first.clone())])
            .unwrap();
        clients.logout(0);
        assert!(list(&access).is_err());
        assert!(attempt(&access, &first).is_err());
        assert_eq!(calls.get(), 1);
    });
}
