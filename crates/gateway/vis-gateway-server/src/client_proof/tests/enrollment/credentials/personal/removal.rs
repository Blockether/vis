use super::*;
use crate::{
    client_proof::{authority::Client, tests::verified_genesis},
    store::{
        backend::Backend,
        project_admin::{
            ProjectAdmin,
            Right::{Read, Write},
        },
    },
};

#[tokio::test]
async fn member_removal_blocks_pending_reads_and_new_writes_without_withdrawing_project_grants() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-files-removal-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let base = dir.join("personal");
    private(&base);
    private(&dir.join("council"));
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();

    let gateway = history(Kind::Gateway, 1, 2);
    let bob = history(Kind::Human, 3, 4);
    let device = history(Kind::Client, 5, 6);
    let alice = history(Kind::Human, 7, 8);
    let owner_device = history(Kind::Client, 9, 10);
    let mut registry = host(&gateway);
    registry.owner = Some(alice.id());
    registry.member = Some(bob.id());
    let mut db = ledger(&dir).unwrap();
    let b = Parties {
        gateway: &gateway,
        human: &bob,
        client: &device,
    };
    let a = Parties {
        gateway: &gateway,
        human: &alice,
        client: &owner_device,
    };
    let member = enroll(&mut db, &mut registry, &b, 5);
    let owner = target(&a, Surface::Native);
    let challenge = Enrollment::issue(owner, [9; 32], &a, &registry).unwrap();
    let consent = sign(&challenge, owner.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&challenge, owner.client, 9, Purpose::ClientProof);
    challenge
        .finish(owner, &a, &mut registry, &consent, &proof)
        .unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let guest = restart::login(&auth, &b, 5, 0, None);
    let operator = restart::login(&auth, &a, 9, 0, None);
    let (store, mut admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, dir.clone(), gateway.id())
            .await
            .unwrap();
    admin
        .protect_personal(fs::File::open(&base).unwrap())
        .await
        .unwrap();
    let person = |seed| {
        verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
            .human_id()
            .unwrap()
    };
    let victim = person(3);
    let rights = || vec![(Read, u64::MAX), (Write, u64::MAX)];
    let files = Personal::enter_files(&auth, &guest, member, &b, &base, &LIVE).unwrap();
    let project = admin.bind_personal(files).await.unwrap();
    let grant = admin.grant(victim, &project, rights()).await.unwrap();
    let files = Personal::enter_files(
        &auth,
        &operator,
        owner,
        &a,
        &base,
        &Limits {
            role: Role::Owner,
            ..LIVE
        },
    )
    .unwrap();
    let own = admin.bind_personal(files).await.unwrap();
    let pin = admin.grant(person(7), &own, rights()).await.unwrap();

    store
        .call(move |mut requests| {
            let b = Parties {
                gateway: &gateway,
                human: &bob,
                client: &device,
            };
            let a = Parties {
                gateway: &gateway,
                human: &alice,
                client: &owner_device,
            };
            let reader = || Client {
                authority: &auth,
                credential: &guest,
                target: member,
                parties: &b,
            };
            let admin = || Client {
                authority: &auth,
                credential: &operator,
                target: owner,
                parties: &a,
            };
            let note = requests.save_attachment(
                TextFormat::Text,
                reader(),
                &project,
                &grant,
                "private",
            )?;
            let preview = requests
                .file_size(reader(), &project, &grant, &note)?
                .preview(&mut requests, reader())?;
            let download = requests
                .file_size(reader(), &project, &grant, &note)?
                .download(&mut requests, reader())?;
            let mine = requests.save_attachment(TextFormat::Text, admin(), &own, &pin, "owner")?;
            let active = requests
                .file_size(admin(), &own, &pin, &mine)?
                .download(&mut requests, admin())?;

            admin().remove_member(victim).unwrap();
            assert!(
                preview
                    .publish(&mut requests, reader(), |_| panic!(
                        "removed member preview"
                    ))
                    .is_err()
            );
            assert!(
                download
                    .publish(&mut requests, reader(), |_| panic!(
                        "removed member download"
                    ))
                    .is_err()
            );
            assert!(
                requests
                    .save_attachment(TextFormat::Text, reader(), &project, &grant, "denied")
                    .is_err()
            );
            assert!(
                requests
                    .file_size(reader(), &project, &grant, &note)
                    .is_err()
            );
            let mut bytes = None;
            active.publish(&mut requests, admin(), |body| bytes = Some(body))?;
            assert_eq!(bytes.as_deref(), Some(b"owner".as_slice()));
            requests.save_attachment(TextFormat::Text, admin(), &own, &pin, "still active")?;
            Ok(())
        })
        .await
        .unwrap();
    let files = base
        .join(session::label(member.gateway, member.human))
        .join("files");
    assert_eq!(fs::read_dir(files).unwrap().count(), 1);
    drop((store, admin));
    worker.join().unwrap();
    fs::remove_dir_all(dir).unwrap();
}
