use super::*;
use crate::ownership::session::provision;

#[test]
fn private_pages_do_not_change_when_another_owner_writes() {
    let store = SqliteStore::memory().unwrap();
    let bind = |subject: &str| Binding {
        row: provision(&store, subject).unwrap(),
        subject: subject.into(),
    };
    let a = bind("alice");
    let b = bind("bob");
    let seed = |owner: &Binding, key: &str, at: i64| {
        store.write(|db| {
            db.execute("INSERT INTO project(id,owner_id,name,created_at) VALUES(?1,?2,?1,?3)",params![key,owner.row,at])?;
            db.execute("INSERT INTO space(id,owner_id,name,color,created_at) VALUES(?1,?3,?1,'blue',?2)",params![key,at,owner.row])?;
            for i in 1..=2 {
                let id=format!("{key}-{i}");
                db.execute("INSERT INTO session_root(id,root,created_at) VALUES(?1,'/'||?1,?2)",params![id,at])?;
                db.execute("INSERT INTO session_soul(id,owner_id,project_id,created_at,claimed_at,project_position) VALUES(?1,?2,?3,?4,?4,?5)",params![id,owner.row,key,at,i])?;
                db.execute("INSERT INTO space_member(space_id,session_id,added_at) VALUES(?1,?2,?3)",params![key,id,at])?;
                db.execute("INSERT INTO session_state(id,session_soul_id,root_id,title,version,created_at) VALUES(?1,?1,?1,?1,0,?2)",params![id,at])?;
                db.execute("INSERT INTO session_turn_soul(id,session_state_id,position,created_at) VALUES(?1,?1,1,?2)",params![id,at])?;
                db.execute("INSERT INTO session_message(id,turn_id,position,author_kind,content,created_at) VALUES(?1,?1,1,'unknown','question '||?1,?2)",params![id,at])?;
                db.execute("INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?1,0,'done',?2)",params![id,at])?;
                db.execute("INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,llm_assistant_prose) VALUES(?1,?1,1,'done','',?2,'answer '||?1)",params![id,at])?;
            }
            Ok(())
        }).unwrap();
    };
    seed(&a, "alice", 1);
    let base = Query {
        view: View::Sessions,
        project: None,
        group: None,
        session: None,
        text: "",
        limit: 1,
        offset: 0,
    };
    let read = |q| a.browse(&store, q).unwrap();
    let pages = || {
        let mut pages = Vec::new();
        for view in [View::Sessions, View::Groups, View::History] {
            let q = Query { view, ..base };
            for offset in 0..=2 {
                pages.push(read(Query { offset, ..q }));
            }
            for filter in [
                Query {
                    project: Some("bob"),
                    ..q
                },
                Query {
                    group: Some("bob"),
                    ..q
                },
                Query {
                    session: Some("bob-1"),
                    ..q
                },
                Query { text: "bob", ..q },
            ] {
                assert_eq!(
                    read(filter),
                    Page {
                        total: 0,
                        items: vec![]
                    }
                );
            }
        }
        pages
    };
    let before = pages();
    assert_eq!(before[0].total, 2);
    assert_eq!(
        before[1].items,
        [Item::Session {
            id: "alice-2".into(),
            title: Some("alice-2".into())
        }]
    );
    assert!(before[2].items.is_empty());
    assert_eq!(
        before[3].items,
        [Item::Group {
            id: "alice".into(),
            name: "alice".into(),
            sessions: 2
        }]
    );
    assert_eq!(before[6].total, 2);
    assert_eq!(
        before[7].items,
        [Item::Turn {
            session: "alice-2".into(),
            turn: "alice-2".into()
        }]
    );
    seed(&b, "bob", 2);
    assert_eq!(before, pages());
    for text in ["question bob", "ANSWER BOB"] {
        let q = Query {
            view: View::History,
            text,
            ..base
        };
        assert_eq!(b.browse(&store, q).unwrap().total, 2);
        assert_eq!(read(q).total, 0);
    }
    let retry = store
        .turn_retry("alice-1", Some(vis_store::TurnStatus::Done), None, None)
        .unwrap()
        .unwrap();
    store.write(|db| {
        db.execute("INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,llm_assistant_prose,llm_thinking)
            VALUES('retry',?1,1,'done','',3,'replacement','reasoning')",[retry.as_str()])?;
        db.execute_batch("INSERT INTO council_entry(id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
            VALUES(1,'bob-1','active','test','council',3,'key','pin');
            INSERT INTO session_turn_soul(id,session_state_id,position,request_kind,created_at)
            VALUES('council','alice-1',2,'council',3);
            INSERT INTO session_message(id,turn_id,position,author_kind,author_session_id,council_entry_id,created_at)
            VALUES('council','council',1,'agent','bob-1',1,3);")?;
        Ok(())
    }).unwrap();
    for (text, expected) in [
        ("reasoning", 0),
        ("council", 0),
        ("answer alice-1", 0),
        ("replacement", 1),
    ] {
        let query = Query {
            view: View::History,
            text,
            ..base
        };
        assert_eq!(read(query).total, expected, "{text}");
        assert_eq!(b.browse(&store, query).unwrap().total, 0);
    }
    // Inconsistent filing must not add another owner's session to group counts.
    store.write(|db| { db.execute_batch("UPDATE session_soul SET project_id='alice',project_position=3 WHERE id='bob-1';
        INSERT INTO space_member(space_id,session_id,added_at) VALUES('alice','bob-1',9),('alice','bob-2',9);")?;Ok(()) }).unwrap();
    assert_eq!(before, pages());
    assert_eq!(b.browse(&store, base).unwrap().total, 0);
    for limit in [0, 101] {
        assert!(a.browse(&store, Query { limit, ..base }).is_err());
    }
}
