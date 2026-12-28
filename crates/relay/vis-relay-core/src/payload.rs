use super::{Value, filled};
use serde::Serialize;
use serde_json::Map;
use vis_contract::relay::Push;

pub(super) const MAX_BYTES: usize = 4096;
fn bounded(s: &str) -> String {
    s.chars().take(4096).collect()
}

fn data_string(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Object(_) => "[object Object]".into(),
        Value::Array(a) => a.iter().map(data_string).collect::<Vec<_>>().join(","),
        Value::Null | Value::Bool(_) | Value::Number(_) => v.to_string(),
    }
}

/// The notification as Apple or Google takes it.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Document {
    Apple(Apple),
    Google(Google),
}

#[derive(Serialize)]
struct Alert {
    title: String,
    body: String,
}

/// The data of the app lies beside `aps`.
#[derive(Serialize)]
pub(super) struct Apple {
    #[serde(flatten)]
    data: Map<String, Value>,
    aps: Aps,
}

#[derive(Serialize)]
#[serde(rename_all = "kebab-case")]
struct Aps {
    alert: Alert,
    sound: &'static str,
    interruption_level: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    thread_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    badge: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    mutable_content: Option<u8>,
}

#[derive(Serialize)]
pub(super) struct Google {
    message: Message,
}

#[derive(Serialize)]
struct Message {
    token: String,
    notification: Alert,
    data: Map<String, Value>,
    android: Android,
}

#[derive(Serialize)]
struct Android {
    priority: &'static str,
    notification: AndroidNotification,
    #[serde(skip_serializing_if = "Option::is_none")]
    collapse_key: Option<String>,
}

#[derive(Serialize)]
struct AndroidNotification {
    sound: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    tag: Option<String>,
}

impl Document {
    fn alert(&mut self) -> &mut Alert {
        match self {
            Self::Apple(apple) => &mut apple.aps.alert,
            Self::Google(google) => &mut google.message.notification,
        }
    }

    fn text(&self) -> Option<String> {
        serde_json::to_string(self).ok()
    }
}

/// Build the final provider document before measuring it, including escapes.
pub(super) fn notification(push: &Push<'_>, android_token: Option<&str>) -> Option<Document> {
    let mut title = bounded(push.title.trim());
    let message = bounded(push.body.trim());
    if title.is_empty() && message.is_empty() {
        return None;
    }
    if title.is_empty() {
        title = "Vis".into();
    }
    let alert = Alert {
        title,
        body: message,
    };
    let data = push.data.iter().take(32);
    let mut data: Map<String, Value> = data
        .map(|(key, value)| (key.clone(), Value::String(bounded(&data_string(value)))))
        .collect();
    let thread = push.thread_id.as_deref().and_then(filled);
    if let Some(token) = android_token {
        return Some(Document::Google(Google {
            message: Message {
                token: token.to_owned(),
                notification: alert,
                data,
                android: Android {
                    priority: "HIGH",
                    notification: AndroidNotification {
                        sound: "default",
                        tag: thread.map(str::to_owned),
                    },
                    collapse_key: push
                        .collapse_id
                        .as_deref()
                        .and_then(filled)
                        .map(str::to_owned),
                },
            },
        }));
    }
    data.retain(|key, _| key != "aps");
    Some(Document::Apple(Apple {
        data,
        aps: Aps {
            alert,
            sound: "default",
            interruption_level: "active",
            thread_id: thread.map(str::to_owned),
            badge: push.badge,
            mutable_content: push.is_mutable.then_some(1),
        },
    }))
}

/// Keep data intact. Shorten body first, then title, only at Unicode boundaries.
pub(super) fn fit(mut document: Document) -> Option<(String, bool)> {
    let full = document.text()?;
    if full.len() <= MAX_BYTES {
        return Some((full, false));
    }
    let fields: [fn(&mut Alert) -> &mut String; 2] =
        [|alert| &mut alert.body, |alert| &mut alert.title];
    for field in fields {
        let original = std::mem::take(field(document.alert()));
        let empty = document.text()?;
        let Some(budget) = MAX_BYTES.checked_sub(empty.len()) else {
            continue;
        };
        let preview = preview(&original, budget);
        if preview.is_empty() {
            return Some((empty, true));
        }
        *field(document.alert()) = preview;
        let fitted = document.text()?;
        return (fitted.len() <= MAX_BYTES).then_some((fitted, true));
    }
    None
}

/// Count JSON string bytes once instead of serializing the entire document at each cut.
fn preview(text: &str, budget: usize) -> String {
    let mut left = budget.saturating_sub('…'.len_utf8());
    let mut out = String::new();
    for c in text.chars() {
        let cost = match c {
            '"' | '\\' | '\n' | '\r' | '\t' | '\u{8}' | '\u{c}' => 2,
            '\0'..='\u{1f}' => 6,
            _ => c.len_utf8(),
        };
        let Some(rest) = left.checked_sub(cost) else {
            break;
        };
        left = rest;
        out.push(c);
    }
    if !out.is_empty() {
        out.truncate(out.trim_end().len());
        out.push('…');
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::foreign;

    fn document(push: &Push<'_>, token: Option<&str>) -> Option<Value> {
        notification(push, token).map(|document| json!(document))
    }

    #[test]
    fn fits_both_providers_without_cutting_utf8_or_data() {
        for token in [None, Some("token")] {
            let push = |body: &str, id: &str| Push {
                body: body.to_owned().into(),
                data: [("id".to_owned(), json!(id))].into_iter().collect(),
                ..Push::default()
            };
            let long = push(&"🙂\"".repeat(2000), "42");
            let payload = notification(&long, token).unwrap();
            let (bytes, truncated) = fit(payload).unwrap();
            assert!(
                truncated
                    && bytes.len() <= MAX_BYTES
                    && bytes.contains('…')
                    && bytes.contains("42")
            );
            let huge = push("test", &"b".repeat(MAX_BYTES));
            assert!(fit(notification(&huge, token).unwrap()).is_none());
        }
    }

    #[test]
    fn a_push_becomes_the_document_of_each_provider() {
        let body = json!({
            "title":" Vis ","body":"Done","data":{"type":"turn.end","count":2,"at":null},
            "is_mutable":true,"badge":3,"thread_id":"s1","collapse_id":" c1 ",
        });
        let push = foreign::view(&body);
        let data = json!({"type":"turn.end","count":"2","at":"null"});
        let mut apple = data.clone();
        apple["aps"] = json!({
            "alert":{"title":"Vis","body":"Done"},"sound":"default",
            "interruption-level":"active","thread-id":"s1","badge":3,"mutable-content":1,
        });
        assert_eq!(document(&push, None), Some(apple));
        let google = json!({"message":{
            "token":"token","notification":{"title":"Vis","body":"Done"},"data":data,
            "android":{
                "priority":"HIGH","notification":{"sound":"default","tag":"s1"},
                "collapse_key":"c1",
            },
        }});
        assert_eq!(document(&push, Some("token")), Some(google));

        // The data of an app cannot replace the texts for Apple.
        let sly = Push {
            title: "Vis".into(),
            data: [("aps".to_owned(), json!("other"))].into_iter().collect(),
            ..Push::default()
        };
        let text = notification(&sly, None).unwrap().text().unwrap();
        assert_eq!(text.matches("\"aps\"").count(), 1, "{text}");

        // A field of another type counts as absent.
        let odd = json!({
            "title":5,"body":"Done","data":[1],"is_mutable":"yes","badge":"3",
            "thread_id":{},"collapse_id":null,
        });
        let plain = json!({"aps":{
            "alert":{"title":"Vis","body":"Done"},"sound":"default",
            "interruption-level":"active",
        }});
        assert_eq!(document(&foreign::view(&odd), None), Some(plain));
        for empty in [json!(null), json!([]), json!({"title":" ","body":7})] {
            assert_eq!(document(&foreign::view(&empty), None), None);
        }
    }

    #[test]
    fn matching_json_escapes_at_the_byte_limit() {
        for c in (0u8..=127).map(char::from).chain(['ą', '🙂']) {
            let width = json!(c).to_string().len() - 2;
            let text = format!("a{c}z");
            assert_eq!(preview(&text, 3 + width), "a…");
            assert_eq!(
                preview(&text, 4 + width),
                format!("{}…", format!("a{c}").trim_end())
            );
        }
        assert_eq!(preview("abcdef", 3), "");
    }
}
