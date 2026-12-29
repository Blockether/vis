//! Add media results to the current user message without putting raw audio in model requests.

use vis_llm_providers::canonical::{Content, Message, Role};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Media {
    pub images: Vec<Image>,
    pub skipped: Vec<Skipped>,
    /// A runtime supplies any capability-specific directions for the model.
    pub directions: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Image {
    pub label: String,
    pub media_type: String,
    pub size_label: String,
    pub url: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Skipped {
    pub label: String,
    pub reason: String,
    pub recording: Option<Recording>,
    pub description: Option<(String, String)>,
}

impl Skipped {
    /// A recording that the model gets as words.
    pub fn sound(label: String, recording: Recording) -> Self {
        Self {
            label,
            reason: "raw audio omitted".into(),
            recording: Some(recording),
            description: None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Recording {
    Words(String),
    Pending,
    Unavailable,
    Silent,
}

impl Recording {
    pub fn projection(&self) -> String {
        const LIMIT: usize = 8000;
        match self {
            Self::Words(text) if text.is_empty()=>String::new(),
            Self::Words(text)=>{
                let size=text.encode_utf16().count();
                if size<=LIMIT {return format!("\n  transcript of the recording: \"{text}\"");}
                let index=text.char_indices().scan(0,|n,(pos,ch)|{*n+=ch.len_utf16();Some((pos,*n))}).find(|(_,n)|*n>LIMIT).map_or(text.len(),|(pos,_)|pos);
                format!("\n  transcript of the recording (the first {LIMIT} of {size} characters; the whole transcript is stored with the file and is what the human reads): \"{}\"", text.get(..index).unwrap_or(text))
            }
            Self::Pending=>"\n  transcript: still being made — it is not in this message, so do not answer as if you had heard it".into(),
            Self::Unavailable=>"\n  transcript: this machine could NOT transcribe the recording — treat its contents as unknown".into(),
            Self::Silent=>"\n  transcript: the speech engine read the whole recording and found no words in it".into(),
        }
    }
}

impl Media {
    pub fn attach(self, user: &mut Message) {
        if user.role != Role::User || (self.images.is_empty() && self.skipped.is_empty()) {
            return;
        }
        let mut rows = Vec::new();
        if let Some(directions) = self.directions {
            rows.push(format!("{directions}\n"));
        }
        for (i, img) in self.images.iter().enumerate() {
            rows.push(format!(
                "- image {}: {} ({}, {}) — attached to this message",
                i + 1,
                img.label,
                img.media_type,
                img.size_label
            ));
        }
        for row in &self.skipped {
            let mut line = format!("- {} — NOT attached: {}", row.label, row.reason);
            if let Some(recording) = &row.recording {
                line.push_str(&recording.projection());
            }
            if let Some((model, text)) = &row.description {
                line.push_str(&format!("\n  {model} reported: {text}"));
            }
            rows.push(line);
        }
        let manifest = format!(";; -- ATTACHED-IMAGES --\n{}\n", rows.join("\n"));
        if let Some(Content::Text { text }) = user.parts.first_mut().map(|p| &mut p.content) {
            text.push_str("\n\n");
            text.push_str(&manifest);
        } else {
            user.parts
                .insert(0, Content::Text { text: manifest }.into());
        }
        user.parts.extend(self.images.into_iter().map(|img| {
            Content::Image {
                url: img.url.into(),
                detail: None,
            }
            .into()
        }));
    }
}
