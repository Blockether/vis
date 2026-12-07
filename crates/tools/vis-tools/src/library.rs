//! Guides and skills that the host reads for `apropos` and `doc`.
//!
//! The host owns this corpus and reads it on each call, so an edit made during
//! a session is in the next answer. `apropos` searches the name, the title,
//! the opening, the headings and the `When to use` items. `doc` prints the page.

/// One manual page or one skill.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Guide {
    pub name: String,
    /// `guide` or `skill`.
    pub kind: &'static str,
    /// The first line of `apropos`.
    pub summary: String,
    /// The text that `apropos` searches, one item on each line.
    pub search: String,
    /// The page that `doc` prints.
    pub text: String,
}

/// The guides and skills that a session can read.
pub trait Library {
    fn guides(&self) -> Vec<Guide>;
}

impl Guide {
    /// A manual page from its Markdown.
    pub fn page(name: &str, title: &str, markdown: &str) -> Self {
        let outline = Outline::read(markdown);
        let title = if title.is_empty() {
            outline.title.clone()
        } else {
            title.to_owned()
        };
        let mut search = vec![title.clone(), outline.opening.clone()];
        search.extend(outline.headings);
        search.extend(outline.when);
        Self {
            name: name.to_owned(),
            kind: "guide",
            summary: first_sentence(if outline.opening.is_empty() {
                &title
            } else {
                &outline.opening
            }),
            search: search.join("\n"),
            text: markdown.to_owned(),
        }
    }

    /// A skill from its `SKILL.md`. Frontmatter `name` and `description` win;
    /// else the folder name is the name. `origin` names the file for `doc`.
    pub fn skill(folder: &str, origin: &str, markdown: &str) -> Option<Self> {
        let (front, body) = frontmatter(markdown);
        let name = field(front, "name").unwrap_or_else(|| folder.to_owned());
        let valid = name.chars().next().is_some_and(char::is_alphanumeric)
            && name
                .chars()
                .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '/'));
        if !valid {
            return None;
        }
        let description = field(front, "description").unwrap_or_default();
        let outline = Outline::read(body);
        let mut search = vec![description.clone(), outline.title, outline.opening.clone()];
        search.extend(outline.headings);
        search.extend(outline.when);
        let summary = if description.is_empty() {
            first_sentence(&outline.opening)
        } else {
            description
        };
        Some(Self {
            text: format!("skill {name} ({origin})\n\n{}", body.trim_start()),
            name,
            kind: "skill",
            summary,
            search: search.join("\n"),
        })
    }
}

#[derive(Default)]
struct Outline {
    title: String,
    opening: String,
    headings: Vec<String>,
    when: Vec<String>,
}

#[derive(Clone, Copy)]
enum Part {
    Opening,
    When,
    Other,
}

impl Outline {
    fn read(markdown: &str) -> Self {
        let mut out = Self::default();
        let mut part = Part::Opening;
        let mut opening: Vec<&str> = Vec::new();
        for line in prose(markdown) {
            part = match heading(line) {
                Some((1, text)) if out.title.is_empty() => {
                    out.title = text;
                    part
                }
                Some((_, text)) => out.section(text),
                None => out.add(part, line, &mut opening),
            };
        }
        out.opening = opening.join(" ");
        out
    }

    fn section(&mut self, text: String) -> Part {
        let part = if text.eq_ignore_ascii_case("when to use") {
            Part::When
        } else {
            Part::Other
        };
        self.headings.push(text);
        part
    }

    fn add<'a>(&mut self, part: Part, line: &'a str, opening: &mut Vec<&'a str>) -> Part {
        match part {
            Part::Opening if line.is_empty() && !opening.is_empty() => Part::Other,
            Part::Opening if line.is_empty() => Part::Opening,
            Part::Opening => {
                opening.push(line);
                Part::Opening
            }
            Part::When => {
                self.when_line(line);
                Part::When
            }
            Part::Other => Part::Other,
        }
    }

    /// A list item, or a wrapped line that continues the last item.
    fn when_line(&mut self, line: &str) {
        if let Some(item) = line.strip_prefix("- ") {
            self.when.push(item.to_owned());
        } else if let Some(last) = self.when.last_mut().filter(|_| !line.is_empty()) {
            last.push(' ');
            last.push_str(line);
        }
    }
}

/// The trimmed lines outside code fences.
fn prose(markdown: &str) -> Vec<&str> {
    let mut fence = false;
    markdown
        .lines()
        .map(str::trim)
        .filter(|line| {
            if line.starts_with("```") {
                fence = !fence;
                return false;
            }
            !fence
        })
        .collect()
}

fn heading(line: &str) -> Option<(usize, String)> {
    let level = line.chars().take_while(|c| *c == '#').count();
    let text = line.get(level..)?.strip_prefix(' ')?;
    (1..=6)
        .contains(&level)
        .then(|| (level, text.trim().to_owned()))
}

fn first_sentence(text: &str) -> String {
    let end = text
        .char_indices()
        .find(|(at, c)| {
            *c == '.'
                && text
                    .get(at.saturating_add(1)..)
                    .is_some_and(|rest| rest.starts_with(' '))
        })
        .map_or(text.len(), |(at, _)| at.saturating_add(1));
    text.get(..end).unwrap_or(text).trim().to_owned()
}

/// Split `---` frontmatter from the body.
fn frontmatter(markdown: &str) -> (&str, &str) {
    let Some(rest) = markdown
        .strip_prefix("---\n")
        .or_else(|| markdown.strip_prefix("---\r\n"))
    else {
        return ("", markdown);
    };
    rest.find("\n---").map_or(("", markdown), |end| {
        let body = rest.get(end.saturating_add(4)..).unwrap_or_default();
        (
            rest.get(..end).unwrap_or_default(),
            body.split_once('\n').map_or("", |(_, body)| body),
        )
    })
}

/// One plain `key: value` frontmatter field, without quotes.
fn field(front: &str, key: &str) -> Option<String> {
    front.lines().find_map(|line| {
        let value = line.strip_prefix(key)?.strip_prefix(':')?.trim();
        let value = value
            .strip_prefix('"')
            .and_then(|v| v.strip_suffix('"'))
            .or_else(|| value.strip_prefix('\'').and_then(|v| v.strip_suffix('\'')))
            .unwrap_or(value);
        (!value.is_empty()).then(|| value.to_owned())
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_page_is_searched_by_title_opening_headings_and_when_to_use() {
        let guide = Guide::page(
            "jail",
            "",
            "# Process jail\n\nThe jail limits files. It is optional.\n\n## When to use\n\n\
             - **You run untrusted code.**\n  Turn it on.\n- Other.\n\n## Turn it on\n\n\
             ```text\n# not a heading\n```\n",
        );
        assert_eq!(guide.kind, "guide");
        assert_eq!(guide.summary, "The jail limits files.");
        assert_eq!(
            guide.search,
            "Process jail\nThe jail limits files. It is optional.\nWhen to use\nTurn it on\n\
             **You run untrusted code.** Turn it on.\nOther."
        );
    }

    #[test]
    fn a_skill_takes_its_name_and_description_from_frontmatter() {
        let skill = Guide::skill(
            "folder",
            "~/.claude/skills/folder/SKILL.md",
            "---\nname: release-checklist\ndescription: \"Use for a release.\"\n---\n# Release\n\nSteps.\n",
        )
        .unwrap();
        assert_eq!(
            (skill.name.as_str(), skill.kind, skill.summary.as_str()),
            ("release-checklist", "skill", "Use for a release.")
        );
        assert_eq!(
            skill.text,
            "skill release-checklist (~/.claude/skills/folder/SKILL.md)\n\n# Release\n\nSteps.\n"
        );
        let plain = Guide::skill("notes", "x", "# Notes\n\nKeep notes.\n").unwrap();
        assert_eq!(
            (plain.name.as_str(), plain.summary.as_str()),
            ("notes", "Keep notes.")
        );
        assert!(Guide::skill("-bad", "x", "").is_none());
    }
}
