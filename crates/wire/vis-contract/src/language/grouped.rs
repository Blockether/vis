//! Repeated messages travel once. Positions restore the original file order.
use serde::{Deserialize, Deserializer, Serialize, Serializer, de::Error};
use std::collections::BTreeMap;

pub trait Finding: Sized {
    type Site;
    fn key(&self) -> (&str, &str, &str);
    fn site(&self, position: usize) -> Self::Site;
    fn at(&self, site: Self::Site) -> (usize, Self);
}

#[derive(Debug, Serialize, Deserialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(bound(deserialize = "T: Deserialize<'de>, S: Deserialize<'de>"))]
pub struct Group<T, S> {
    #[serde(flatten)]
    pub first: T,
    #[serde(skip_serializing_if = "Option::is_none")]
    count: Option<usize>,
    #[serde(
        skip_serializing_if = "Vec::is_empty",
        default,
        bound(deserialize = "S: Deserialize<'de>")
    )]
    pub also: Vec<S>,
}

/// Each finding once, in input order, with the other places that have it too.
pub fn group<T: Finding>(rows: &[T]) -> Vec<Group<&T, T::Site>> {
    let mut groups: Vec<Group<&T, T::Site>> = Vec::new();
    let mut indices = BTreeMap::new();
    for (position, row) in rows.iter().enumerate() {
        let next = groups.len();
        let index = *indices.entry(row.key()).or_insert(next);
        if index == next {
            groups.push(Group {
                first: row,
                count: None,
                also: vec![],
            });
        } else if let Some(group) = groups.get_mut(index) {
            group.also.push(row.site(position));
            group.count = Some(group.also.len().saturating_add(1));
        }
    }
    groups
}

pub fn serialize<T: Finding + Serialize, S: Serializer>(
    rows: &[T],
    serializer: S,
) -> Result<S::Ok, S::Error>
where
    T::Site: Serialize,
{
    group(rows).serialize(serializer)
}

pub fn deserialize<'de, T: Finding + Deserialize<'de>, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Vec<T>, D::Error>
where
    T::Site: Deserialize<'de>,
{
    let groups = Vec::<Group<T, T::Site>>::deserialize(deserializer)?;
    let mut firsts = Vec::new();
    let mut repeats = BTreeMap::new();
    for Group { first, count, also } in groups {
        if count.unwrap_or(1) != also.len().saturating_add(1) {
            return Err(D::Error::custom("wrong finding count"));
        }
        let mut last = firsts.len();
        for site in also {
            let (position, row) = first.at(site);
            if position <= last || repeats.insert(position, row).is_some() {
                return Err(D::Error::custom("invalid repeat position"));
            }
            last = position;
        }
        firsts.push(first);
    }
    let mut rows = Vec::new();
    for first in firsts {
        rows.push(first);
        while let Some(row) = repeats.remove(&rows.len()) {
            rows.push(row);
        }
    }
    if !repeats.is_empty() {
        return Err(D::Error::custom("repeat outside result"));
    }
    Ok(rows)
}

#[derive(Debug, Serialize, Deserialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
pub struct DiagnosticSite {
    pub position: usize,
    pub path: String,
    pub line: u32,
    pub column: u32,
}

#[derive(Debug, Serialize, Deserialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
pub struct TestSite {
    pub position: usize,
    pub test: String,
    pub path: String,
    pub line: u32,
}
