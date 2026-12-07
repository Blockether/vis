//! The decision Worker owns the origin's archive and aliases.

use super::BrowserInference;
use crate::ports::BrowserRandom;
use serde_json::{Value, json};
use std::rc::Rc;
use vis_core::{
    ApiError,
    ports::{DecisionRefusal as Error, DecisionUpload, ImportedDecision, Inference, Random},
    services::{ApiFuture, DecisionRegistry},
};

fn unpack(row: &Value) -> Result<ImportedDecision, ApiError> {
    let read = |key| {
        row[key]
            .as_str()
            .map(str::to_owned)
            .ok_or(Error::InvalidRegistry)
    };
    Ok(ImportedDecision {
        model_ref: read("model_ref")?,
        model_id: read("model_id")?,
        revision: read("revision")?,
    })
}

fn unavailable() -> ApiError {
    Error::Unavailable("The browser decision archive or runtime is unavailable.".into()).into()
}

fn checked(row: Value) -> Result<Value, ApiError> {
    match row["error"].as_str() {
        None => Ok(row),
        Some("invalid-archive") => Err(Error::InvalidArchive.into()),
        Some("invalid-bundle") => Err(Error::InvalidBundle.into()),
        Some("capacity-exceeded") => Err(Error::CapacityExceeded.into()),
        Some("alias-conflict") => Err(Error::AliasConflict.into()),
        Some(_) => Err(unavailable()),
    }
}

impl DecisionRegistry for BrowserInference {
    fn versions(&self) -> ApiFuture<'_, Vec<ImportedDecision>> {
        Box::pin(async move {
            let rows = self
                .value("decision-versions", Value::Null, None)
                .await
                .map_err(|_| Error::InvalidRegistry)?;
            rows.as_array()
                .ok_or(Error::InvalidRegistry)?
                .iter()
                .map(unpack)
                .collect()
        })
    }

    fn resolve(&self, name: String) -> ApiFuture<'_, Option<ImportedDecision>> {
        Box::pin(async move {
            let row = self
                .value("decision-resolve", json!({"name":name}), None)
                .await
                .map_err(|_| Error::InvalidRegistry)?;
            if row.is_null() {
                Ok(None)
            } else {
                unpack(&row).map(Some)
            }
        })
    }

    fn alias(&self, name: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            let row = self
                .value("decision-alias", json!({"name":name}), None)
                .await
                .map_err(|_| Error::InvalidRegistry)?;
            Ok((!row.is_null()).then_some(row))
        })
    }

    fn activate(
        &self,
        name: String,
        target: String,
        expected: Option<String>,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            let row = checked(
                self.value(
                    "decision-activate",
                    json!({"name":name,"target":target,"expected":expected}),
                    None,
                )
                .await
                .map_err(|_| Error::InvalidRegistry)?,
            )?;
            Ok((!row.is_null()).then_some(row))
        })
    }

    fn import(
        &self,
        mut archive: DecisionUpload,
        inference: Option<Rc<dyn Inference>>,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            if inference.is_none() {
                return Err(unavailable());
            }
            let id = BrowserRandom.uuid().ok_or_else(unavailable)?;
            let step = |op, bytes| self.value(op, json!({"id":id}), bytes);
            let result = async {
                checked(
                    self.value(
                        "decision-begin",
                        json!({"id":id,"sha":archive.sha256()}),
                        None,
                    )
                    .await
                    .map_err(|_| unavailable())?,
                )?;
                while let Some(bytes) = archive.read().await? {
                    checked(
                        step("decision-part", Some(bytes))
                            .await
                            .map_err(|_| unavailable())?,
                    )?;
                }
                // The shared reader reports EOF only after it verifies SHA-256 and length.
                checked(
                    step("decision-finish", None)
                        .await
                        .map_err(|_| unavailable())?,
                )
            }
            .await;
            if result.is_err() {
                let _ = step("decision-discard", None).await;
            }
            result
        })
    }
}
