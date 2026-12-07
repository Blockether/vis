//! Interpolate scene poses across patch arrivals.
use super::{
    model::{flag, items, text},
    schema,
};
use serde_json::Value;
use std::collections::BTreeMap;

const POSE_KEYS: [&str; 7] = ["x", "y", "z", "rx", "ry", "rz", "scale"];

pub type Pose = [f64; 7];

pub fn pose(object: &Value) -> Pose {
    POSE_KEYS.map(|key| {
        object[key].as_f64().unwrap_or_else(|| {
            schema::definition("scene_object")["properties"][key]["default"]
                .as_f64()
                .unwrap_or(0.0)
        })
    })
}

fn shortest(a: f64, b: f64, period: f64) -> f64 {
    (b - a + period / 2.0).rem_euclid(period) - period / 2.0
}

pub fn ease_pose(from: Pose, to: Pose, t: f64, scene: &Value) -> Pose {
    let t = t.clamp(0.0, 1.0);
    std::array::from_fn(|i| {
        let a = from[i];
        let b = to[i];
        match i {
            3..=5 => a + t * shortest(a, b, 360.0),
            0..=1 if flag(&scene["is_wrapping"]) => {
                let size = scene[if i == 0 { "width" } else { "height" }]
                    .as_f64()
                    .unwrap_or(0.0);
                if size > 0.0 {
                    (a + t * shortest(a, b, size)).rem_euclid(size)
                } else {
                    a
                }
            }
            _ => a + t * (b - a),
        }
    })
}

pub fn scene_gap(gap: f64, sample: f64, tick: f64) -> f64 {
    if sample <= 0.0 || sample > 3.0 * tick {
        gap
    } else {
        0.75 * gap + 0.25 * sample
    }
}

pub fn ease_duration(tick: f64, gap: f64) -> f64 {
    if tick <= 0.0 {
        0.0
    } else {
        (tick.max(gap) * 1.15).min(2.0 * tick)
    }
}

#[derive(Clone, Debug)]
struct Ease {
    from: Pose,
    to: Pose,
    start: f64,
    duration: f64,
}

impl Ease {
    fn at(&self, now: f64, scene: &Value) -> Pose {
        ease_pose(
            self.from,
            self.to,
            if self.duration > 0.0 {
                (now - self.start) / self.duration
            } else {
                1.0
            },
            scene,
        )
    }
}

#[derive(Clone, Debug, Default)]
pub struct Motion {
    objects: Option<Value>,
    eases: BTreeMap<String, Ease>,
    gap: f64,
    at: f64,
}

impl Motion {
    /// Update the held motion; return the scene to draw and whether the clock should keep ticking.
    pub fn step(&mut self, scene: &Value, now: f64) -> (Value, bool) {
        self.retarget(scene, now);
        (self.drawn(scene, now), self.is_moving(now))
    }

    pub(crate) fn retarget(&mut self, scene: &Value, now: f64) {
        let tick = scene["tick_ms"]
            .as_f64()
            .or_else(|| schema::number("scene", "tick_ms"))
            .unwrap_or(0.0);
        if self.objects.as_ref() != Some(&scene["objects"]) {
            self.gap = if self.objects.is_none() {
                tick
            } else {
                scene_gap(self.gap, now - self.at, tick)
            };
            self.objects = Some(scene["objects"].clone());
            self.at = now;
            let duration = ease_duration(tick, self.gap);
            self.eases = items(&scene["objects"])
                .iter()
                .map(|o| {
                    let id = text(&o["id"]);
                    let to = pose(o);
                    let ease = match self.eases.get(id) {
                        Some(e) if e.to == to => e.clone(),
                        old => Ease {
                            from: old.map_or(to, |e| e.at(now, scene)),
                            to,
                            start: now,
                            duration,
                        },
                    };
                    (id.to_owned(), ease)
                })
                .collect();
        }
    }

    pub fn is_moving(&self, now: f64) -> bool {
        self.eases.values().any(|e| now - e.start < e.duration)
    }

    pub fn drawn(&self, scene: &Value, now: f64) -> Value {
        let mut drawn = scene.clone();
        if let Some(objects) = drawn["objects"].as_array_mut() {
            for object in objects {
                if let Some(ease) = self.eases.get(text(&object["id"])) {
                    for (key, value) in POSE_KEYS.into_iter().zip(ease.at(now, scene)) {
                        object[key] = value.into();
                    }
                }
            }
        }
        drawn
    }
}
