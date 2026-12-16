//! In-process D1 inference. Native pointers never escape the owning model.
use std::{
    ffi::{CString, c_char, c_int, c_void},
    path::Path,
    ptr::NonNull,
    sync::OnceLock,
};

#[repr(C)]
struct Media {
    data: *const u8,
    len: usize,
}
#[repr(C)]
struct Label {
    forms: *const *const c_char,
    count: usize,
}
unsafe extern "C" {
    fn d1_load_api(dir: *const c_char) -> c_int;
    fn d1_open(model: *const c_char, projector: *const c_char, omni: c_int) -> *mut c_void;
    fn d1_close(model: *mut c_void);
    fn d1_eval(
        model: *mut c_void,
        kind: c_int,
        parts: *const *const c_char,
        n_parts: usize,
        media: *const Media,
        n_media: usize,
        audio: c_int,
        labels: *const Label,
        count: usize,
        scores: *mut f32,
        tokens: *mut c_int,
        temperature: *mut f32,
    ) -> c_int;
}

#[derive(Debug, Clone, Copy)]
pub enum Error {
    Library,
    Model,
    Invalid,
    TooLong(u64),
    Inference,
}
#[derive(Debug)]
#[repr(i32)]
pub enum Kind {
    Choice,
    Score,
    Noul,
}
#[derive(Debug)]
pub struct Question<'a> {
    pub kind: Kind,
    pub parts: &'a [String],
    pub labels: &'a [Vec<String>],
    pub count: usize,
    pub media: &'a [Vec<u8>],
    pub audio: bool,
}
#[derive(Debug)]
pub struct Prediction {
    pub logits: Vec<f32>,
    pub tokens: u64,
    pub temperature: f32,
}
#[derive(Debug)]
pub struct Model {
    ptr: NonNull<c_void>,
    omni: bool,
}
// SAFETY: the model owns its context and evaluation requires exclusive access.
unsafe impl Send for Model {}
impl Drop for Model {
    fn drop(&mut self) {
        // SAFETY: this is the only owner of the handle returned by d1_open.
        unsafe { d1_close(self.ptr.as_ptr()) }
    }
}
fn path(p: &Path) -> Result<CString, Error> {
    CString::new(p.to_str().ok_or(Error::Invalid)?).map_err(|_| Error::Invalid)
}
fn strings(items: &[String]) -> Result<Vec<CString>, Error> {
    items
        .iter()
        .map(|s| CString::new(s.as_str()).map_err(|_| Error::Invalid))
        .collect()
}
fn pointers(items: &[CString]) -> Vec<*const c_char> {
    items.iter().map(|s| s.as_ptr()).collect()
}
impl Model {
    pub fn open(lib: &Path, model: &Path, projector: &Path, omni: bool) -> Result<Self, Error> {
        static READY: OnceLock<bool> = OnceLock::new();
        if !lib.is_absolute() {
            return Err(Error::Library);
        }
        let dir = path(lib)?;
        // SAFETY: initialization runs once, before any model, with a live C string.
        if !READY.get_or_init(|| unsafe { d1_load_api(dir.as_ptr()) == 0 }) {
            return Err(Error::Library);
        }
        let model = path(model)?;
        let projector = path(projector)?;
        // SAFETY: the loader is ready and both paths live through the call.
        let raw = unsafe { d1_open(model.as_ptr(), projector.as_ptr(), omni.into()) };
        Ok(Self {
            ptr: NonNull::new(raw).ok_or(Error::Model)?,
            omni,
        })
    }
    pub fn eval(&mut self, q: &Question<'_>) -> Result<Prediction, Error> {
        if q.parts.is_empty()
            || !(1..=255).contains(&q.count)
            || (!self.omni && (q.labels.len() != q.count || q.parts.len() != 1))
            || q.media.len() > 4
            || (q.audio && (!self.omni || q.media.len() != 1))
        {
            return Err(Error::Invalid);
        }
        let parts = strings(q.parts)?;
        let inputs = pointers(&parts);
        let forms = q
            .labels
            .iter()
            .map(|v| strings(v))
            .collect::<Result<Vec<_>, _>>()?;
        let ptrs = forms.iter().map(|v| pointers(v)).collect::<Vec<_>>();
        let labels = ptrs
            .iter()
            .map(|v| Label {
                forms: v.as_ptr(),
                count: v.len(),
            })
            .collect::<Vec<_>>();
        let media = q
            .media
            .iter()
            .map(|v| Media {
                data: v.as_ptr(),
                len: v.len(),
            })
            .collect::<Vec<_>>();
        let mut logits = vec![0.; q.count];
        let mut tokens = 0;
        let mut temperature = 0.;
        // SAFETY: all backing buffers live through evaluation. Each slice has an explicit
        // length; the output holds exactly count logits. C retains no request pointers.
        let status = unsafe {
            d1_eval(
                self.ptr.as_ptr(),
                match q.kind {
                    Kind::Choice => 0,
                    Kind::Score => 1,
                    Kind::Noul => 2,
                },
                inputs.as_ptr(),
                inputs.len(),
                media.as_ptr(),
                media.len(),
                q.audio.into(),
                if self.omni {
                    std::ptr::null()
                } else {
                    labels.as_ptr()
                },
                q.count,
                logits.as_mut_ptr(),
                &mut tokens,
                &mut temperature,
            )
        };
        Prediction::from_status(status, tokens, logits, temperature)
    }
}
impl Prediction {
    fn from_status(
        status: c_int,
        tokens: c_int,
        logits: Vec<f32>,
        temperature: f32,
    ) -> Result<Self, Error> {
        let tokens = u64::try_from(tokens).map_err(|_| Error::Inference)?;
        match status {
            0 if temperature.is_finite()
                && temperature > 0.
                && logits.iter().all(|v| v.is_finite()) =>
            {
                Ok(Prediction {
                    logits,
                    tokens,
                    temperature,
                })
            }
            1 => Err(Error::Invalid),
            2 => Err(Error::TooLong(tokens)),
            _ => Err(Error::Inference),
        }
    }
}
