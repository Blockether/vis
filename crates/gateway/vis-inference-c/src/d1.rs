//! In-process D1 inference. Native pointers never escape the owning model.
pub mod generate;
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
#[repr(C)]
struct Request {
    kind: c_int,
    parts: *const *const c_char,
    n_parts: usize,
    labels: *const Label,
    count: usize,
    scores: *mut f32,
    tokens: c_int,
    temperature: f32,
}
unsafe extern "C" {
    fn d1_load_api(dir: *const c_char, generate: bool) -> c_int;
    fn d1_load_media(dir: *const c_char, generate: bool) -> bool;
    fn d1_open(model: *const c_char, projector: *const c_char, omni: c_int) -> *mut c_void;
    fn d1_close(model: *mut c_void);
    fn d1_eval(
        model: *mut c_void,
        questions: *mut Request,
        n: usize,
        media: *const Media,
        n_media: usize,
        audio: c_int,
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
    fn initialize(lib: &Path, generate: bool, media: bool) -> Result<bool, Error> {
        static LOADED: OnceLock<CString> = OnceLock::new();
        if !lib.is_absolute() {
            return Err(Error::Library);
        }
        let dir = path(&lib.canonicalize().map_err(|_| Error::Library)?)?;
        let _guard = crate::LLAMA_INIT.lock().map_err(|_| Error::Library)?;
        // Never mix a new directory's projector library with a live llama ABI.
        if LOADED.get().is_some_and(|loaded| loaded != &dir) {
            return Err(Error::Library);
        }
        // SAFETY: both loaders are serialized and publish disjoint slots once.
        if unsafe { d1_load_api(dir.as_ptr(), generate) } != 0 {
            return Err(Error::Library);
        }
        let dir = LOADED.get_or_init(|| dir);
        // SAFETY: the lock is held and the absolute directory remains live.
        Ok(media && unsafe { d1_load_media(dir.as_ptr(), generate) })
    }
    pub fn open(lib: &Path, model: &Path, projector: &Path, omni: bool) -> Result<Self, Error> {
        if !Self::initialize(lib, false, true)? {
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
    pub fn eval(
        &mut self,
        questions: &[Question<'_>],
        media: &[Vec<u8>],
        audio: bool,
    ) -> Result<Vec<Prediction>, Error> {
        if !(1..=16).contains(&questions.len())
            || media.len() > 4
            || (audio && (!self.omni || media.len() != 1))
        {
            return Err(Error::Invalid);
        }
        let media = media
            .iter()
            .map(|v| Media {
                data: v.as_ptr(),
                len: v.len(),
            })
            .collect::<Vec<_>>();
        let mut buffers = questions
            .iter()
            .map(|q| Buffers::new(q, self.omni))
            .collect::<Result<Vec<_>, _>>()?;
        let mut requests = buffers
            .iter_mut()
            .zip(questions)
            .map(|(b, q)| b.request(&q.kind))
            .collect::<Vec<_>>();
        // SAFETY: buffers owns every allocation referenced by requests. Each output is
        // disjoint and has count floats. The synchronous C call retains no pointers.
        let status = unsafe {
            d1_eval(
                self.ptr.as_ptr(),
                requests.as_mut_ptr(),
                requests.len(),
                media.as_ptr(),
                media.len(),
                audio.into(),
            )
        };
        match status {
            0 => buffers
                .into_iter()
                .zip(requests)
                .map(|(b, r)| Prediction::new(r.tokens, b.logits, r.temperature))
                .collect(),
            1 => Err(Error::Invalid),
            2 => Err(Error::TooLong(
                requests
                    .iter()
                    .map(|r| u64::try_from(r.tokens).unwrap_or_default())
                    .max()
                    .unwrap_or_default(),
            )),
            _ => Err(Error::Inference),
        }
    }
}
struct Buffers {
    _parts: Vec<CString>,
    inputs: Vec<*const c_char>,
    _forms: Vec<Vec<CString>>,
    _ptrs: Vec<Vec<*const c_char>>,
    labels: Vec<Label>,
    logits: Vec<f32>,
}
impl Buffers {
    fn new(q: &Question<'_>, omni: bool) -> Result<Self, Error> {
        if q.parts.is_empty()
            || !(1..=255).contains(&q.count)
            || (!omni && (q.labels.len() != q.count || q.parts.len() > 2))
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
            .collect();
        Ok(Self {
            _parts: parts,
            inputs,
            _forms: forms,
            _ptrs: ptrs,
            labels,
            logits: vec![0.; q.count],
        })
    }
    fn request(&mut self, kind: &Kind) -> Request {
        Request {
            kind: match kind {
                Kind::Choice => 0,
                Kind::Score => 1,
                Kind::Noul => 2,
            },
            parts: self.inputs.as_ptr(),
            n_parts: self.inputs.len(),
            labels: self.labels.as_ptr(),
            count: self.logits.len(),
            scores: self.logits.as_mut_ptr(),
            tokens: 0,
            temperature: 0.,
        }
    }
}
impl Prediction {
    fn new(tokens: c_int, logits: Vec<f32>, temperature: f32) -> Result<Self, Error> {
        if !temperature.is_finite() || temperature <= 0. || !logits.iter().all(|v| v.is_finite()) {
            return Err(Error::Inference);
        }
        Ok(Self {
            tokens: u64::try_from(tokens).map_err(|_| Error::Inference)?,
            logits,
            temperature,
        })
    }
}
