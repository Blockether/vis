//! In-process D3 inference. Native pointers never escape the owning model.
use std::{
    ffi::{CString, c_char, c_int, c_void},
    path::Path,
    ptr::NonNull,
    sync::OnceLock,
};

#[repr(C)]
struct Request {
    kind: c_int,
    parts: *const *const c_char,
    n_parts: usize,
    count: usize,
    scores: *mut f32,
    tokens: c_int,
    temperature: f32,
}
#[repr(C)]
struct Image {
    data: *const u8,
    len: usize,
}
unsafe extern "C" {
    fn d3_load_api(dir: *const c_char) -> c_int;
    fn d3_open(model: *const c_char) -> *mut c_void;
    fn d3_close(model: *mut c_void);
    fn d3_open_projector(model: *mut c_void, path: *const c_char) -> c_int;
    fn d3_eval_images(
        model: *mut c_void,
        questions: *mut Request,
        n: usize,
        images: *const Image,
        n_images: usize,
    ) -> c_int;
    fn d3_eval(model: *mut c_void, questions: *mut Request, n: usize) -> c_int;
}

#[derive(Debug, Clone, Copy)]
pub enum Error {
    Library,
    VisionLibrary,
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
}
// SAFETY: the model owns its context and evaluation requires exclusive access.
unsafe impl Send for Model {}
impl Drop for Model {
    fn drop(&mut self) {
        // SAFETY: this is the only owner of the handle returned by d3_open.
        unsafe { d3_close(self.ptr.as_ptr()) }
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
    pub fn open(lib: &Path, model: &Path) -> Result<Self, Error> {
        static LOADED: OnceLock<CString> = OnceLock::new();
        if !lib.is_absolute() {
            return Err(Error::Library);
        }
        let dir = path(&lib.canonicalize().map_err(|_| Error::Library)?)?;
        {
            let _guard = crate::LLAMA_INIT.lock().map_err(|_| Error::Library)?;
            if LOADED.get().is_some_and(|loaded| loaded != &dir) {
                return Err(Error::Library);
            }
            // SAFETY: initialization is serialized; the C loader caches only success.
            if unsafe { d3_load_api(dir.as_ptr()) } != 0 {
                return Err(Error::Library);
            }
            LOADED.get_or_init(|| dir);
        }
        let model = path(model)?;
        // SAFETY: the loader is ready and the path lives through the call.
        let raw = unsafe { d3_open(model.as_ptr()) };
        Ok(Self {
            ptr: NonNull::new(raw).ok_or(Error::Model)?,
        })
    }
    pub fn eval(&mut self, questions: &[Question<'_>]) -> Result<Vec<Prediction>, Error> {
        self.eval_with_images(questions, &[])
    }

    pub fn open_projector(&mut self, projector: &Path) -> Result<(), Error> {
        let projector = path(projector)?;
        // SAFETY: the live model owns the projector and the C string outlives the call.
        match unsafe { d3_open_projector(self.ptr.as_ptr(), projector.as_ptr()) } {
            0 => Ok(()),
            4 => Err(Error::VisionLibrary),
            5 => Err(Error::Model),
            _ => Err(Error::Inference),
        }
    }

    pub fn eval_with_images(
        &mut self,
        questions: &[Question<'_>],
        images: &[Vec<u8>],
    ) -> Result<Vec<Prediction>, Error> {
        if !(1..=16).contains(&questions.len()) || images.len() > 4 {
            return Err(Error::Invalid);
        }
        let mut buffers = questions
            .iter()
            .map(Buffers::new)
            .collect::<Result<Vec<_>, _>>()?;
        let mut requests = buffers
            .iter_mut()
            .zip(questions)
            .map(|(b, q)| b.request(&q.kind))
            .collect::<Vec<_>>();
        let status = if images.is_empty() {
            // SAFETY: buffers owns the request allocations and disjoint output arrays.
            // The synchronous C call retains no pointers.
            unsafe { d3_eval(self.ptr.as_ptr(), requests.as_mut_ptr(), requests.len()) }
        } else {
            let images = images
                .iter()
                .map(|bytes| Image {
                    data: bytes.as_ptr(),
                    len: bytes.len(),
                })
                .collect::<Vec<_>>();
            // SAFETY: both arrays and their backing buffers live through the synchronous call.
            unsafe {
                d3_eval_images(
                    self.ptr.as_ptr(),
                    requests.as_mut_ptr(),
                    requests.len(),
                    images.as_ptr(),
                    images.len(),
                )
            }
        };
        match status {
            0 => buffers
                .into_iter()
                .zip(requests)
                .map(|(b, r)| Prediction::new(r.tokens, b.logits, r.temperature))
                .collect(),
            1 => Err(Error::Invalid),
            4 => Err(Error::VisionLibrary),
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
    logits: Vec<f32>,
}
impl Buffers {
    fn new(q: &Question<'_>) -> Result<Self, Error> {
        if q.parts.is_empty() || !(1..=64).contains(&q.count) || q.parts.len() > 2 {
            return Err(Error::Invalid);
        }
        let parts = strings(q.parts)?;
        let inputs = pointers(&parts);
        Ok(Self {
            _parts: parts,
            inputs,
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
