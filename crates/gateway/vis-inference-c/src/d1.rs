//! In-process D1 inference. Native pointers never escape the owning model.
pub mod generate;
use crate::decision::{Kind, Prediction, longest, path, pointers, strings};
use std::{
    ffi::{CString, c_char, c_int, c_void},
    path::Path,
    ptr::NonNull,
    sync::OnceLock,
};

/// `d1_media` in d1.h. The bytes must live as long as the C call.
#[repr(C)]
struct Media {
    data: *const u8,
    len: usize,
}
fn media(files: &[Vec<u8>]) -> Vec<Media> {
    let file = |bytes: &Vec<u8>| Media {
        data: bytes.as_ptr(),
        len: bytes.len(),
    };
    files.iter().map(file).collect()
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
pub struct Question<'a> {
    pub kind: Kind,
    pub parts: &'a [String],
    pub labels: &'a [Vec<String>],
    pub count: usize,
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
impl Model {
    fn initialize(lib: &Path, generate: bool, media: bool) -> Result<bool, Error> {
        static LOADED: OnceLock<CString> = OnceLock::new();
        if !lib.is_absolute() {
            return Err(Error::Library);
        }
        let dir = path(&lib.canonicalize().map_err(|_| Error::Library)?).ok_or(Error::Invalid)?;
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
        let model = path(model).ok_or(Error::Invalid)?;
        let projector = path(projector).ok_or(Error::Invalid)?;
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
        files: &[Vec<u8>],
        audio: bool,
    ) -> Result<Vec<Prediction>, Error> {
        if !(1..=16).contains(&questions.len())
            || files.len() > 4
            || (audio && (!self.omni || files.len() != 1))
        {
            return Err(Error::Invalid);
        }
        let media = media(files);
        let mut buffers = questions
            .iter()
            .map(|q| Buffers::new(q, self.omni))
            .collect::<Result<Vec<_>, _>>()?;
        let mut requests = buffers
            .iter_mut()
            .zip(questions)
            .map(|(b, q)| b.request(q.kind))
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
                .map(|(b, r)| {
                    Prediction::new(r.tokens, b.logits, r.temperature).ok_or(Error::Inference)
                })
                .collect(),
            1 => Err(Error::Invalid),
            2 => Err(Error::TooLong(longest(requests.iter().map(|r| r.tokens)))),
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
        let parts = strings(q.parts).ok_or(Error::Invalid)?;
        let inputs = pointers(&parts);
        let forms = q
            .labels
            .iter()
            .map(|v| strings(v))
            .collect::<Option<Vec<_>>>()
            .ok_or(Error::Invalid)?;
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
    fn request(&mut self, kind: Kind) -> Request {
        Request {
            kind: kind.code(),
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
