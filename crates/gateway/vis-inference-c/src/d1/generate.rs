//! Local GGUF generation. Each call starts with an empty KV cache.
use super::{Error, Media, Model, path};
use std::{
    ffi::{CString, c_char, c_int, c_void},
    path::Path,
    ptr::NonNull,
    sync::atomic::{AtomicBool, Ordering},
};

#[repr(C)]
struct Request {
    prompt: *const c_char,
    media: *const Media,
    count: usize,
    audio: c_int,
    raw: c_int,
    limit: c_int,
    temperature: f32,
    output: *mut u8,
    capacity: c_int,
    written: c_int,
    tokens: c_int,
    generated: c_int,
    cancelled: extern "C" fn(&AtomicBool) -> bool,
    state: *const AtomicBool,
}
unsafe extern "C" {
    fn vis_generate_open(model: *const c_char, projector: *const c_char) -> *mut c_void;
    fn vis_generate(model: *mut c_void, request: *mut Request) -> c_int;
}
extern "C" fn cancelled(state: &AtomicBool) -> bool {
    state.load(Ordering::Relaxed)
}

#[derive(Debug)]
pub struct Generator(Model);
#[derive(Clone, Copy, Debug)]
pub struct Prompt<'a> {
    pub text: &'a str,
    pub media: &'a [Vec<u8>],
    pub audio: bool,
    pub raw: bool,
    pub max_tokens: i32,
    pub temperature: f32,
}
#[derive(Debug)]
pub struct Completion {
    pub text: String,
    pub prompt_tokens: i32,
    pub generated_tokens: i32,
}
impl Generator {
    pub fn open(lib: &Path, model: &Path, projector: Option<&Path>) -> Result<Self, Error> {
        Model::initialize(lib)?;
        let model = path(model)?;
        let projector = projector.map(path).transpose()?;
        let project = projector.as_ref().map_or(std::ptr::null(), |p| p.as_ptr());
        // SAFETY: both paths live through the call; d1_close owns the returned model.
        let raw = unsafe { vis_generate_open(model.as_ptr(), project) };
        Ok(Self(Model {
            ptr: NonNull::new(raw).ok_or(Error::Model)?,
            omni: false,
        }))
    }
    pub fn generate(&mut self, input: Prompt<'_>, state: &AtomicBool) -> Result<Completion, Error> {
        if !(1..=2048).contains(&input.max_tokens)
            || !(0.0..=2.0).contains(&input.temperature)
            || input.text.len() > 65536
            || input.media.len() > 4
            || (input.audio && input.media.len() != 1)
        {
            return Err(Error::Invalid);
        }
        let prompt = CString::new(input.text).map_err(|_| Error::Invalid)?;
        let media = input
            .media
            .iter()
            .map(|bytes| Media {
                data: bytes.as_ptr(),
                len: bytes.len(),
            })
            .collect::<Vec<_>>();
        let mut output = vec![0; 1024 * 1024];
        let mut req = Request {
            prompt: prompt.as_ptr(),
            media: media.as_ptr(),
            count: media.len(),
            audio: input.audio.into(),
            raw: input.raw.into(),
            limit: input.max_tokens,
            temperature: input.temperature,
            output: output.as_mut_ptr(),
            capacity: i32::try_from(output.len()).map_err(|_| Error::Invalid)?,
            written: 0,
            tokens: 0,
            generated: 0,
            cancelled,
            state,
        };
        // SAFETY: the model is exclusive. No pointer outlives this call and writes are capacity-bounded.
        match unsafe { vis_generate(self.0.ptr.as_ptr(), &mut req) } {
            0 => {
                output.truncate(usize::try_from(req.written).map_err(|_| Error::Inference)?);
                Ok(Completion {
                    text: String::from_utf8_lossy(&output).into_owned(),
                    prompt_tokens: req.tokens,
                    generated_tokens: req.generated,
                })
            }
            1 => Err(Error::Invalid),
            2 => Err(Error::TooLong(
                u64::try_from(req.tokens).map_err(|_| Error::Inference)?,
            )),
            _ => Err(Error::Inference),
        }
    }
}
