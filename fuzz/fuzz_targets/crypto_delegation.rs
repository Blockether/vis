#![no_main]

use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    vis_codec_fuzz::budget::run(data, vis_codec_fuzz::crypto_targets::crypto_delegation);
});
