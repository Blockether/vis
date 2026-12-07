# LLVM function copies in `vis-micro`

This table lists the first 100 functions by copy count. It uses
`cargo-llvm-lines` 0.4.48 and Rust 1.100.1, the workspace release
profile (`opt-level=z`, one codegen unit, fat LTO), and the native
micro bin on macOS arm64. The source has the shared store wait and
packed Unicode tables on `faa6504e`, before the other size8 source cuts.

The command is `cargo llvm-lines --release -p vis-gateway --bin vis-micro
--sort copies`. The compiler emitted the release IR, but the command
stopped before the report. The table comes from the same emitted file
with `cargo llvm-lines --files <file.ll> --sort copies`. The tool skips
the usual LLVM pre-populate passes to count IR definitions, not final
machine code. One name can occur in more than one codegen module and
many of these definitions are removed, folded or inlined before the
binary links. Do not multiply a linked symbol's size by these counts.

The highest copy counts include vector allocation, `Vec<u8>` and string
drop code, copying slices and checking UTF-8. These are shared types in
I/O and JSON. The shared store wait reduces repeated reply polling. The
blocking host task trial shares the tasks, but it does not change the
`Value`, string or buffer types at the wire boundary.

```text
  Lines                  Copies               Function name
  -----                  ------               -------------
  2253450                65432                (TOTAL)
      817 (0.0%,  0.0%)     43 (0.1%,  0.1%)  <alloc[ed648bc639c1e43f]::raw_vec::RawVecInner>::with_capacity_in
      125 (0.0%,  0.0%)     40 (0.1%,  0.1%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::vec::Vec<u8>>
      515 (0.0%,  0.1%)     34 (0.1%,  0.2%)  <u8 as <[_]>::to_vec_in::ConvertVec>::to_vec::<alloc[ed648bc639c1e43f]::alloc::Global>
       87 (0.0%,  0.1%)     32 (0.0%,  0.2%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::string::String>
      725 (0.0%,  0.1%)     30 (0.0%,  0.3%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::io::error::Error>
      243 (0.0%,  0.1%)     27 (0.0%,  0.3%)  <core[7c9a2465c9c3076e]::ops::range::RangeFrom<usize> as core[7c9a2465c9c3076e]::slice::index::SliceIndex<[u8]>>::index
     1344 (0.1%,  0.2%)     24 (0.0%,  0.4%)  core[7c9a2465c9c3076e]::str::validations::next_code_point::<core[7c9a2465c9c3076e]::slice::iter::Iter<u8>>
      199 (0.0%,  0.2%)     24 (0.0%,  0.4%)  <&str as core[7c9a2465c9c3076e]::cmp::PartialEq>::eq
      389 (0.0%,  0.2%)     23 (0.0%,  0.4%)  <alloc[ed648bc639c1e43f]::vec::Vec<u8>>::append_elements
      198 (0.0%,  0.2%)     23 (0.0%,  0.5%)  <<std[fc2dc0e29bad0514]::hash::random::RandomState>::new::KEYS::{K#0}::{closure#1} as core[7c9a2465c9c3076e]::ops::function::FnOnce<(core[7c9a2465c9c3076e]::option::Option<&mut core[7c9a2465c9c3076e]::option::Option<core[7c9a2465c9c3076e]::cell::Cell<(u64, u64)>>>,)>>::call_once
      132 (0.0%,  0.2%)     22 (0.0%,  0.5%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::option::Option<alloc[ed648bc639c1e43f]::string::String>>
       91 (0.0%,  0.2%)     22 (0.0%,  0.5%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::vec::Vec<alloc[ed648bc639c1e43f]::string::String>>
      294 (0.0%,  0.2%)     21 (0.0%,  0.6%)  <[u8]>::split_at
      145 (0.0%,  0.2%)     21 (0.0%,  0.6%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::result::Result<(), core[7c9a2465c9c3076e]::io::error::Error>>
      536 (0.0%,  0.3%)     18 (0.0%,  0.6%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<serde_json[39bfd570e8a284c6]::error::Error>
      324 (0.0%,  0.3%)     18 (0.0%,  0.6%)  <core[7c9a2465c9c3076e]::array::iter::iter_inner::PolymorphicIter<[core[7c9a2465c9c3076e]::mem::maybe_uninit::MaybeUninit<usize>]>>::next
       54 (0.0%,  0.3%)     18 (0.0%,  0.7%)  <&alloc[ed648bc639c1e43f]::alloc::Global as core[7c9a2465c9c3076e]::alloc::Allocator>::deallocate
     1581 (0.1%,  0.3%)     17 (0.0%,  0.7%)  <core[7c9a2465c9c3076e]::str::pattern::TwoWaySearcher>::next::<core[7c9a2465c9c3076e]::str::pattern::MatchOnly>
      238 (0.0%,  0.4%)     17 (0.0%,  0.7%)  <alloc[ed648bc639c1e43f]::vec::Vec<u8>>::push
       51 (0.0%,  0.4%)     17 (0.0%,  0.8%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::vec::Vec<serde_json[39bfd570e8a284c6]::value::Value>>
      291 (0.0%,  0.4%)     16 (0.0%,  0.8%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<serde_json[39bfd570e8a284c6]::value::Value>
       96 (0.0%,  0.4%)     16 (0.0%,  0.8%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::option::Option<serde_json[39bfd570e8a284c6]::value::Value>>
      225 (0.0%,  0.4%)     15 (0.0%,  0.8%)  core[7c9a2465c9c3076e]::ptr::swap_nonoverlapping_bytes::swap_nonoverlapping_chunks::<8usize>
       75 (0.0%,  0.4%)     15 (0.0%,  0.8%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<serde_json[39bfd570e8a284c6]::map::Map<alloc[ed648bc639c1e43f]::string::String, serde_json[39bfd570e8a284c6]::value::Value>>
       45 (0.0%,  0.4%)     15 (0.0%,  0.9%)  <u8 as core[7c9a2465c9c3076e]::slice::cmp::SlicePartialEq<u8>>::equal_same_length
       30 (0.0%,  0.4%)     15 (0.0%,  0.9%)  <&() as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
      308 (0.0%,  0.4%)     14 (0.0%,  0.9%)  <core[7c9a2465c9c3076e]::ops::range::RangeInclusive<usize> as core[7c9a2465c9c3076e]::iter::traits::iterator::Iterator>::next
       28 (0.0%,  0.4%)     14 (0.0%,  0.9%)  <<vis_guest[8cdebd05eac2ee2f]::runtime::Operation as serde_core[a16b8f70ac786c4d]::de::Deserialize>::deserialize::__FieldVisitor as serde_core[a16b8f70ac786c4d]::de::Visitor>::expecting
      774 (0.0%,  0.4%)     13 (0.0%,  1.0%)  <core[7c9a2465c9c3076e]::str::iter::Split<char> as core[7c9a2465c9c3076e]::iter::traits::iterator::Iterator>::next
       65 (0.0%,  0.4%)     13 (0.0%,  1.0%)  <core[7c9a2465c9c3076e]::result::Result<(), core[7c9a2465c9c3076e]::fmt::Error>>::expect
       26 (0.0%,  0.4%)     13 (0.0%,  1.0%)  <<vis_guest[8cdebd05eac2ee2f]::runtime::Operation as serde_core[a16b8f70ac786c4d]::de::Deserialize>::deserialize::__Visitor as serde_core[a16b8f70ac786c4d]::de::Visitor>::expecting
      108 (0.0%,  0.5%)     12 (0.0%,  1.0%)  <alloc[ed648bc639c1e43f]::vec::Vec<u8>>::with_capacity
       84 (0.0%,  0.5%)     12 (0.0%,  1.0%)  <std[fc2dc0e29bad0514]::sys::sync::once_box::OnceBox<std[fc2dc0e29bad0514]::sys::pal::unix::sync::mutex::Mutex>>::get_or_init::<<std[fc2dc0e29bad0514]::sys::sync::mutex::pthread::Mutex>::get::{closure#0}>
       72 (0.0%,  0.5%)     12 (0.0%,  1.0%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::borrow::Cow<str>>
       49 (0.0%,  0.5%)     12 (0.0%,  1.1%)  <core[7c9a2465c9c3076e]::ops::range::RangeTo<usize> as core[7c9a2465c9c3076e]::slice::index::SliceIndex<[u8]>>::index_mut
     1175 (0.1%,  0.5%)     11 (0.0%,  1.1%)  <str>::trim_matches::<<char>::is_whitespace>
      660 (0.0%,  0.5%)     11 (0.0%,  1.1%)  <core[7c9a2465c9c3076e]::hash::sip::Hasher<core[7c9a2465c9c3076e]::hash::sip::Sip13Rounds> as core[7c9a2465c9c3076e]::hash::Hasher>::write
      657 (0.0%,  0.6%)     11 (0.0%,  1.1%)  <std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr as core[7c9a2465c9c3076e]::io::write::Write>::write_all
      319 (0.0%,  0.6%)     11 (0.0%,  1.1%)  core[7c9a2465c9c3076e]::io::error::repr::decode_repr::<&core[7c9a2465c9c3076e]::io::error::Custom, <core[7c9a2465c9c3076e]::io::error::repr::Repr>::data::{closure#0}>
      297 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <core[7c9a2465c9c3076e]::io::write::default_write_fmt::Adapter<std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr> as core[7c9a2465c9c3076e]::fmt::Write>::write_char
      176 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <&core[7c9a2465c9c3076e]::option::Option<u8> as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
      174 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr as core[7c9a2465c9c3076e]::io::write::Write>::write_fmt
      168 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <str>::split::<char>
      166 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <core[7c9a2465c9c3076e]::io::write::default_write_fmt::Adapter<std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr> as core[7c9a2465c9c3076e]::fmt::Write>::write_fmt
      154 (0.0%,  0.6%)     11 (0.0%,  1.2%)  <alloc[ed648bc639c1e43f]::vec::Vec<alloc[ed648bc639c1e43f]::string::String>>::push
      125 (0.0%,  0.6%)     11 (0.0%,  1.3%)  <core[7c9a2465c9c3076e]::io::write::default_write_fmt::Adapter<std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr> as core[7c9a2465c9c3076e]::fmt::Write>::write_str
      121 (0.0%,  0.6%)     11 (0.0%,  1.3%)  <core[7c9a2465c9c3076e]::option::Option<alloc[ed648bc639c1e43f]::string::String>>::as_deref
       77 (0.0%,  0.6%)     11 (0.0%,  1.3%)  <core[7c9a2465c9c3076e]::option::Option<&str>>::map::<alloc[ed648bc639c1e43f]::string::String, <str as alloc[ed648bc639c1e43f]::borrow::ToOwned>::to_owned>
       57 (0.0%,  0.7%)     11 (0.0%,  1.3%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::io::write::default_write_fmt::Adapter<std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr>>
      740 (0.0%,  0.7%)     10 (0.0%,  1.3%)  <hashbrown[72639ba88914a7ce]::raw::RawTableInner>::new_uninitialized::<alloc[ed648bc639c1e43f]::alloc::Global>
      582 (0.0%,  0.7%)     10 (0.0%,  1.3%)  <hashbrown[72639ba88914a7ce]::raw::RawTableInner>::fallible_with_capacity::<alloc[ed648bc639c1e43f]::alloc::Global>
      310 (0.0%,  0.7%)     10 (0.0%,  1.3%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<hashbrown[72639ba88914a7ce]::scopeguard::ScopeGuard<hashbrown[72639ba88914a7ce]::raw::RawTableInner, <hashbrown[72639ba88914a7ce]::raw::RawTableInner>::prepare_resize<alloc[ed648bc639c1e43f]::alloc::Global>::{closure#0}>>
      300 (0.0%,  0.7%)     10 (0.0%,  1.4%)  <str>::split_once::<char>
      170 (0.0%,  0.7%)     10 (0.0%,  1.4%)  core[7c9a2465c9c3076e]::io::write::default_write_fmt::<std[fc2dc0e29bad0514]::sys::stdio::unix::Stderr>
      140 (0.0%,  0.8%)     10 (0.0%,  1.4%)  <alloc[ed648bc639c1e43f]::vec::Vec<serde_json[39bfd570e8a284c6]::value::Value>>::push
      100 (0.0%,  0.8%)     10 (0.0%,  1.4%)  <&u32 as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
       98 (0.0%,  0.8%)     10 (0.0%,  1.4%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::ffi::c_str::CString>
       90 (0.0%,  0.8%)     10 (0.0%,  1.4%)  <&str as core[7c9a2465c9c3076e]::cmp::PartialEq>::ne
       90 (0.0%,  0.8%)     10 (0.0%,  1.5%)  <core[7c9a2465c9c3076e]::ops::range::RangeFrom<usize> as core[7c9a2465c9c3076e]::slice::index::SliceIndex<[u8]>>::index_mut
       80 (0.0%,  0.8%)     10 (0.0%,  1.5%)  <core[7c9a2465c9c3076e]::option::Option<alloc[ed648bc639c1e43f]::string::String> as core[7c9a2465c9c3076e]::clone::Clone>::clone
       58 (0.0%,  0.8%)     10 (0.0%,  1.5%)  <str>::contains::<char>
       50 (0.0%,  0.8%)     10 (0.0%,  1.5%)  <u8 as core[7c9a2465c9c3076e]::slice::cmp::SliceContains>::slice_contains
       40 (0.0%,  0.8%)     10 (0.0%,  1.5%)  <indexmap[cff360e4ae29aeb6]::map::IndexMap<alloc[ed648bc639c1e43f]::string::String, serde_json[39bfd570e8a284c6]::value::Value, std[fc2dc0e29bad0514]::hash::random::RandomState>>::is_empty
       20 (0.0%,  0.8%)     10 (0.0%,  1.5%)  core[7c9a2465c9c3076e]::intrinsics::typed_swap_nonoverlapping::<hashbrown[72639ba88914a7ce]::raw::RawTableInner>
      650 (0.0%,  0.8%)      9 (0.0%,  1.5%)  core[7c9a2465c9c3076e]::str::pattern::simd_contains::{closure#2}
      234 (0.0%,  0.8%)      9 (0.0%,  1.6%)  <<char>::is_whitespace as core[7c9a2465c9c3076e]::str::pattern::MultiCharEq>::matches
      234 (0.0%,  0.8%)      9 (0.0%,  1.6%)  <std[fc2dc0e29bad0514]::sys::thread_local::native::lazy::Storage<core[7c9a2465c9c3076e]::cell::Cell<(u64, u64)>, !>>::get_or_init_slow::<<std[fc2dc0e29bad0514]::hash::random::RandomState>::new::KEYS::__rust_std_internal_init_fn>
      186 (0.0%,  0.8%)      9 (0.0%,  1.6%)  <serde_json[39bfd570e8a284c6]::value::Value as alloc[ed648bc639c1e43f]::string::ToString>::to_string
      162 (0.0%,  0.8%)      9 (0.0%,  1.6%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::str::traits::FromStr>::from_str
      160 (0.0%,  0.9%)      9 (0.0%,  1.6%)  <std[fc2dc0e29bad0514]::sys::sync::once_box::OnceBox<std[fc2dc0e29bad0514]::sys::pal::unix::sync::mutex::Mutex>>::initialize::<<std[fc2dc0e29bad0514]::sys::sync::mutex::pthread::Mutex>::get::{closure#0}>
      144 (0.0%,  0.9%)      9 (0.0%,  1.6%)  <alloc[ed648bc639c1e43f]::vec::Vec<u8> as core[7c9a2465c9c3076e]::cmp::Ord>::cmp
      135 (0.0%,  0.9%)      9 (0.0%,  1.6%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
      135 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <std[fc2dc0e29bad0514]::thread::local::LocalKey<core[7c9a2465c9c3076e]::cell::Cell<(u64, u64)>>>::with::<<std[fc2dc0e29bad0514]::hash::random::RandomState>::new::{closure#0}, std[fc2dc0e29bad0514]::hash::random::RandomState>
      108 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::iter::traits::collect::IntoIterator>::into_iter
       99 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <core[7c9a2465c9c3076e]::option::Option<&str> as core[7c9a2465c9c3076e]::cmp::PartialEq>::eq
       99 (0.0%,  0.9%)      9 (0.0%,  1.7%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<std[fc2dc0e29bad0514]::thread::thread::Thread>
       95 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <core[7c9a2465c9c3076e]::ops::range::Range<usize> as core[7c9a2465c9c3076e]::slice::index::SliceIndex<[u8]>>::index_mut
       70 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <alloc[ed648bc639c1e43f]::vec::Vec<u8> as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
       63 (0.0%,  0.9%)      9 (0.0%,  1.7%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::Binary>::fmt
       63 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::Display>::fmt
       63 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::LowerHex>::fmt
       63 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::Octal>::fmt
       63 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <rustix[85e6f356ea8a3e0d]::backend::fs::types::_::InternalBitFlags as core[7c9a2465c9c3076e]::fmt::UpperHex>::fmt
       55 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <&usize as core[7c9a2465c9c3076e]::fmt::Debug>::fmt
       54 (0.0%,  0.9%)      9 (0.0%,  1.8%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<core[7c9a2465c9c3076e]::option::Option<alloc[ed648bc639c1e43f]::vec::Vec<u8>>>
       27 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <&mut alloc[ed648bc639c1e43f]::vec::Vec<u8> as core[7c9a2465c9c3076e]::io::write::Write>::write_all
       27 (0.0%,  0.9%)      9 (0.0%,  1.8%)  <alloc[ed648bc639c1e43f]::string::String as core[7c9a2465c9c3076e]::cmp::PartialEq>::ne
       27 (0.0%,  0.9%)      9 (0.0%,  1.9%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<alloc[ed648bc639c1e43f]::vec::Vec<&str>>
       27 (0.0%,  0.9%)      9 (0.0%,  1.9%)  core[7c9a2465c9c3076e]::ptr::drop_glue::<std[fc2dc0e29bad0514]::sys::sync::mutex::pthread::Mutex>
       18 (0.0%,  0.9%)      9 (0.0%,  1.9%)  <<vis_providers[e3697a0808781fa8]::canonical::StreamEvent as serde_core[a16b8f70ac786c4d]::de::Deserialize>::deserialize::__FieldVisitor as serde_core[a16b8f70ac786c4d]::de::Visitor>::expecting
      526 (0.0%,  0.9%)      8 (0.0%,  1.9%)  <str>::parse::<u64>
      455 (0.0%,  1.0%)      8 (0.0%,  1.9%)  <str>::replace::<char>
      160 (0.0%,  1.0%)      8 (0.0%,  1.9%)  <core[7c9a2465c9c3076e]::array::iter::iter_inner::PolymorphicIter<[core[7c9a2465c9c3076e]::mem::maybe_uninit::MaybeUninit<&str>]>>::next
      150 (0.0%,  1.0%)      8 (0.0%,  1.9%)  <alloc[ed648bc639c1e43f]::string::String as core[7c9a2465c9c3076e]::fmt::Write>::write_fmt
      116 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <str as core[7c9a2465c9c3076e]::ops::index::Index<core[7c9a2465c9c3076e]::ops::range::RangeFrom<usize>>>::index
      112 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <[alloc[ed648bc639c1e43f]::string::String]>::split_at_mut
       97 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <alloc[ed648bc639c1e43f]::vec::Vec<alloc[ed648bc639c1e43f]::string::String> as core[7c9a2465c9c3076e]::ops::drop::Drop>::drop
       94 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <&std[fc2dc0e29bad0514]::ffi::os_str::OsStr as core[7c9a2465c9c3076e]::cmp::PartialEq>::eq
       88 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <core[7c9a2465c9c3076e]::option::Option<&serde_json[39bfd570e8a284c6]::value::Value>>::and_then::<&str, <serde_json[39bfd570e8a284c6]::value::Value>::as_str>
       85 (0.0%,  1.0%)      8 (0.0%,  2.0%)  <std[fc2dc0e29bad0514]::sys::sync::once_box::OnceBox<std[fc2dc0e29bad0514]::sys::pal::unix::sync::mutex::Mutex> as core[7c9a2465c9c3076e]::ops::drop::Drop>::drop
```
