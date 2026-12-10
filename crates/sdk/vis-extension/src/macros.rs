// The feature test runs in the SDK crate, not the extension consuming the macro.
#[cfg(feature = "manifest")]
#[doc(hidden)]
#[macro_export]
macro_rules! __vis_tool_declaration {
    ($id:expr, $doc:expr, $args:ty, $result:ty) => {
        fn declaration(&self) -> $crate::Result<$crate::Json> {
            $crate::manifest::tool_declaration::<$args, $result>($id, $doc)
        }
    };
}

#[cfg(not(feature = "manifest"))]
#[doc(hidden)]
#[macro_export]
macro_rules! __vis_tool_declaration {
    ($($token:tt)*) => {};
}

#[cfg(feature = "manifest")]
#[doc(hidden)]
#[macro_export]
macro_rules! __vis_args_schema {
    ($name:ident, [$(#[$attr:meta])*], $fields:tt) => {
        impl $crate::manifest::ExtensionArgs for $name {
            fn schema() -> $crate::Json {
                #[derive(::vis_extension::schemars::JsonSchema)]
                $(#[$attr])*
                #[schemars(crate = "::vis_extension::schemars")]
                #[allow(dead_code)]
                struct VisArgumentSchema $fields
                $crate::manifest::schema::<VisArgumentSchema>()
            }
        }
    };
}

#[cfg(not(feature = "manifest"))]
#[doc(hidden)]
#[macro_export]
macro_rules! __vis_args_schema {
    ($($token:tt)*) => {};
}
