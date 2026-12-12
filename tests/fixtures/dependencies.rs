// Multi-arm macros from Cargo dependencies, with expansion bodies omitted.
// Each contributed a distinct normalized choice or optional in at least one
// combination of remove_internal() and ungroup() when added. Keep these
// snapshots independent of the installed crates. See NOTICES for attribution.
verify!(
    // aho-corasick-1.1.5/src/tests.rs
    (
        verify_aho_corasick_testconfig,
        r#"macro_rules! testconfig {
    (anchored, $name:ident, $collection:expr, $kind:ident, $with:expr) => {};
    (overlapping, $name:ident, $collection:expr, $kind:ident, $with:expr) => {};
    (stream, $name:ident, $collection:expr, $kind:ident, $with:expr) => {};
    ($name:ident, $collection:expr, $kind:ident, $with:expr) => {};
}"#
    ),
    // anes-0.1.6/src/macros.rs
    (
        verify_anes_sequence,
        r#"macro_rules! sequence {
    ( $(#[$meta:meta])* struct $name:ident => $value:expr ) => {};
    ( $(#[$meta:meta])* enum $name:ident { $( $(#[$variant_meta:meta])* $variant:ident => $variant_value:expr ),* $(,)? } ) => {};
    ( $(#[$meta:meta])* struct $type:ident( $($fields:ty),* $(,)? ) => $write:expr ) => {};
}"#
    ),
    // bitflags-2.13.2/src/lib.rs
    (
        verify_bitflags_bitflags,
        r#"macro_rules! bitflags {
    ( $(#[$outer:meta])* $vis:vis struct $BitFlags:ident: $T:ty { $( $(#[$inner:ident $($args:tt)*])* const $Flag:tt = $value:expr; )* } $($t:tt)* ) => {};
    ( $(#[$outer:meta])* impl $BitFlags:ident: $T:ty { $( $(#[$inner:ident $($args:tt)*])* const $Flag:tt = $value:expr; )* } $($t:tt)* ) => {};
    () => {};
}"#
    ),
    (
        verify_bitflags_bitflags_match,
        r#"macro_rules! __bitflags_match {
    ($operation:expr, { $pattern:expr => { $($body:tt)* } , $($t:tt)+ }) => {};
    ($operation:expr, { $pattern:expr => { $($body:tt)* } $($t:tt)+ }) => {};
    ($operation:expr, { $pattern:expr => $body:expr , $($t:tt)+ }) => {};
    ($operation:expr, { _ => $default:expr $(,)? }) => {};
}"#
    ),
    (
        verify_bitflags_bitflags_flag,
        r#"macro_rules! __bitflags_flag {
    ( { name: _, named: { $($named:tt)* }, unnamed: { $($unnamed:tt)* }, } ) => {};
    ( { name: $Flag:ident, named: { $($named:tt)* }, unnamed: { $($unnamed:tt)* }, } ) => {};
}"#
    ),
    (
        verify_bitflags_bitflags_expr_safe_attrs,
        r#"macro_rules! __bitflags_expr_safe_attrs {
    ( $(#[$inner:ident $($args:tt)*])* { $e:expr } ) => {};
    ( expr: { $e:expr }, attrs: { unprocessed: [ #[cfg $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($expr:tt)*], }, ) => {};
    ( expr: { $e:expr }, attrs: { unprocessed: [ #[$other:ident $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($expr:tt)*], }, ) => {};
    ( expr: { $e:expr }, attrs: { unprocessed: [], processed: [$(#[$expr:ident $($exprargs:tt)*])*], }, ) => {};
}"#
    ),
    (
        verify_bitflags_bitflags_item_safe_attrs,
        r#"macro_rules! __bitflags_item_safe_attrs {
    ( $(#[$inner:ident $($args:tt)*])* { $i:item } ) => {};
    ( item: { $i:item }, attrs: { unprocessed: [ #[bitflags $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($item:tt)*], }, ) => {};
    ( item: { $i:item }, attrs: { unprocessed: [ #[$other:ident $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($item:tt)*], }, ) => {};
    ( item: { $i:item }, attrs: { unprocessed: [], processed: [$(#[$item:ident $($itemargs:tt)*])*], }, ) => {};
}"#
    ),
    (
        verify_bitflags_bitflags_flag_name,
        r#"macro_rules! __bitflags_flag_name {
    ( $(#[$inner:ident $($args:tt)*])* { $vis:vis const _ = _ } ) => {};
    ( $(#[$inner:ident $($args:tt)*])* { $vis:vis const $binding:ident = $name:expr } ) => {};
    ( item: { $vis:vis const $binding:ident = $name:expr }, attrs: { unprocessed: [ #[bitflags(flag_name = $flag_name:expr)] $($attrs_rest:tt)* ], processed: [$($item:tt)*], }, ) => {};
    ( item: { $vis:vis const $binding:ident = $name:expr }, attrs: { unprocessed: [ #[cfg $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($item:tt)*], }, ) => {};
    ( item: { $vis:vis const $binding:ident = $name:expr }, attrs: { unprocessed: [ #[$other:ident $($args:tt)*] $($attrs_rest:tt)* ], processed: [$($item:tt)*], }, ) => {};
    ( item: { $vis:vis const $binding:ident = $name:expr }, attrs: { unprocessed: [], processed: [$(#[$item:ident $($itemargs:tt)*])*], }, ) => {};
}"#
    ),
    // cfg-if-1.0.5/src/lib.rs
    (
        verify_cfg_if_cfg_if,
        r#"macro_rules! cfg_if {
    ( if #[cfg( $($i_meta:tt)+ )] { $( $i_tokens:tt )* } $( else if #[cfg( $($ei_meta:tt)+ )] { $( $ei_tokens:tt )* } )* $( else { $( $e_tokens:tt )* } )? ) => {};
    (@__items ( $( ($($_:tt)*) , )* ) ; ) => {};
    ( @__items ( $( ($($no:tt)+) , )* ) ; (( $( $($yes:tt)+ )? ) ( $( $tokens:tt )* )), $( $rest:tt , )* ) => {};
    (@__temp_group $( $tokens:tt )* ) => {};
}"#
    ),
    // ciborium-0.2.2/src/lib.rs
    (
        verify_ciborium_cbor,
        r#"macro_rules! cbor {
    (@map {$($key:expr => $val:expr),*} $(,)?) => {};
    (@map {$($key:expr => $val:expr),*} { $($nkey:tt)* } => $($next:tt)*) => {};
    (@map {$($key:expr => $val:expr),*} [ $($nkey:tt)* ] => $($next:tt)*) => {};
    (@map {$($key:expr => $val:expr),*} $nkey:expr => { $($nval:tt)* }, $($next:tt)*) => {};
    (@map {$($key:expr => $val:expr),*} $nkey:expr => [ $($nval:tt)* ], $($next:tt)*) => {};
    (@map {$($key:expr => $val:expr),*} $nkey:expr => $nval:expr, $($next:tt)*) => {};
    (@seq [$($val:expr),*] $(,)?) => {};
    (@seq [$($val:expr),*] { $($item:tt)* }, $($next:tt)*) => {};
    (@seq [$($val:expr),*] [ $($item:tt)* ], $($next:tt)*) => {};
    (@seq [$($val:expr),*] $item:expr, $($next:tt)*) => {};
    ({ $($next:tt)* }) => {};
    ([ $($next:tt)* ]) => {};
    ($val:expr) => {};
}"#
    ),
    // clap_builder-4.6.10/src/macros.rs
    (
        verify_clap_builder_crate_authors,
        r#"macro_rules! crate_authors {
    ($sep:expr) => {};
    () => {};
}"#
    ),
    (
        verify_clap_builder_command,
        r#"macro_rules! command {
    () => {};
    ($name:expr) => {};
}"#
    ),
    (
        verify_clap_builder_arg_impl,
        r#"macro_rules! arg_impl {
    ( @string $val:ident ) => {};
    ( @string $val:literal ) => {};
    ( @string $val:tt ) => {};
    ( @string ) => {};
    ( @char $val:ident ) => {};
    ( @char $val:literal ) => {};
    ( @char ) => {};
    ( @arg ($arg:expr) --$long:ident $($tail:tt)* ) => {};
    ( @arg ($arg:expr) --$long:literal $($tail:tt)* ) => {};
    ( @arg ($arg:expr) -$short:ident $($tail:tt)* ) => {};
    ( @arg ($arg:expr) -$short:literal $($tail:tt)* ) => {};
    ( @arg ($arg:expr) <$value_name:ident> $($tail:tt)* ) => {};
    ( @arg ($arg:expr) <$value_name:literal> $($tail:tt)* ) => {};
    ( @arg ($arg:expr) [$value_name:ident] $($tail:tt)* ) => {};
    ( @arg ($arg:expr) [$value_name:literal] $($tail:tt)* ) => {};
    ( @arg ($arg:expr) ... $($tail:tt)* ) => {};
    ( @arg ($arg:expr) $help:literal ) => {};
    ( @arg ($arg:expr) ) => {};
}"#
    ),
    (
        verify_clap_builder_arg,
        r#"macro_rules! arg {
    ( -$($tail:tt)+ ) => {};
    ( $name:ident: $($tail:tt)+ ) => {};
    ( $name:literal: $($tail:tt)+ ) => {};
    ( $($tail:tt)+ ) => {};
}"#
    ),
    // criterion-0.8.2/src/macros.rs
    (
        verify_criterion_criterion_group,
        r#"macro_rules! criterion_group {
    (name = $name:ident; config = $config:expr; targets = $( $target:path ),+ $(,)*) => {};
    ($name:ident, $( $target:path ),+ $(,)*) => {};
}"#
    ),
    // criterion-0.8.2/src/macros_private.rs
    (
        verify_criterion_try_else_return,
        r#"macro_rules! try_else_return {
    ($x:expr) => {};
    ($x:expr, $el:expr) => {};
}"#
    ),
    // either-1.19.0/src/lib.rs
    (
        verify_either_for_both,
        r#"macro_rules! for_both {
    ($value:expr, $pattern:pat => $result:expr) => {};
    ($name:ident => $result:expr) => {};
}"#
    ),
    // find-msvc-tools-0.1.16/src/winapi.rs
    (
        verify_find_msvc_tools_ridl,
        r#"macro_rules! RIDL {
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) {$( fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, )+}) => {};
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) : $pinterface:ident ($pvtbl:ident) { }) => {};
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) : $pinterface:ident ($pvtbl:ident) {$( fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, )+}) => {};
    (@deref $interface:ident $pinterface:ident) => {};
    (@impl $interface:ident {$( fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, )+}) => {};
    (@uuid $interface:ident $l:expr, $w1:expr, $w2:expr, $b1:expr, $b2:expr, $b3:expr, $b4:expr, $b5:expr, $b6:expr, $b7:expr, $b8:expr ) => {};
}"#
    ),
    // itertools-0.13.0/src/impl_macros.rs
    (
        verify_itertools_count_ident,
        r#"macro_rules! count_ident {
    () => {};
    ($i0:ident $($i:ident)*) => {};
}"#
    ),
    // itertools-0.13.0/src/lib.rs
    (
        verify_itertools_iproduct,
        r#"macro_rules! iproduct {
    (@flatten $I:expr,) => {};
    (@flatten $I:expr, $J:expr, $($K:expr,)*) => {};
    () => {};
    ($I:expr $(,)?) => {};
    ($I:expr, $J:expr $(,)?) => {};
    ($I:expr, $J:expr, $($K:expr),+ $(,)?) => {};
}"#
    ),
    (
        verify_itertools_izip,
        r#"macro_rules! izip {
    ( @closure $p:pat => $tup:expr ) => {};
    ( @closure $p:pat => ( $($tup:tt)* ) , $_iter:expr $( , $tail:expr )* ) => {};
    ($first:expr $(,)*) => {};
    ($first:expr, $second:expr $(,)*) => {};
    ( $first:expr $( , $rest:expr )* $(,)* ) => {};
}"#
    ),
    (
        verify_itertools_chain,
        r#"macro_rules! chain {
    () => {};
    ($first:expr $(, $rest:expr )* $(,)?) => {};
}"#
    ),
    // itertools-0.13.0/src/tuple_impl.rs
    (
        verify_itertools_rev_for_each_ident,
        r#"macro_rules! rev_for_each_ident {
    ($m:ident, ) => {};
    ($m:ident, $i0:ident, $($i:ident,)*) => {};
}"#
    ),
    (
        verify_itertools_impl_tuple_collect,
        r#"macro_rules! impl_tuple_collect {
    ($dummy:ident,) => {};
    ($dummy:ident, $($Y:ident,)*) => {};
}"#
    ),
    // libc-0.2.191/src/macros.rs
    (
        verify_libc_cfg_if,
        r#"macro_rules! cfg_if {
    ($( if #[cfg($($meta:meta),*)] { $($it:item)* } ) else * else { $($it2:item)* }) => {};
    ( if #[cfg($($i_met:meta),*)] { $($i_it:item)* } $( else if #[cfg($($e_met:meta),*)] { $($e_it:item)* } )* ) => {};
    (@__items ($($not:meta,)*) ; ) => {};
    (@__items ($($not:meta,)*) ; ( ($($m:meta),*) ($($it:item)*) ), $($rest:tt)*) => {};
    (@__apply $m:meta, $($it:item)*) => {};
}"#
    ),
    (
        verify_libc_s,
        r#"macro_rules! s {
    ($( $(#[$attr:meta])* $pub:vis $t:ident $i:ident { $($field:tt)* } )*) => {};
    (it: $(#[$attr:meta])* $pub:vis union $i:ident { $($field:tt)* }) => {};
    (it: $(#[$attr:meta])* $pub:vis struct $i:ident { $($field:tt)* }) => {};
}"#
    ),
    (
        verify_libc_s_no_extra_traits,
        r#"macro_rules! s_no_extra_traits {
    ($( $(#$attr:tt)* $pub:vis $t:ident $i:ident { $($field:tt)* } )*) => {};
    (it: $(#$attr:tt)* $pub:vis union $i:ident { $($field:tt)* }) => {};
    (it: $(#$attr:tt)* $pub:vis struct $i:ident { $($field:tt)* }) => {};
}"#
    ),
    (
        verify_libc_union_with_debug,
        r#"macro_rules! union_with_debug {
    ( $(#$attr:tt)* $vis:vis union $name:ident { $($body:tt)* } ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #[cfg($($cfg:tt)*)] $($tail:tt)* }, found_default_via_unsafe_zeroed: $found_default:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #[unsafe(union_default_via_zeroed)] $($tail:tt)* }, found_default_via_unsafe_zeroed: $found_default:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #$other:tt $($tail:tt)* }, found_default_via_unsafe_zeroed: $found_default:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { }, found_default_via_unsafe_zeroed: $found_default:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
}"#
    ),
    (
        verify_libc_emit_union_default_via_unsafe_zeroed,
        r#"macro_rules! emit_union_default_via_unsafe_zeroed {
    ( found_default_via_unsafe_zeroed: false, cfg_attrs: { $($cfg_attrs:tt)* }, name: $name:ident, ) => {};
    ( found_default_via_unsafe_zeroed: true, cfg_attrs: { $($cfg_attrs:tt)* }, name: $name:ident, ) => {};
}"#
    ),
    (
        verify_libc_custom_struct,
        r#"macro_rules! custom_struct {
    ( attrs: { $($attrs:tt)* } $(#$attr:tt)* $vis:vis struct $name:ident { $($body:tt)* } ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #[cfg($($cfg:tt)*)] $($tail:tt)* }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #[exhaustive] $($tail:tt)* }, found_exhaustive_attr: $_:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { #$other:tt $($tail:tt)* }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @split_attrs, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, remaining_attrs: { }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, body: { $($body:tt)* }, ) => {};
    ( @struct, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, processed_fields: { $($processed_fields:tt)* }, processed_field_defaults: { $($processed_field_defaults:tt)* }, remaining_fields: { #[custom_default($default:expr)] $(#[$fattr:meta])* $fvis:vis $fname:ident: $fty:ty, $($tail:tt)* }, ) => {};
    ( @struct, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, processed_fields: { $($processed_fields:tt)* }, processed_field_defaults: { $($processed_field_defaults:tt)* }, remaining_fields: { $(#[$fattr:meta])* $fvis:vis $fname:ident: $fty:ty, $($tail:tt)* }, ) => {};
    ( @struct, cfg_attrs: { $($cfg_attrs:tt)* }, other_attrs: { $($other_attrs:tt)* }, found_exhaustive_attr: $found_exhaustive:tt, vis: $vis:vis, name: $name:ident, processed_fields: { $($processed_fields:tt)* }, processed_field_defaults: { $($processed_field_defaults:tt)* }, remaining_fields: { }, ) => {};
}"#
    ),
    (
        verify_libc_emit_struct_definition,
        r#"macro_rules! emit_struct_definition {
    ( found_exhaustive_attr: false, body: { $(#[$attr:meta])* $vis:vis $name:ident { $($field:tt)* } } ) => {};
    ( found_exhaustive_attr: true, body: { $(#[$attr:meta])* $vis:vis $name:ident { $($field:tt)* } } ) => {};
}"#
    ),
    (
        verify_libc_emit_struct_default_body,
        r#"macro_rules! emit_struct_default_body {
    ( found_exhaustive_attr: false, body: { $($field_default:tt)* } ) => {};
    ( found_exhaustive_attr: true, body: { $($field_default:tt)* } ) => {};
}"#
    ),
    (
        verify_libc_c_enum,
        r#"macro_rules! c_enum {
    ($( $(#[repr($repr:ty)])? $vis:vis enum $($ty_name:ident)? $(#$anon:ident)? { $( $(#[$meta:meta])* $field_vis:vis $variant:ident $(= $value:expr)?, )+ } )+) => {};
    (@single; $(#[repr($repr:ty)])? $vis:vis enum $ty_name:ident { $( $(#[$meta:meta])* $field_vis:vis $variant:ident $(= $value:expr)?, )+ } ) => {};
    (@single; $(#[repr($repr:ty)])? $vis:vis enum #anon { $( $(#[$meta:meta])* $field_vis:vis $variant:ident $(= $value:expr)?, )+ } ) => {};
    (@variant; ty: $_ty_name:ty; default: $_idx:expr; variants: [] ) => {};
    ( @variant; ty: $ty_name:ty; default: $default_val:expr; variants: [ $(#[$meta:meta])* $field_vis:vis $variant:ident $(= $value:expr)?, $($tail:tt)* ] ) => {};
    (@ty $repr:ty) => {};
    (@ty) => {};
}"#
    ),
    (
        verify_libc_f,
        r#"macro_rules! f {
    ($( $(#[$attr:meta])* pub $(const $($const_dummy:literal)?)? $(unsafe $($unsafe_dummy:literal)?)? $(safe $($safe_dummy:literal)?)? fn $i:ident ($($arg:ident: $argty:ty),* $(,)?) -> $ret:ty $body:block )+) => {};
    (@single $(#[$attr:meta])* pub $(const $($const_dummy:literal)?)? unsafe fn $i:ident ($($arg:ident: $argty:ty),* $(,)?) -> $ret:ty $body:block ) => {};
    (@single $(#[$attr:meta])* pub $(const $($const_dummy:literal)?)? safe fn $i:ident ($($arg:ident: $argty:ty),* $(,)?) -> $ret:ty $body:block ) => {};
    (@single pub $(const $($const_dummy:literal)?)? fn $i:ident ($($arg:ident: $argty:ty),* $(,)?) -> $ret:ty $body:block ) => {};
}"#
    ),
    (
        verify_libc_deprecated_mach,
        r#"macro_rules! deprecated_mach {
    (pub const $id:ident: $ty:ty = $expr:expr;) => {};
    ($(pub const $id:ident: $ty:ty = $expr:expr;)*) => {};
    (pub type $id:ident = $ty:ty;) => {};
    ($(pub type $id:ident = $ty:ty;)*) => {};
}"#
    ),
    // memchr-2.8.3/src/tests/memchr/prop.rs
    (
        verify_memchr_define_memchr_quickcheck,
        r#"macro_rules! define_memchr_quickcheck {
    ($mod:ident) => {};
    ($mod:ident, $cons:ident) => {};
}"#
    ),
    // num-traits-0.2.19/src/bounds.rs
    (
        verify_num_traits_for_each_tuple,
        r#"macro_rules! for_each_tuple_ {
    ( $m:ident !! ) => {};
    ( $m:ident !! $h:ident, $($t:ident,)* ) => {};
}"#
    ),
    // num-traits-0.2.19/src/cast.rs
    (
        verify_num_traits_impl_as_primitive,
        r#"macro_rules! impl_as_primitive {
    (@ $T: ty => $(#[$cfg:meta])* impl $U: ty ) => {};
    (@ $T: ty => { $( $U: ty ),* } ) => {};
    ($T: ty => { $( $U: ty ),* } ) => {};
}"#
    ),
    // num-traits-0.2.19/src/float.rs
    (
        verify_num_traits_float_const_impl,
        r#"macro_rules! float_const_impl {
    ($(#[$doc:meta] $constant:ident,)+) => {};
    (@float $T:ident, $($constant:ident,)+) => {};
}"#
    ),
    // num-traits-0.2.19/src/macros.rs
    (
        verify_num_traits_forward,
        r#"macro_rules! forward {
    ($( Self :: $method:ident ( self $( , $arg:ident : $ty:ty )* ) -> $ret:ty ; )*) => {};
    ($( $base:ident :: $method:ident ( self $( , $arg:ident : $ty:ty )* ) -> $ret:ty ; )*) => {};
    ($( $base:ident :: $method:ident ( $( $arg:ident : $ty:ty ),* ) -> $ret:ty ; )*) => {};
    ($( $imp:path as $method:ident ( self $( , $arg:ident : $ty:ty )* ) -> $ret:ty ; )*) => {};
}"#
    ),
    // num-traits-0.2.19/src/ops/wrapping.rs
    (
        verify_num_traits_wrapping_impl,
        r#"macro_rules! wrapping_impl {
    ($trait_name:ident, $method:ident, $t:ty) => {};
    ($trait_name:ident, $method:ident, $t:ty, $rhs:ty) => {};
}"#
    ),
    // num-traits-0.2.19/src/pow.rs
    (
        verify_num_traits_pow_impl,
        r#"macro_rules! pow_impl {
    ($t:ty) => {};
    ($t:ty, $rhs:ty) => {};
    ($t:ty, $rhs:ty, $desired_rhs:ty, $method:expr) => {};
}"#
    ),
    // quote-1.0.47/src/format.rs
    (
        verify_quote_format_ident,
        r#"macro_rules! format_ident {
    ($fmt:expr) => {};
    ($fmt:expr, $($rest:tt)*) => {};
}"#
    ),
    (
        verify_quote_format_ident_impl,
        r#"macro_rules! format_ident_impl {
    ([$span:expr, $($fmt:tt)*]) => {};
    ([$old:expr, $($fmt:tt)*] span = $span:expr) => {};
    ([$old:expr, $($fmt:tt)*] span = $span:expr, $($rest:tt)*) => {};
    ([$span:expr, $($fmt:tt)*] $name:ident = $arg:expr) => {};
    ([$span:expr, $($fmt:tt)*] $name:ident = $arg:expr, $($rest:tt)*) => {};
    ([$span:expr, $($fmt:tt)*] $arg:expr) => {};
    ([$span:expr, $($fmt:tt)*] $arg:expr, $($rest:tt)*) => {};
}"#
    ),
    // quote-1.0.47/src/lib.rs
    (
        verify_quote_quote,
        r#"macro_rules! quote {
    () => {};
    ($tt:tt) => {};
    (# $var:ident) => {};
    ($tt1:tt $tt2:tt) => {};
    ($($tt:tt)*) => {};
}"#
    ),
    (
        verify_quote_quote_spanned_with_expanded_span,
        r#"macro_rules! quote_spanned_with_expanded_span {
    ($span:ident) => {};
    ($span:ident $tt:tt) => {};
    ($span:ident # $var:ident) => {};
    ($span:ident $tt1:tt $tt2:tt) => {};
    ($span:ident $($tt:tt)*) => {};
}"#
    ),
    (
        verify_quote_pounded_var_with_context,
        r#"macro_rules! pounded_var_with_context {
    ($call:ident! $extra:tt $b1:tt ( $($inner:tt)* )) => {};
    ($call:ident! $extra:tt $b1:tt [ $($inner:tt)* ]) => {};
    ($call:ident! $extra:tt $b1:tt { $($inner:tt)* }) => {};
    ($call:ident!($($extra:tt)*) # $var:ident) => {};
    ($call:ident! $extra:tt $b1:tt $curr:tt) => {};
}"#
    ),
    (
        verify_quote_quote_token_with_context,
        r#"macro_rules! quote_token_with_context {
    ($tokens:ident $b3:tt $b2:tt $b1:tt @ $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt $b1:tt (#) ( $($inner:tt)* ) * $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt # (( $($inner:tt)* )) * $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt # ( $($inner:tt)* ) (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt $b1:tt (#) ( $($inner:tt)* ) $sep:tt *) => {};
    ($tokens:ident $b3:tt $b2:tt # (( $($inner:tt)* )) $sep:tt * $a3:tt) => {};
    ($tokens:ident $b3:tt # ( $($inner:tt)* ) ($sep:tt) * $a2:tt $a3:tt) => {};
    ($tokens:ident # ( $($inner:tt)* ) * (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident # ( $($inner:tt)* ) $sep:tt (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt $b1:tt (#) $var:ident $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt # ($var:ident) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $b3:tt $b2:tt $b1:tt ($curr:tt) $a1:tt $a2:tt $a3:tt) => {};
}"#
    ),
    (
        verify_quote_quote_token_with_context_spanned,
        r#"macro_rules! quote_token_with_context_spanned {
    ($tokens:ident $span:ident $b3:tt $b2:tt $b1:tt @ $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt $b1:tt (#) ( $($inner:tt)* ) * $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt # (( $($inner:tt)* )) * $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt # ( $($inner:tt)* ) (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt $b1:tt (#) ( $($inner:tt)* ) $sep:tt *) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt # (( $($inner:tt)* )) $sep:tt * $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt # ( $($inner:tt)* ) ($sep:tt) * $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident # ( $($inner:tt)* ) * (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident # ( $($inner:tt)* ) $sep:tt (*) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt $b1:tt (#) $var:ident $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt # ($var:ident) $a1:tt $a2:tt $a3:tt) => {};
    ($tokens:ident $span:ident $b3:tt $b2:tt $b1:tt ($curr:tt) $a1:tt $a2:tt $a3:tt) => {};
}"#
    ),
    (
        verify_quote_quote_token,
        r#"macro_rules! quote_token {
    ($ident:ident $tokens:ident) => {};
    (:: $tokens:ident) => {};
    (( $($inner:tt)* ) $tokens:ident) => {};
    ([ $($inner:tt)* ] $tokens:ident) => {};
    ({ $($inner:tt)* } $tokens:ident) => {};
    (# $tokens:ident) => {};
    (, $tokens:ident) => {};
    (. $tokens:ident) => {};
    (; $tokens:ident) => {};
    (: $tokens:ident) => {};
    (+ $tokens:ident) => {};
    (+= $tokens:ident) => {};
    (& $tokens:ident) => {};
    (&& $tokens:ident) => {};
    (&= $tokens:ident) => {};
    (@ $tokens:ident) => {};
    (! $tokens:ident) => {};
    (^ $tokens:ident) => {};
    (^= $tokens:ident) => {};
    (/ $tokens:ident) => {};
    (/= $tokens:ident) => {};
    (.. $tokens:ident) => {};
    (... $tokens:ident) => {};
    (..= $tokens:ident) => {};
    (= $tokens:ident) => {};
    (== $tokens:ident) => {};
    (>= $tokens:ident) => {};
    (> $tokens:ident) => {};
    (<= $tokens:ident) => {};
    (< $tokens:ident) => {};
    (*= $tokens:ident) => {};
    (!= $tokens:ident) => {};
    (| $tokens:ident) => {};
    (|= $tokens:ident) => {};
    (|| $tokens:ident) => {};
    (? $tokens:ident) => {};
    (-> $tokens:ident) => {};
    (<- $tokens:ident) => {};
    (% $tokens:ident) => {};
    (%= $tokens:ident) => {};
    (=> $tokens:ident) => {};
    (<< $tokens:ident) => {};
    (<<= $tokens:ident) => {};
    (>> $tokens:ident) => {};
    (>>= $tokens:ident) => {};
    (* $tokens:ident) => {};
    (- $tokens:ident) => {};
    (-= $tokens:ident) => {};
    ($lifetime:lifetime $tokens:ident) => {};
    (_ $tokens:ident) => {};
    ($other:tt $tokens:ident) => {};
}"#
    ),
    (
        verify_quote_quote_token_spanned,
        r#"macro_rules! quote_token_spanned {
    ($ident:ident $tokens:ident $span:ident) => {};
    (:: $tokens:ident $span:ident) => {};
    (( $($inner:tt)* ) $tokens:ident $span:ident) => {};
    ([ $($inner:tt)* ] $tokens:ident $span:ident) => {};
    ({ $($inner:tt)* } $tokens:ident $span:ident) => {};
    (# $tokens:ident $span:ident) => {};
    (, $tokens:ident $span:ident) => {};
    (. $tokens:ident $span:ident) => {};
    (; $tokens:ident $span:ident) => {};
    (: $tokens:ident $span:ident) => {};
    (+ $tokens:ident $span:ident) => {};
    (+= $tokens:ident $span:ident) => {};
    (& $tokens:ident $span:ident) => {};
    (&& $tokens:ident $span:ident) => {};
    (&= $tokens:ident $span:ident) => {};
    (@ $tokens:ident $span:ident) => {};
    (! $tokens:ident $span:ident) => {};
    (^ $tokens:ident $span:ident) => {};
    (^= $tokens:ident $span:ident) => {};
    (/ $tokens:ident $span:ident) => {};
    (/= $tokens:ident $span:ident) => {};
    (.. $tokens:ident $span:ident) => {};
    (... $tokens:ident $span:ident) => {};
    (..= $tokens:ident $span:ident) => {};
    (= $tokens:ident $span:ident) => {};
    (== $tokens:ident $span:ident) => {};
    (>= $tokens:ident $span:ident) => {};
    (> $tokens:ident $span:ident) => {};
    (<= $tokens:ident $span:ident) => {};
    (< $tokens:ident $span:ident) => {};
    (*= $tokens:ident $span:ident) => {};
    (!= $tokens:ident $span:ident) => {};
    (| $tokens:ident $span:ident) => {};
    (|= $tokens:ident $span:ident) => {};
    (|| $tokens:ident $span:ident) => {};
    (? $tokens:ident $span:ident) => {};
    (-> $tokens:ident $span:ident) => {};
    (<- $tokens:ident $span:ident) => {};
    (% $tokens:ident $span:ident) => {};
    (%= $tokens:ident $span:ident) => {};
    (=> $tokens:ident $span:ident) => {};
    (<< $tokens:ident $span:ident) => {};
    (<<= $tokens:ident $span:ident) => {};
    (>> $tokens:ident $span:ident) => {};
    (>>= $tokens:ident $span:ident) => {};
    (* $tokens:ident $span:ident) => {};
    (- $tokens:ident $span:ident) => {};
    (-= $tokens:ident $span:ident) => {};
    ($lifetime:lifetime $tokens:ident $span:ident) => {};
    (_ $tokens:ident $span:ident) => {};
    ($other:tt $tokens:ident $span:ident) => {};
}"#
    ),
    // quote-1.0.47/src/runtime.rs
    (
        verify_quote_push_punct,
        r#"macro_rules! push_punct {
    ($name:ident $spanned:ident $char1:tt) => {};
    ($name:ident $spanned:ident $char1:tt $char2:tt) => {};
    ($name:ident $spanned:ident $char1:tt $char2:tt $char3:tt) => {};
}"#
    ),
    // r-efi-6.0.0/src/base.rs
    (
        verify_r_efi_eficall,
        r#"macro_rules! eficall {
    (@munch(($($prefix:tt)*),(pub $($suffix:tt)*))) => {};
    (@munch(($($prefix:tt)*),(unsafe $($suffix:tt)*))) => {};
    (@munch(($($prefix:tt)*),($($suffix:tt)*))) => {};
    ($($arg:tt)*) => {};
}"#
    ),
    // regex-automata-0.4.19/src/util/interpolate.rs
    (
        verify_regex_automata_find,
        r#"macro_rules! find {
    ($name:ident, $text:expr) => {};
    ($name:ident, $text:expr, $capref:expr) => {};
}"#
    ),
    // rustix-1.1.6/src/backend/linux_raw/arch/mod.rs
    (
        verify_rustix_syscall,
        r#"macro_rules! syscall {
    ($nr:ident) => {};
    ($nr:ident, $a0:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr, $a2:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr, $a2:expr, $a3:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr, $a2:expr, $a3:expr, $a4:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr, $a2:expr, $a3:expr, $a4:expr, $a5:expr) => {};
    ($nr:ident, $a0:expr, $a1:expr, $a2:expr, $a3:expr, $a4:expr, $a5:expr, $a6:expr) => {};
}"#
    ),
    // rustix-1.1.6/src/net/send_recv/msg.rs
    (
        verify_rustix_cmsg_space,
        r#"macro_rules! cmsg_space {
    (ScmRights($len:expr)) => {};
    (ScmCredentials($len:expr)) => {};
    (TxTime($len:expr)) => {};
    ($firstid:ident($firstex:expr), $($restid:ident($restex:expr)),*) => {};
}"#
    ),
    // serde-1.0.229/src/core/de/impls.rs
    (
        verify_serde_impl_deserialize_num,
        r#"macro_rules! impl_deserialize_num {
    ($primitive:ident, $nonzero:ident, $deserialize:ident $($method:ident!($($val:ident : $visit:ident)*);)*) => {};
    ($primitive:ident, $deserialize:ident $($method:ident!($($val:ident : $visit:ident)*);)*) => {};
}"#
    ),
    (
        verify_serde_num_self,
        r#"macro_rules! num_self {
    ($ty:ident : $visit:ident) => {};
    (nonzero $primitive:ident $ty:ident : $visit:ident) => {};
    (saturating $primitive:ident $ty:ident : $visit:ident) => {};
}"#
    ),
    // serde-1.0.229/src/core/macros.rs
    (
        verify_serde_forward_to_deserialize_any,
        r#"macro_rules! forward_to_deserialize_any {
    (<$visitor:ident: Visitor<$lifetime:tt>> $($func:ident)*) => {};
    ($($func:ident)*) => {};
}"#
    ),
    (
        verify_serde_forward_to_deserialize_any_helper,
        r#"macro_rules! forward_to_deserialize_any_helper {
    (bool<$l:tt, $v:ident>) => {};
    (i8<$l:tt, $v:ident>) => {};
    (i16<$l:tt, $v:ident>) => {};
    (i32<$l:tt, $v:ident>) => {};
    (i64<$l:tt, $v:ident>) => {};
    (i128<$l:tt, $v:ident>) => {};
    (u8<$l:tt, $v:ident>) => {};
    (u16<$l:tt, $v:ident>) => {};
    (u32<$l:tt, $v:ident>) => {};
    (u64<$l:tt, $v:ident>) => {};
    (u128<$l:tt, $v:ident>) => {};
    (f32<$l:tt, $v:ident>) => {};
    (f64<$l:tt, $v:ident>) => {};
    (char<$l:tt, $v:ident>) => {};
    (str<$l:tt, $v:ident>) => {};
    (string<$l:tt, $v:ident>) => {};
    (bytes<$l:tt, $v:ident>) => {};
    (byte_buf<$l:tt, $v:ident>) => {};
    (option<$l:tt, $v:ident>) => {};
    (unit<$l:tt, $v:ident>) => {};
    (unit_struct<$l:tt, $v:ident>) => {};
    (newtype_struct<$l:tt, $v:ident>) => {};
    (seq<$l:tt, $v:ident>) => {};
    (tuple<$l:tt, $v:ident>) => {};
    (tuple_struct<$l:tt, $v:ident>) => {};
    (map<$l:tt, $v:ident>) => {};
    (struct<$l:tt, $v:ident>) => {};
    (enum<$l:tt, $v:ident>) => {};
    (identifier<$l:tt, $v:ident>) => {};
    (ignored_any<$l:tt, $v:ident>) => {};
}"#
    ),
    // serde-1.0.229/src/core/private/doc.rs
    (
        verify_serde_serialize_unimplemented_helper,
        r#"macro_rules! __serialize_unimplemented_helper {
    (bool) => {};
    (i8) => {};
    (i16) => {};
    (i32) => {};
    (i64) => {};
    (u8) => {};
    (u16) => {};
    (u32) => {};
    (u64) => {};
    (f32) => {};
    (f64) => {};
    (char) => {};
    (str) => {};
    (bytes) => {};
    (none) => {};
    (some) => {};
    (unit) => {};
    (unit_struct) => {};
    (unit_variant) => {};
    (newtype_struct) => {};
    (newtype_variant) => {};
    (seq) => {};
    (tuple) => {};
    (tuple_struct) => {};
    (tuple_variant) => {};
    (map) => {};
    (struct) => {};
    (struct_variant) => {};
}"#
    ),
    // serde_json-1.0.154/src/de.rs
    (
        verify_serde_json_deserialize_number,
        r#"macro_rules! deserialize_number {
    ($method:ident) => {};
    ($method:ident, $using:ident) => {};
}"#
    ),
    (
        verify_serde_json_deserialize_numeric_key,
        r#"macro_rules! deserialize_numeric_key {
    ($method:ident) => {};
    ($method:ident, $delegate:ident) => {};
}"#
    ),
    // serde_json-1.0.154/src/macros.rs
    (
        verify_serde_json_json_internal,
        r#"macro_rules! json_internal {
    (@array [$($elems:expr,)*]) => {};
    (@array [$($elems:expr),*]) => {};
    (@array [$($elems:expr,)*] null $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] true $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] false $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] [$($array:tt)*] $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] {$($map:tt)*} $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] $next:expr, $($rest:tt)*) => {};
    (@array [$($elems:expr,)*] $last:expr) => {};
    (@array [$($elems:expr),*] , $($rest:tt)*) => {};
    (@array [$($elems:expr),*] $unexpected:tt $($rest:tt)*) => {};
    (@object $object:ident () () ()) => {};
    (@object $object:ident [$($key:tt)+] ($value:expr) , $($rest:tt)*) => {};
    (@object $object:ident [$($key:tt)+] ($value:expr) $unexpected:tt $($rest:tt)*) => {};
    (@object $object:ident [$($key:tt)+] ($value:expr)) => {};
    (@object $object:ident ($($key:tt)+) (: null $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: true $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: false $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: [$($array:tt)*] $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: {$($map:tt)*} $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: $value:expr , $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (: $value:expr) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) (:) $copy:tt) => {};
    (@object $object:ident ($($key:tt)+) () $copy:tt) => {};
    (@object $object:ident () (: $($rest:tt)*) ($colon:tt $($copy:tt)*)) => {};
    (@object $object:ident ($($key:tt)*) (, $($rest:tt)*) ($comma:tt $($copy:tt)*)) => {};
    (@object $object:ident () (($key:expr) : $($rest:tt)*) $copy:tt) => {};
    (@object $object:ident ($($key:tt)*) (: $($unexpected:tt)+) $copy:tt) => {};
    (@object $object:ident ($($key:tt)*) ($tt:tt $($rest:tt)*) $copy:tt) => {};
    (null) => {};
    (true) => {};
    (false) => {};
    ([]) => {};
    ([ $($tt:tt)+ ]) => {};
    ({}) => {};
    ({ $($tt:tt)+ }) => {};
    ($other:expr) => {};
}"#
    ),
    // serde_json-1.0.154/src/number.rs
    (
        verify_serde_json_deserialize_any,
        r#"macro_rules! deserialize_any {
    (@expand [$($num_string:tt)*]) => {};
    (owned) => {};
    (ref) => {};
}"#
    ),
    // smallvec-1.16.6/src/lib.rs
    (
        verify_smallvec_smallvec,
        r#"macro_rules! smallvec {
    (@one $x:expr) => {};
    () => {};
    ($elem:expr; $n:expr) => {};
    ($($x:expr),+$(,)?) => {};
}"#
    ),
    (
        verify_smallvec_smallvec_inline,
        r#"macro_rules! smallvec_inline {
    (@one $x:expr) => {};
    ($elem:expr; $n:expr) => {};
    ($($x:expr),+ $(,)?) => {};
}"#
    ),
    (
        verify_smallvec_debug_unreachable,
        r#"macro_rules! debug_unreachable {
    () => {};
    ($e:expr) => {};
}"#
    ),
    // syn-2.0.119/src/macros.rs
    (
        verify_syn2_ast_struct,
        r#"macro_rules! ast_struct {
    ( $(#[$attr:meta])* $pub:ident $struct:ident $name:ident #full $body:tt ) => {};
    ( $(#[$attr:meta])* $pub:ident $struct:ident $name:ident $body:tt ) => {};
}"#
    ),
    (
        verify_syn2_ast_enum_from_struct,
        r#"macro_rules! ast_enum_from_struct {
    ($name:ident::Verbatim, $member:ident) => {};
    ($name:ident::$variant:ident, $member:ident) => {};
}"#
    ),
    (
        verify_syn2_generate_to_tokens,
        r#"macro_rules! generate_to_tokens {
    ( ($($arms:tt)*) $tokens:ident $name:ident { $(#[cfg $cfg_attr:tt])* $(#[doc $($doc_attr:tt)*])* $variant:ident, $($next:tt)* } ) => {};
    ( ($($arms:tt)*) $tokens:ident $name:ident { $(#[cfg $cfg_attr:tt])* $(#[doc $($doc_attr:tt)*])* $variant:ident($member:ident), $($next:tt)* } ) => {};
    (($($arms:tt)*) $tokens:ident $name:ident {}) => {};
}"#
    ),
    (
        verify_syn2_check_keyword_matches,
        r#"macro_rules! check_keyword_matches {
    (enum enum) => {};
    (pub pub) => {};
    (struct struct) => {};
}"#
    ),
    // syn-2.0.119/src/parse_macro_input.rs
    (
        verify_syn2_parse_macro_input,
        r#"macro_rules! parse_macro_input {
    ($tokenstream:ident as $ty:ty) => {};
    ($tokenstream:ident with $parser:path) => {};
    ($tokenstream:ident) => {};
}"#
    ),
    // syn-2.0.119/src/token.rs
    (
        verify_syn2_impl_deref_if_len_is_1,
        r#"macro_rules! impl_deref_if_len_is_1 {
    ($name:ident/1) => {};
    ($name:ident/$len:literal) => {};
}"#
    ),
    // syn-3.0.10/src/macros.rs
    (
        verify_syn3_generate_to_tokens,
        r#"macro_rules! generate_to_tokens {
    ( ($($arms:tt)*) $tokens:ident $name:ident { $(#[doc $($doc_attr:tt)*])* $(#[cfg_attr $cfg_attr:tt])* $variant:ident, $($next:tt)* } ) => {};
    ( ($($arms:tt)*) $tokens:ident $name:ident { $(#[doc $($doc_attr:tt)*])* $(#[cfg_attr $cfg_attr:tt])* $variant:ident($member:ident), $($next:tt)* } ) => {};
    (($($arms:tt)*) $tokens:ident $name:ident {}) => {};
}"#
    ),
    // winapi-0.3.9/src/macros.rs
    (
        verify_winapi_ridl,
        r#"macro_rules! RIDL {
    (#[uuid($l:expr, $w1:expr, $w2:expr, $b1:expr, $b2:expr, $b3:expr, $b4:expr, $b5:expr, $b6:expr, $b7:expr, $b8:expr)] class $class:ident;) => {};
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) {$( $(#[$($attrs:tt)*])* fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, )+}) => {};
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) : $pinterface:ident ($pvtbl:ident) {}) => {};
    (#[uuid($($uuid:expr),+)] interface $interface:ident ($vtbl:ident) : $pinterface:ident ($pvtbl:ident) {$( $(#[$($attrs:tt)*])* fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, )+}) => {};
    (@deref $interface:ident $pinterface:ident) => {};
    (@method fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty) => {};
    (@method #[fixme] fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty) => {};
    (@vtbl $interface:ident $vtbl:ident ($($fields:tt)*) $(fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty,)* ) => {};
    (@vtbl $interface:ident $vtbl:ident ($($fields:tt)*) fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, $($tail:tt)*) => {};
    (@vtbl $interface:ident $vtbl:ident ($($fields:tt)*) #[fixme] fn $method:ident($($p:ident : $t:ty,)*) -> $rtr:ty, $($tail:tt)*) => {};
    (@uuid $interface:ident $l:expr, $w1:expr, $w2:expr, $b1:expr, $b2:expr, $b3:expr, $b4:expr, $b5:expr, $b6:expr, $b7:expr, $b8:expr ) => {};
    (@item $thing:item) => {};
}"#
    ),
    (
        verify_winapi_union,
        r#"macro_rules! UNION {
    ($(#[$attrs:meta])* union $name:ident { [$stype:ty; $ssize:expr], $($variant:ident $variant_mut:ident: $ftype:ty,)+ }) => {};
    ($(#[$attrs:meta])* union $name:ident { [$stype32:ty; $ssize32:expr] [$stype64:ty; $ssize64:expr], $($variant:ident $variant_mut:ident: $ftype:ty,)+ }) => {};
}"#
    ),
    (
        verify_winapi_enum,
        r#"macro_rules! ENUM {
    {enum $name:ident { $($variant:ident = $value:expr,)+ }} => {};
    {enum $name:ident { $variant:ident = $value:expr, $($rest:tt)* }} => {};
    {enum $name:ident { $variant:ident, $($rest:tt)* }} => {};
    {@gen $name:ident $base:ident,} => {};
    {@gen $name:ident $base:ident, $variant:ident = $value:expr, $($rest:tt)*} => {};
    {@gen $name:ident $base:ident, $variant:ident, $($rest:tt)*} => {};
}"#
    ),
    (
        verify_winapi_struct,
        r#"macro_rules! STRUCT {
    (#[debug] $($rest:tt)*) => {};
    ($(#[$attrs:meta])* struct $name:ident { $($field:ident: $ftype:ty,)+ }) => {};
}"#
    ),
    (
        verify_winapi_fn,
        r#"macro_rules! FN {
    (stdcall $func:ident($($t:ty,)*) -> $ret:ty) => {};
    (stdcall $func:ident($($p:ident: $t:ty,)*) -> $ret:ty) => {};
    (cdecl $func:ident($($t:ty,)*) -> $ret:ty) => {};
    (cdecl $func:ident($($p:ident: $t:ty,)*) -> $ret:ty) => {};
}"#
    ),
    // zerocopy-0.8.66/src/byteorder.rs
    (
        verify_zerocopy_impl_dbg_traits,
        r#"macro_rules! impl_dbg_traits {
    ($name:ident, $native:ident, "floating point number") => {};
    ($name:ident, $native:ident, "unsigned integer") => {};
    ($name:ident, $native:ident, "signed integer") => {};
    ($name:ident, $native:ident, @all_types) => {};
}"#
    ),
    (
        verify_zerocopy_impl_ops_traits,
        r#"macro_rules! impl_ops_traits {
    ($name:ident, $native:ident, "floating point number") => {};
    ($name:ident, $native:ident, "unsigned integer") => {};
    ($name:ident, $native:ident, "signed integer") => {};
    ($name:ident, $native:ident, @signed_unsigned_integer) => {};
    ($name:ident, $native:ident, @signed_integer_floating_point) => {};
    ($name:ident, $native:ident, @all_types) => {};
    (@with_byteorder_swap $name:ident, $native:ident, $trait:ident, $method:ident, $trait_assign:ident, $method_assign:ident) => {};
    (@without_byteorder_swap $name:ident, $native:ident, $trait:ident, $method:ident, $trait_assign:ident, $method_assign:ident) => {};
}"#
    ),
    (
        verify_zerocopy_define_max_value_constant,
        r#"macro_rules! define_max_value_constant {
    ($name:ident, $bytes:expr, "unsigned integer") => {};
    ($name:ident, $bytes:expr, "signed integer") => {};
    ($name:ident, $bytes:expr, "floating point number") => {};
}"#
    ),
    (
        verify_zerocopy_define_float_conversion,
        r#"macro_rules! define_float_conversion {
    ($ty:ty, $bits:ident, $bytes:expr, $mod:ident) => {};
    ($ty:ty, $bits:ident, $bytes:expr, $from:ident, $to:ident) => {};
}"#
    ),
    (
        verify_zerocopy_module,
        r#"macro_rules! module {
    ($name:ident, $trait:ident, $endianness_str:expr) => {};
    (@ty $ty:ident, $trait:ident, $desc_str:expr, $endianness_str:expr) => {};
}"#
    ),
    (
        verify_zerocopy_impl_byte_order_type_unsigned,
        r#"macro_rules! impl_byte_order_type_unsigned {
    ($name:ident, unsigned) => {};
    ($name:ident, signed) => {};
}"#
    ),
    (
        verify_zerocopy_impl_traits,
        r#"macro_rules! impl_traits {
    ($name:ident, $native:ident, $sign:ident $(, @$float:ident)?) => {};
    (@float_dependent_methods) => {};
    (@float_dependent_methods @float) => {};
}"#
    ),
    (
        verify_zerocopy_byteorder,
        r#"macro_rules! test {
    ( @binary $trait:ident, $method:ident $([$checked_method:ident])?, $trait_assign:ident, $method_assign:ident, $($call_for_macros:ident),* ) => {};
    ( @unary $trait:ident, $method:ident, $($call_for_macros:ident),* ) => {};
}"#
    ),
    // zerocopy-0.8.66/src/impls.rs
    (
        verify_zerocopy_impl_tuple,
        r#"macro_rules! impl_tuple {
    ($($T:ident $I:tt),+ $(,)?) => {};
    (@all [$($head_T:ident $head_I:tt)*] [$next_T:ident $next_I:tt $($tail:tt)*]) => {};
    (@all [$($head_T:ident $head_I:tt)*] []) => {};
    (@variants [$($AllT:ident $AllI:tt)+] [$($BeforeT:ident)*] [$CurrT:ident $CurrI:tt $($AfterT:ident $AfterI:tt)*] ) => {};
    (@variants [$($AllT:ident $AllI:tt)+] [$($BeforeT:ident)*] []) => {};
}"#
    ),
    (
        verify_zerocopy_impl_try_from_bytes_testable,
        r#"macro_rules! impl_try_from_bytes_testable {
    (=> @success $($success_case:expr),* $(, @failure $($failure_case:expr),*)?) => {};
    ($ty:ty $(,$tys:ty)* => @success $($success_case:expr),* $(, @failure $($failure_case:expr),*)?) => {};
    ($($($ty:ty),* => @success $($success_case:expr), * $(, @failure $($failure_case:expr),*)?;)*) => {};
    (@methods @success $($success_case:expr),* $(, @failure $($failure_case:expr),*)?) => {};
}"#
    ),
    (
        verify_zerocopy_assert_impls,
        r#"macro_rules! assert_impls {
    ($ty:ty: TryFromBytes) => {};
    ($ty:ty: $trait:ident) => {};
    ($ty:ty: !$trait:ident) => {};
    ($ty:ty: $($trait:ident),* $(,)? $(!$negative_trait:ident),*) => {};
}"#
    ),
    // zerocopy-0.8.66/src/layout.rs
    (
        verify_zerocopy_layout,
        r#"macro_rules! test {
    ( layout($size:tt, $align:tt) .validate($addr:tt, $bytes_len:tt, $cast_type:tt), $expect:pat $(,)? ) => {};
    (@generate_usize _) => {};
    (@generate_size _) => {};
    (@generate_size ($sized_sizes:tt | $unsized_sizes:tt)) => {};
    (@generate_size (_)) => {};
    (@generate_size ($sizes:expr)) => {};
    (@generate_size ($min_sizes:tt, $elem_sizes:tt)) => {};
    (@generate_fixed_size _) => {};
    (@generate_min_size _) => {};
    (@generate_elem_size _) => {};
    (@generate_align _) => {};
    (@generate_opt_usize _) => {};
    (@generate_cast_type _) => {};
    (@generate_cast_type $variant:ident) => {};
    (@$_:ident ($vals:expr)) => {};
    (@$_:ident $vals:expr) => {};
}"#
    ),
    // zerocopy-0.8.66/src/macros.rs
    (
        verify_zerocopy_transmute,
        r#"macro_rules! transmute {
    (#![allow(shrink)] $e:expr) => {};
    ($e:expr) => {};
}"#
    ),
    (
        verify_zerocopy_cryptocorrosion_derive_traits,
        r#"macro_rules! cryptocorrosion_derive_traits {
    ( #[repr($repr:ident)] $(#[$attr:meta])* $vis:vis struct $name:ident $(<$($tyvar:ident),*>)? $( ( $($tuple_field_vis:vis $tuple_field_ty:ty),* ); )? $( { $($field_vis:vis $field_name:ident: $field_ty:ty,)* } )? ) => {};
    (@assert_allowed_struct_repr #[repr(transparent)]) => {};
    (@assert_allowed_struct_repr #[repr(C)]) => {};
    (@assert_allowed_struct_repr #[$_attr:meta]) => {};
    ( @struct_padding_check #[repr(transparent)] $(($($tuple_field_ty:ty),*))? $({$($field_ty:ty),*})? ) => {};
    ( @struct_padding_check #[repr(C)] $(($($tuple_field_ty:ty),*))? $({$($field_ty:ty),*})? ) => {};
    ( #[repr(C)] $(#[$attr:meta])* $vis:vis union $name:ident { $( $field_name:ident: $field_ty:ty, )* } ) => {};
}"#
    ),
    // zerocopy-0.8.66/src/pointer/ptr.rs
    (
        verify_zerocopy_ptr,
        r#"macro_rules! test {
    ($test_name:ident: $ty:ty) => {};
    ($ty:ident) => {};
    ($($ty:ident),*) => {};
}"#
    ),
    // zerocopy-0.8.66/src/util/macro_util.rs
    (
        verify_zerocopy_repr_c_struct_has_padding,
        r#"macro_rules! repr_c_struct_has_padding {
    ($t:ty, $align:expr, $packed:expr, [$($ts:tt),*]) => {};
    (@field ([$t:ty])) => {};
    (@field ($t:ty)) => {};
    (@field [$t:ty]) => {};
    (@field $t:ty) => {};
}"#
    ),
    (
        verify_zerocopy_ident_id,
        r#"macro_rules! ident_id {
    ($field:ident) => {};
    ($field:literal) => {};
}"#
    ),
    (
        verify_zerocopy_test_trailing_field_offset,
        r#"macro_rules! test {
    (#[$cfg:meta] ($($ts:ty),* ; $trailing_field_ty:ty) => $expect:expr) => {};
    (#[$cfg:meta] $(#[$cfgs:meta])* ($($ts:ty),* ; $trailing_field_ty:ty) => $expect:expr) => {};
    (@offset ; $_trailing:ty) => {};
    (@offset $_t:ty ; $_trailing:ty) => {};
}"#
    ),
    (
        verify_zerocopy_test_struct_padding,
        r#"macro_rules! test {
    (#[$cfg:meta] ($($ts:ty),*) => $expect:expr) => {};
    (#[$cfg:meta] $(#[$cfgs:meta])* ($($ts:ty),*) => $expect:expr) => {};
}"#
    ),
    (
        verify_zerocopy_test_union_padding,
        r#"macro_rules! test {
    (#[$cfg:meta] {$($fs:ident: $ts:ty),*} => $expect:expr) => {};
    (#[$cfg:meta] $(#[$cfgs:meta])* {$($fs:ident: $ts:ty),*} => $expect:expr) => {};
}"#
    ),
    (
        verify_zerocopy_test_enum_padding,
        r#"macro_rules! test {
    (#[repr($disc:ident $(, $c:ident)?)] { $($vs:ident ($($ts:ty),*),)* } => $expect:expr) => {};
    (#[repr($disc:ident $(, $c:ident)?)] #[$cfg:meta] $(#[$cfgs:meta])* { $($vs:ident ($($ts:ty),*),)* } => $expect:expr) => {};
    (@case #[repr($disc:ident $(, $c:ident)?)] $(#[$cfg:meta])? { $($vs:ident ($($ts:ty),*),)* } => $expect:expr) => {};
}"#
    ),
    // zerocopy-0.8.66/src/util/macros.rs
    (
        verify_zerocopy_unsafe_impl,
        r#"macro_rules! unsafe_impl {
    ($(#[$attr:meta])* $ty:ty: $trait:ident $(; |$candidate:ident| $is_safe:expr)?) => {};
    ($(#[$attrs:meta])* $ty:ty: $($traits:ident),*) => {};
    (@impl_traits_with_packed_attrs $attrs:tt $ty:ty: $($traits:ident),*) => {};
    (@unpack_attrs { $(#[$attrs:meta])* } $ty:ty: $traits:ident) => {};
    ( $(#[$attr:meta])* const $constname:ident : $constty:ident $(,)? $($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?),* => $trait:ident for $ty:ty $(; |$candidate:ident| $is_safe:expr)? ) => {};
    ( $(#[$attr:meta])* $($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?),* => $trait:ident for $ty:ty $(; |$candidate:ident| $is_safe:expr)? ) => {};
    ( @inner $(#[$attr:meta])* $(@const $constname:ident : $constty:ident,)* $($tyvar:ident $(: $(? $optbound:ident +)* + $($bound:ident +)* )?,)* => $trait:ident for $ty:ty $(; |$candidate:ident| $is_safe:expr)? ) => {};
    (@method TryFromBytes ; |$candidate:ident| $is_safe:expr) => {};
    (@method TryFromBytes) => {};
    (@method $trait:ident) => {};
    (@method $trait:ident; |$_candidate:ident| $_is_safe:expr) => {};
}"#
    ),
    (
        verify_zerocopy_impl_for_transmute_from,
        r#"macro_rules! impl_for_transmute_from {
    ( $(#[$attr:meta])* $($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?)? => $trait:ident for $ty:ty [$repr:ty] ) => {};
    (@assert_is_supported_trait TryFromBytes) => {};
    (@assert_is_supported_trait FromZeros) => {};
    (@assert_is_supported_trait FromBytes) => {};
    (@assert_is_supported_trait IntoBytes) => {};
    ( @is_safe $(<$tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?>)? TryFromBytes for $ty:ty [$repr:ty] ) => {};
    ( @is_safe $(<$tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?>)? $trait:ident for $ty:ty [$repr:ty] ) => {};
}"#
    ),
    (
        verify_zerocopy_unsafe_impl_for_power_set,
        r#"macro_rules! unsafe_impl_for_power_set {
    ( $first:ident $(, $rest:ident)* $(-> $ret:ident)? => $trait:ident for $macro:ident!(...) $(; |$candidate:ident| $is_safe:expr)? ) => {};
    ( $(-> $ret:ident)? => $trait:ident for $macro:ident!(...) $(; |$candidate:ident| $is_safe:expr)? ) => {};
    ( @impl $($vars:ident),* $(-> $ret:ident)? => $trait:ident for $macro:ident!(...) $(; |$candidate:ident| $is_safe:expr)? ) => {};
}"#
    ),
    (
        verify_zerocopy_impl_or_verify,
        r#"macro_rules! impl_or_verify {
    ( const $constname:ident : $constty:ident $(,)? $($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?),* => $trait:ident for $ty:ty ) => {};
    ( $($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?),* => $trait:ident for $ty:ty $(; |$candidate:ident| $is_safe:expr)? ) => {};
    (@impl $impl_block:tt) => {};
    (@verify $trait:ident, $impl_block:tt) => {};
}"#
    ),
    (
        verify_zerocopy_impl_known_layout,
        r#"macro_rules! impl_known_layout {
    ($(const $constvar:ident : $constty:ty, $tyvar:ident $(: ?$optbound:ident)? => $ty:ty),* $(,)?) => {};
    ($($tyvar:ident $(: ?$optbound:ident)? => $ty:ty),* $(,)?) => {};
    ($($(#[$attrs:meta])* $ty:ty),*) => {};
    (@inner $(const $constvar:ident : $constty:ty)? , $($tyvar:ident $(: ?$optbound:ident)?)? => $(#[$attrs:meta])* $ty:ty) => {};
}"#
    ),
    (
        verify_zerocopy_const_panic,
        r#"macro_rules! const_panic {
    (@non_panic $($_arg:tt)+) => {};
    ($($arg:tt)+) => {};
}"#
    ),
    (
        verify_zerocopy_const_assert,
        r#"macro_rules! const_assert {
    ($e:expr) => {};
    ($e:expr, $($args:tt)+) => {};
}"#
    ),
    (
        verify_zerocopy_static_assert,
        r#"macro_rules! static_assert {
    (Self $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )? => $condition:expr $(, $args:tt)*) => {};
    ($($tyvar:ident $(: $(? $optbound:ident $(+)?)* $($bound:ident $(+)?)* )?),* => $condition:expr $(, $args:tt)*) => {};
}"#
    ),
    (
        verify_zerocopy_codegen_section,
        r#"macro_rules! codegen_section {
    ( header = $level:expr, bench = $bench:expr, format = $format:expr, arity = $arity:literal, $([ $($open:ident)? @index $index:literal @title $title:literal @variant $variant:literal ]),* ) => {};
    ( header = $level:expr, bench = $bench:expr, format = $format:expr, ) => {};
    ( header = $level:expr, name = $name:expr, $(#[doc = $content:expr])* ) => {};
    ( $(#[doc = $content:expr])* ) => {};
}"#
    ),
    // zerocopy-derive-0.8.66/src/output_tests/mod.rs
    (
        verify_zerocopy_derive_output_tests,
        r#"macro_rules! test {
    ($name:ident { $($i:tt)* } expands to { $($o:tt)* }) => {};
    ($name:ident { $($i:tt)* } expands to { $($o:tt)* } no_build) => {};
    ($name:ident { $($i:tt)* } expands to $path:expr) => {};
    ($name:ident { $($i:tt)* } expands to $path:expr; no_build) => {};
}"#
    ),
    // zerocopy-derive-0.8.66/src/repr.rs
    (
        verify_zerocopy_derive_repr,
        r#"macro_rules! test {
    ($(#[$attr:meta])* => $repr:expr) => {};
    (@error $(#[$attr:meta])* => $typ:ident => $repr:expr) => {};
    (@inner $(#[$attr:meta])* => $typ:ident => $repr:expr) => {};
}"#
    )
);
