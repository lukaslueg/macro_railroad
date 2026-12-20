macro_rules! feature_names {
    ([$($defaults:ident),+]) => {
        &[$(stringify!($defaults)),+]
    };
    ($([$($defaults:ident),+])? $($extra:ident),+) => {
        &[$($(stringify!($defaults),)+)? $(stringify!($extra)),+]
    };
}
