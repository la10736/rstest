#[path = "../src/build_config.rs"]
mod build_config;

use build_config::can_enable_proc_macro_diagnostic;

#[test]
fn empty_cargo_rustflags_allow_proc_macro_diagnostic() {
    assert!(can_enable_proc_macro_diagnostic(Some("")));
}

#[test]
fn unrelated_rustflags_allow_proc_macro_diagnostic() {
    assert!(can_enable_proc_macro_diagnostic(Some("--cfg=feature=foo")));
}

#[test]
fn restricted_features_still_disable_proc_macro_diagnostic() {
    assert!(!can_enable_proc_macro_diagnostic(Some(
        "-Zallow-features=other_feature"
    )));
}

#[test]
fn explicitly_allowed_proc_macro_diagnostic_is_enabled() {
    assert!(can_enable_proc_macro_diagnostic(Some(
        "-Zallow-features=other_feature,proc_macro_diagnostic"
    )));
}
