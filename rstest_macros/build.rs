use rustc_version::{version, version_meta, Channel};

#[path = "src/build_config.rs"]
mod build_config;

fn main() {
    let ver = version().unwrap();
    assert!(ver.major >= 1);

    match version_meta().unwrap().channel {
        Channel::Nightly | Channel::Dev
            if build_config::can_enable_proc_macro_diagnostic(
                std::env::var("CARGO_ENCODED_RUSTFLAGS").ok().as_deref(),
            ) =>
        {
            println!("cargo:rustc-cfg=use_proc_macro_diagnostic");
        }
        _ => {}
    }
}
