pub fn allow_features(args: Option<&str>) -> Option<Vec<String>> {
    let args = args?;
    let mut found_allow_features = false;
    let features = args
        .split('\u{001f}')
        .filter_map(|arg| {
            arg.strip_prefix("-Zallow-features=").map(|features| {
                found_allow_features = true;
                features
            })
        })
        .flat_map(|features| features.split(','))
        .map(str::to_owned)
        .collect();

    found_allow_features.then_some(features)
}

pub fn can_enable_proc_macro_diagnostic(args: Option<&str>) -> bool {
    allow_features(args)
        .map(|features| {
            features
                .iter()
                .any(|feature| feature == "proc_macro_diagnostic")
        })
        .unwrap_or(true)
}
