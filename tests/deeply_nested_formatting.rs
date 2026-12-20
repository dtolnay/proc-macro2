// Checks that deeply nested input is rejected or can be formatted without aborting.
#[test]
#[cfg_attr(miri, ignore = "spawns a child process")]
fn deeply_nested_formatting() {
    const CHILD: &str = "DEEP_FORMAT_CHILD";

    if std::env::var_os(CHILD).is_some() {
        proc_macro2::fallback::force();
        let depth = 100_000;
        let source = format!("{}x{}", "(".repeat(depth), ")".repeat(depth));
        match source.parse::<proc_macro2::TokenStream>() {
            Err(_) => eprintln!("rejected"),
            Ok(tokens) => {
                eprintln!("parsed");
                let _formatted = tokens.to_string();
                // Exclude token-stream destruction from this formatting test.
                std::process::exit(0);
            }
        }
        std::process::exit(0);
    }

    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "deeply_nested_formatting", "--nocapture"])
        .env(CHILD, "1")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("parsed") || stderr.contains("rejected"));
    assert!(
        output.status.success(),
        "formatting accepted deeply nested tokens must not abort: {stderr}"
    );
}
