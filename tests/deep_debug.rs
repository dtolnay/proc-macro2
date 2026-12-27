#![forbid(unsafe_code)]

use proc_macro2::{Delimiter, Group, Ident, Literal, Punct, Spacing, Span, TokenStream, TokenTree};
use std::fmt::{self, Write as _};

#[test]
fn debug_empty_stream_and_group() {
    let stream = TokenStream::new();
    assert_eq!(format!("{:?}", stream), "TokenStream []");
    assert_eq!(format!("{:#?}", stream), "TokenStream []");
    let group = Group::new(Delimiter::Brace, stream);
    assert_eq!(
        format!("{:?}", group),
        "Group { delimiter: Brace, stream: TokenStream [] }",
    );
    assert_eq!(
        format!("{:#?}", group),
        "Group {\n    delimiter: Brace,\n    stream: TokenStream [],\n}",
    );
}

#[test]
fn debug_mixed_tokens() {
    let tokens: TokenStream = [
        TokenTree::Ident(Ident::new("alpha", Span::call_site())),
        TokenTree::Punct(Punct::new('+', Spacing::Joint)),
        TokenTree::Literal(Literal::u8_unsuffixed(7)),
        TokenTree::Group(Group::new(Delimiter::None, TokenStream::new())),
    ]
    .into_iter()
    .collect();
    assert_eq!(
        format!("{:?}", tokens),
        "TokenStream [Ident { sym: alpha }, Punct { char: '+', spacing: Joint }, Literal { lit: 7 }, Group { delimiter: None, stream: TokenStream [] }]",
    );
}

#[test]
fn debug_propagates_writer_errors() {
    struct Stop;
    impl fmt::Write for Stop {
        fn write_str(&mut self, _: &str) -> fmt::Result {
            Err(fmt::Error)
        }
    }
    let tokens: TokenStream = "[alpha + 7]".parse().unwrap();
    assert!(write!(&mut Stop, "{:?}", tokens).is_err());
    assert!(write!(&mut Stop, "{:#?}", tokens).is_err());
}

#[test]
#[cfg_attr(miri, ignore = "spawns a child process")]
fn deep_debug_worker() {
    const CHILD: &str = "PROCMACRO2_DEBUG_DEPTH_CHILD";
    if std::env::var_os(CHILD).is_some() {
        std::thread::spawn(|| {
            let input = format!("{}x{}", "(".repeat(4096), ")".repeat(4096));
            let tokens: TokenStream = input.parse().unwrap();
            let output = format!("{:?}", tokens);
            assert!(output.len() < 1024 * 1024);
            drop(tokens);
        })
        .join()
        .unwrap();
        return;
    }
    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "deep_debug_worker", "--nocapture"])
        .env(CHILD, "1")
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "compact Debug of accepted nesting failed: {}",
        String::from_utf8_lossy(&output.stderr),
    );
}
