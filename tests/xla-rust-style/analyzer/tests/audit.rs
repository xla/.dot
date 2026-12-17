use std::{
    env, fs,
    path::PathBuf,
    process::{self, Command},
    sync::atomic::{AtomicUsize, Ordering},
};

use serde_json::Value;

struct Project(PathBuf);

impl Project {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let id = NEXT.fetch_add(1, Ordering::Relaxed);
        let path = env::temp_dir().join(format!("Rust style {} {id}", process::id()));
        fs::create_dir(&path).unwrap();
        Self(path)
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.0.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    fn run(&self, args: &[&str], expected: i32) -> Value {
        let output = Command::new(env!("CARGO_BIN_EXE_xla-style-audit"))
            .current_dir(&self.0)
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(expected), "{output:?}");
        serde_json::from_slice(if expected == 2 {
            &output.stderr
        } else {
            &output.stdout
        })
        .unwrap()
    }

    fn body(&self, old: &str, new: &str, exit: i32) -> Value {
        self.write("old/bounds.rs", old);
        self.write("new/bounds.rs", new);
        self.run(
            &[
                "--baseline",
                "old",
                "--allow-body",
                "bounds.rs::fits",
                "new",
            ],
            exit,
        )
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

fn has(report: &Value, rule: &str) -> bool {
    report["findings"]
        .as_array()
        .unwrap()
        .iter()
        .any(|x| x["rule"] == rule)
}

#[test]
fn grouped_imports_and_named_test_module() {
    let p = Project::new();
    p.write(
        "lib.rs",
        r#"use std::{collections::HashMap, fmt::Write as _};

use serde::Serialize;
use tracing::debug;

use crate::{clock::{self, Tick}, event::Event};

mod shelf;
pub use shelf::{Error as ShelfError, Id as ShelfId};

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn accepts_ids() {}
}
"#,
    );
    let r = p.run(&["lib.rs"], 0);
    assert_eq!(r["summary"]["advisories"], 0);
    let m = &r["summary"]["metrics"];
    assert_eq!(m["adjacent_exports"], 1);
    assert_eq!(m["tests"], 1);
    assert_eq!(m["imports"], 5);
    assert_eq!(m["import_pairs"], 3);
}

#[test]
fn import_and_feature_boundaries() {
    let p = Project::new();
    p.write(
        "lib.rs",
        r#"use crate::config;
use std::fmt;
use std::io;
use tracing::debug;
use serde::Serialize;

#[cfg(unix)]
pub mod journal;
fn split() {}
pub use journal::Id;"#,
    );
    let r = p.run(&["lib.rs"], 0);
    for rule in [
        "band_order",
        "dependency_order",
        "band_spacing",
        "split_root",
        "check_feature_gates",
        "detached_export",
        "module_and_reexport_public",
    ] {
        assert!(has(&r, rule), "{rule}: {r}");
    }
}

#[test]
fn separate_export_blocks_and_matching_gates() {
    let p = Project::new();
    p.write("lib.rs","mod label;\n#[cfg(unix)]\nmod shelf;\n\npub use label::Id;\n#[cfg(unix)]\npub use shelf::Shelf;");
    let r = p.run(&["lib.rs"], 0);
    assert_eq!(r["summary"]["advisories"], 0);
    assert_eq!(r["summary"]["metrics"]["grouped_exports"], 2);
}

#[test]
fn code_inside_literals_comments_and_macro_arguments_is_not_ast_code() {
    let p = Project::new();
    p.write(
        "lib.rs",
        r#"
// use std::fmt;
const EXAMPLE: &str = "x.clone().clone()";
emit!(fn fake() { x.clone().clone() });
#[cfg(unix)]
use std::io;
#[cfg(windows)]
use std::fmt;
"#,
    );
    let r = p.run(&["lib.rs"], 0);
    assert_eq!(r["summary"]["advisories"], 0);
}

#[test]
fn named_items_tests_and_review_candidates() {
    let p = Project::new();
    p.write(
        "shelf.rs",
        r#"
pub struct ShelfSlot;
#[cfg(test)]
mod test {
    #[tokio::test]
    async fn test_export() {}
}

fn export(x: String) -> String {
    let z = x.clone().clone();
    z
}
fn build() -> Result<usize, Error> { Ok(work()?) }
"#,
    );
    let r = p.run(&["shelf.rs"], 0);
    for rule in [
        "repeated_module_prefix",
        "test_module_before_other_items",
        "redundant_test_prefix",
        "immediate_binding_return",
        "repeated_conversion_or_clone",
        "check_error_conversion",
    ] {
        assert!(has(&r, rule), "{rule}: {r}");
    }
    assert_eq!(r["findings"][0]["line"], 3);
}

#[test]
fn success_gap_is_advisory_and_comment_aware() {
    let p = Project::new();
    let old = "fn submit() {\n    self.pending += 1;\n    Ok(())\n}";
    p.write("one.rs", old);
    p.write("two.rs", &old.replace("    Ok", "\n    Ok"));
    let r = p.run(&["--baseline", "one.rs", "two.rs"], 0);
    assert_eq!(r["summary"]["metrics"]["success_after_write"], 1);
    assert_eq!(r["summary"]["advisories"], 0);
    assert_eq!(r["changes"][0]["fewer_review_sites"], 1);
    assert!(has(&p.run(&["one.rs"], 0), "success_touches_write"));
    p.write("one.rs", &old.replace("    Ok", "    // staged\n    Ok"));
    assert!(!has(&p.run(&["one.rs"], 0), "success_touches_write"));
    p.write("one.rs", &old.replace("    Ok", "\n\n    Ok"));
    assert!(has(&p.run(&["one.rs"], 0), "multiple_blank_lines"));
}

#[test]
fn changed_visibility_is_a_review_site() {
    let p = Project::new();
    let old = "struct Safe; impl Safe { fn start() {} }";
    p.write("one.rs", old);
    p.write("two.rs", &old.replace("fn start()", "pub fn start()"));
    let r = p.run(&["--baseline", "one.rs", "two.rs"], 0);
    assert_eq!(r["changes"][0]["public_added"], 1);
    assert!(has(&r, "public_names_changed"));
}

#[test]
fn invalid_syntax_blocks_without_quoting_source() {
    let p = Project::new();
    p.write("lib.rs", "fn sensitive_value( {");
    let r = p.run(&["lib.rs"], 1);
    assert!(has(&r, "parse_error"));
    assert!(!r.to_string().contains("sensitive_value"));
}

#[test]
fn exact_body_handles_unicode_shebang_bom_and_braces_in_strings() {
    let p = Project::new();
    let old = "\u{feff}#!/usr/bin/env cargo\n// \u{03bb}\nfn fits() { println!(\"}}\"); }\n";
    let new = old.replace("println!(\"}}\")", "let _n = { 1 + 2 }");
    let r = p.body(old, &new, 0);
    assert_eq!(r["changes"][0]["within_scope"], true);
    let r = p.body(old, &format!("{new}// unrelated"), 1);
    assert!(has(&r, "outside_allowed_body"));
}

#[test]
fn body_rule_rejects_extra_items_changed_signatures_and_ambiguous_names() {
    let p = Project::new();
    let old = "fn fits() {}";
    for new in [
        "fn fits() {} fn extra() {}",
        "pub fn fits() {}",
        "fn fits() {} mod x { fn fits() {} }",
    ] {
        let r = p.body(old, new, 1);
        assert!(has(&r, "outside_allowed_body"));
    }
}

#[test]
fn body_rule_applies_to_unique_methods() {
    let p = Project::new();
    p.body(
        "impl Bounds { fn fits(&self) {} }",
        "impl Bounds { fn fits(&self) { self.test(); } }",
        0,
    );
}

#[test]
fn allowlist_covers_non_rust_files_and_deletions() {
    let p = Project::new();
    p.write("old/lib.rs", "mod old;");
    p.write("old/old.rs", "struct Original;");
    p.write("new/lib.rs", "mod item;");
    p.write("new/item.rs", "struct Item;");
    p.write("new/extra.txt", "unrelated");
    let r = p.run(
        &[
            "--baseline",
            "old",
            "--allow",
            "lib.rs",
            "--allow",
            "item.rs",
            "new",
        ],
        1,
    );
    assert_eq!(r["summary"]["changed_files"], 4);
    assert_eq!(r["summary"]["blocking"], 2);
    assert!(has(&r, "outside_allowed_files"));
}

#[test]
fn unchanged_local_style_is_reported_without_a_new_delta() {
    let p = Project::new();
    let src = "use crate::Span;\nuse std::cmp::min;\nfn fits() { false }";
    let r = p.body(src, &src.replace("false", "true"), 0);
    assert!(has(&r, "band_order"));
    assert_eq!(r["changes"][0]["additional_review_sites"], 0);
}

#[test]
fn no_inputs_and_inconsistent_options_have_operational_errors() {
    let p = Project::new();
    assert!(p.run(&["."], 2)["error"].is_string());
    assert!(p.run(&["--allow", "lib.rs", "."], 2)["error"].is_string());
    assert!(p.run(
        &[
            "--baseline",
            ".",
            "--allow",
            "lib.rs",
            "--allow-body",
            "lib.rs::init",
            "."
        ],
        2
    )["error"]
        .is_string());
}

#[test]
fn fields_and_renamed_public_exports_affect_visibility() {
    let p = Project::new();
    p.write("a.rs", "mod x; pub use x::Id as A; struct Slot { id: u32 }");
    p.write(
        "b.rs",
        "mod x; pub use x::Id as B; struct Slot { pub id: u32 }",
    );
    let report = p.run(&["--baseline", "a.rs", "b.rs"], 0);
    assert_eq!(report["changes"][0]["public_added"], 2);
    assert_eq!(report["changes"][0]["public_removed"], 1);
}

#[test]
fn mixed_editions_and_restricted_visibility() {
    let p = Project::new();
    p.write(
        "2018.rs",
        "pub(crate) async fn parse() { let _ = f().await; }",
    );
    p.write(
        "2024.rs",
        "unsafe extern \"C\" { safe fn abs(n: i32) -> i32; }",
    );
    let report = p.run(&["."], 0);
    assert_eq!(report["summary"]["rust_files"], 2);
    assert!(report["summary"]["metrics"]["public_items"].is_null());
}
