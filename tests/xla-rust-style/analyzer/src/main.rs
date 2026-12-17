use std::{
    collections::{BTreeMap, BTreeSet},
    env, fs,
    path::{Path, PathBuf},
    process::ExitCode,
};

use serde_json::{json, Value};

mod syntax;
use syntax::Analysis;

const USAGE: &str = "xla-style-audit [--baseline PATH] [--allow RELPATH]... [--allow-body RELPATH::FUNCTION]... PATH";

#[derive(Default)]
struct Options {
    baseline: Option<PathBuf>,
    allowed: BTreeSet<String>,
    bodies: BTreeMap<String, String>,
    root: PathBuf,
}

impl Options {
    fn parse(mut args: impl Iterator<Item = String>) -> Result<Self, String> {
        let mut opts = Self::default();
        while let Some(arg) = args.next() {
            match arg.as_str() {
                "--baseline" if opts.baseline.is_none() => {
                    opts.baseline = Some(args.next().ok_or(USAGE)?.into())
                }
                "--allow" => {
                    opts.allowed.insert(args.next().ok_or(USAGE)?);
                }
                "--allow-body" => {
                    let pair = args.next().ok_or(USAGE)?;
                    let (path, name) = pair.rsplit_once("::").ok_or(USAGE)?;
                    if name.is_empty() || opts.bodies.insert(path.into(), name.into()).is_some() {
                        return Err(USAGE.into());
                    }
                }
                _ if !arg.starts_with('-') && opts.root.as_os_str().is_empty() => {
                    opts.root = arg.into()
                }
                _ => return Err(USAGE.into()),
            }
        }
        if opts.root.as_os_str().is_empty()
            || (opts.restricted() && opts.baseline.is_none())
            || opts.bodies.keys().any(|name| opts.allowed.contains(name))
        {
            return Err(USAGE.into());
        }
        Ok(opts)
    }

    fn restricted(&self) -> bool {
        !self.allowed.is_empty() || !self.bodies.is_empty()
    }
}

type Paths = BTreeMap<String, PathBuf>;

fn files(root: &Path) -> Result<Paths, String> {
    let mut paths = Paths::new();
    let mut pending = vec![root.to_owned()];

    while let Some(path) = pending.pop() {
        let ty = path
            .symlink_metadata()
            .map_err(|e| e.to_string())?
            .file_type();
        if ty.is_dir() {
            for entry in fs::read_dir(&path).map_err(|e| e.to_string())? {
                let entry = entry.map_err(|e| e.to_string())?;
                if entry.file_type().map_err(|e| e.to_string())?.is_dir()
                    && matches!(
                        entry.file_name().to_str(),
                        Some(".git" | "target" | "node_modules")
                    )
                {
                    continue;
                }
                pending.push(entry.path());
            }
        } else if ty.is_file() {
            let rel = if path == root {
                path.file_name().and_then(|name| name.to_str())
            } else {
                path.strip_prefix(root).ok().and_then(Path::to_str)
            }
            .ok_or("Input paths must be UTF-8")?;
            paths.insert(rel.replace(std::path::MAIN_SEPARATOR, "/"), path);
        } else {
            return Err(
                "Input tree contains a symlink or special file. Supply regular source files."
                    .into(),
            );
        }
    }
    Ok(paths)
}

fn read(path: Option<&PathBuf>) -> Result<Option<Vec<u8>>, String> {
    path.map(fs::read).transpose().map_err(|e| e.to_string())
}

fn parse(data: &[u8], file: &str) -> Result<Analysis, String> {
    let source = std::str::from_utf8(data).map_err(|_| "Rust source must be UTF-8")?;
    Ok(syntax::analyze(source, file))
}

fn outside_body<'a>(data: &'a [u8], audit: &Analysis, name: &str) -> Option<(&'a [u8], &'a [u8])> {
    let [range] = audit.bodies.get(name)?.as_slice() else {
        return None;
    };
    Some((data.get(..range.start)?, data.get(range.end..)?))
}

fn report(opts: Options) -> Result<Value, String> {
    let paths = files(&opts.root)?;
    let mut original = opts
        .baseline
        .as_deref()
        .map(files)
        .transpose()?
        .unwrap_or_default();
    if opts.root.is_file() && opts.baseline.as_ref().is_some_and(|p| p.is_file()) {
        if let (Some(key), Some((_, before))) = (paths.keys().next(), original.pop_first()) {
            original.insert(key.clone(), before);
        }
    }

    let mut totals = BTreeMap::<&str, usize>::new();
    let mut stats = vec![];
    let mut findings = vec![];
    let mut changes = vec![];
    let names: BTreeSet<_> = paths.keys().chain(original.keys()).collect();
    if !names.iter().any(|name| name.ends_with(".rs")) {
        return Err("No Rust inputs found".into());
    }

    for name in names {
        let rust = name.ends_with(".rs");
        if !rust && opts.baseline.is_none() {
            continue;
        }
        let after = read(paths.get(name))?;
        let before = read(original.get(name))?;
        let mut new = Analysis::default();
        let mut per_rule = BTreeMap::new();

        if let (true, Some(src)) = (rust, &after) {
            new = parse(src, name)?;
            for (k, v) in &new.metrics {
                *totals.entry(k).or_default() += v;
            }
            stats.push(json!({
                "file": name,
                "metrics": new.metrics,
                "findings": new.findings.len(),
            }));
            for note in &new.findings {
                if note["severity"] == "review" {
                    *per_rule
                        .entry(note["rule"].as_str().unwrap_or_default().to_owned())
                        .or_insert(0i64) += 1;
                }
            }
            findings.append(&mut new.findings);
        }

        if opts.baseline.is_none() || before == after {
            continue;
        }

        let old = if rust {
            parse(before.as_deref().unwrap_or_default(), name)?
        } else {
            Analysis::default()
        };
        for note in &old.findings {
            if note["severity"] == "review" {
                *per_rule
                    .entry(note["rule"].as_str().unwrap_or_default().to_owned())
                    .or_insert(0i64) -= 1;
            }
        }
        let review_increases: i64 = per_rule.values().filter(|n| **n > 0).sum();
        let review_decreases: i64 = per_rule.values().filter(|n| **n < 0).sum();
        let mut allowed = !opts.restricted() || opts.allowed.contains(name);
        let rule = if let Some(function) = opts.bodies.get(name) {
            let old_body = before
                .as_deref()
                .and_then(|bytes| outside_body(bytes, &old, function));
            let new_body = after
                .as_deref()
                .and_then(|bytes| outside_body(bytes, &new, function));
            allowed = old_body.is_some() && old_body == new_body;
            "outside_allowed_body"
        } else {
            "outside_allowed_files"
        };
        if !allowed {
            findings.push(json!({
                "file": name, "family": "churn", "severity": "error", "rule": rule,
            }));
        }
        let added = new.public.difference(&old.public).count();
        let removed = old.public.difference(&new.public).count();
        if added + removed > 0 {
            findings.push(json!({
                "file": name, "family": "visibility", "severity": "review",
                "rule": "public_names_changed",
            }));
        }
        let kind = match (&before, &after) {
            (None, _) => "added",
            (_, None) => "deleted",
            _ => "modified",
        };
        changes.push(json!({
            "file": name, "kind": kind, "within_scope": allowed,
            "bytes_before": before.map_or(0, |v| v.len()),
            "bytes_after": after.map_or(0, |v| v.len()),
            "public_added": added, "public_removed": removed,
            "additional_review_sites": review_increases,
            "fewer_review_sites": -review_decreases,
        }));
    }

    let blocking = findings.iter().filter(|f| f["severity"] == "error").count();
    Ok(json!({
        "version": 1,
        "summary": {
            "rust_files": stats.len(), "changed_files": changes.len(),
            "blocking": blocking, "advisories": findings.len() - blocking, "metrics": totals,
        },
        "files": stats, "findings": findings, "changes": changes,
    }))
}

fn main() -> ExitCode {
    if matches!(env::args().nth(1).as_deref(), Some("-h" | "--help")) {
        println!("{USAGE}");
        return ExitCode::SUCCESS;
    }
    match Options::parse(env::args().skip(1)).and_then(report) {
        Ok(result) => {
            println!("{result}");
            ExitCode::from(u8::from(result["summary"]["blocking"] != 0))
        }
        Err(error) => {
            eprintln!("{}", json!({"error":error}));
            ExitCode::from(2)
        }
    }
}
