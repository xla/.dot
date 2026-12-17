use std::{
    collections::{BTreeMap, BTreeSet},
    ops::Range,
    path::Path,
};

use quote::ToTokens;
use serde_json::{json, Value};
use syn::{
    spanned::Spanned,
    visit::{self, Visit},
    Attribute, BinOp, Block, Expr, Ident, Item, ItemFn, ItemMod, ItemUse, Stmt, UseTree,
    Visibility,
};

type Counts = BTreeMap<&'static str, usize>;

#[derive(Default)]
pub struct Analysis {
    pub metrics: Counts,
    pub findings: Vec<Value>,
    pub bodies: BTreeMap<String, Vec<Range<usize>>>,
    pub public: BTreeSet<String>,
}

pub fn analyze(source: &str, file: &str) -> Analysis {
    let mut audit = Audit {
        file,
        lines: source.lines().collect(),
        offset: 0,
        module: module_stem(file),
        out: Analysis::default(),
    };

    match syn::parse_file(source) {
        Ok(tree) => {
            // syn strips these prefixes before assigning byte offsets.
            audit.offset = source.len() - source.trim_start_matches('\u{feff}').len()
                + tree.shebang.as_deref().map_or(0, str::len);
            audit.items(&tree.items);
            audit.visit_file(&tree);
        }
        Err(error) => {
            audit.count("parse_errors");
            audit.out.findings.push(json!({
                "file": file, "line": error.span().start().line,
                "severity": "error", "family": "syntax", "rule": "parse_error"
            }));
        }
    }

    audit.out
}

struct Audit<'a> {
    file: &'a str,
    lines: Vec<&'a str>,
    module: String,
    offset: usize,
    out: Analysis,
}

fn module_stem(file: &str) -> String {
    let path = Path::new(file);
    let stem = path.file_stem().unwrap_or_default().to_string_lossy();
    match stem.as_ref() {
        "lib" | "main" => String::new(),
        "mod" => path
            .parent()
            .and_then(Path::file_name)
            .unwrap_or_default()
            .to_string_lossy()
            .into(),
        _ => stem.into(),
    }
}

fn root(tree: &UseTree) -> Option<String> {
    match tree {
        UseTree::Path(p) => Some(p.ident.to_string()),
        UseTree::Name(n) => Some(n.ident.to_string()),
        UseTree::Rename(r) => Some(r.ident.to_string()),
        _ => None,
    }
}

fn band(root: &str) -> u8 {
    match root {
        "core" | "std" | "alloc" => 0,
        "crate" | "self" | "super" => 2,
        _ => 1,
    }
}

fn cfg(attrs: &[Attribute]) -> Vec<String> {
    attrs
        .iter()
        .filter(|a| a.path().is_ident("cfg"))
        .map(|a| a.to_token_stream().to_string())
        .collect()
}

fn test_module(m: &ItemMod) -> bool {
    matches!(m.ident.to_string().as_str(), "test" | "tests")
        && m.attrs.iter().any(|a| {
            a.path().is_ident("cfg") && a.parse_args::<Ident>().is_ok_and(|arg| arg == "test")
        })
}

fn writes(e: &Expr) -> bool {
    match e {
        Expr::Assign(_) => true,
        Expr::Binary(b) => matches!(
            b.op,
            BinOp::AddAssign(_)
                | BinOp::SubAssign(_)
                | BinOp::MulAssign(_)
                | BinOp::DivAssign(_)
                | BinOp::RemAssign(_)
                | BinOp::BitXorAssign(_)
                | BinOp::BitAndAssign(_)
                | BinOp::BitOrAssign(_)
                | BinOp::ShlAssign(_)
                | BinOp::ShrAssign(_)
        ),
        Expr::MethodCall(call) => matches!(
            call.method.to_string().as_str(),
            "push" | "extend" | "insert" | "set" | "remove" | "append" | "clear" | "send"
        ),
        Expr::Try(t) => writes(&t.expr),
        Expr::Await(a) => writes(&a.base),
        _ => false,
    }
}

impl Audit<'_> {
    fn count(&mut self, key: &'static str) {
        *self.out.metrics.entry(key).or_default() += 1;
    }

    fn note(&mut self, node: &impl Spanned, family: &str, rule: &str) {
        self.out.findings.push(json!({
            "file": self.file, "line": node.span().start().line, "severity": "review",
            "family": family, "rule": rule
        }));
    }

    // Evaluate only whitespace between whole AST nodes. Comments split the run.
    fn gap(&self, left: &impl Spanned, right: &impl Spanned) -> Option<usize> {
        let end = left.span().end().line;
        let start = right.span().start().line;
        if end == start {
            return Some(0);
        }
        let between = self.lines.get(end..start.checked_sub(1)?)?;
        between
            .iter()
            .all(|s| s.trim().is_empty())
            .then_some(between.len())
    }

    fn items(&mut self, items: &[Item]) {
        let mut previous: Option<(&ItemUse, String)> = None;
        let mut roots = BTreeSet::new();
        let mut modules = BTreeMap::new();
        for (i, item) in items.iter().enumerate() {
            if let Item::Mod(m) = item {
                modules.insert(m.ident.to_string(), (i, m));
                if test_module(m) {
                    self.count("test_modules");
                    if items[i + 1..]
                        .iter()
                        .any(|next| !matches!(next, Item::Mod(m) if test_module(m)))
                    {
                        self.note(m, "tests", "test_module_before_other_items");
                    }
                }
            }
            if let Item::Use(u) = item {
                if matches!(u.vis, Visibility::Inherited) && u.attrs.is_empty() {
                    if let Some(name) = root(&u.tree) {
                        self.count("imports");
                        if let Some((prev, ref prev_name)) = previous {
                            if let Some(gap) = self.gap(prev, u) {
                                self.import_pair(prev_name, &name, u, gap);
                            } else {
                                roots.clear();
                            }
                        }
                        if !roots.insert(name.clone()) {
                            self.note(u, "imports", "split_root");
                        }
                        previous = Some((u, name));
                        continue;
                    }
                }
            }
            previous = None;
            roots.clear();
        }

        for (i, item) in items.iter().enumerate() {
            let Item::Use(u) = item else { continue };
            if !matches!(u.vis, Visibility::Public(_)) {
                continue;
            }
            self.count("public_exports");
            self.out
                .public
                .insert(format!("{}::use {}", self.module, u.tree.to_token_stream()));
            let tree = match &u.tree {
                UseTree::Path(p) if p.ident == "self" => &p.tree,
                t => t,
            };
            let Some((index, m)) = root(tree).and_then(|name| modules.get(&name)) else {
                continue;
            };
            self.count("local_exports");
            if matches!(m.vis, Visibility::Public(_)) {
                self.note(u, "visibility", "module_and_reexport_public");
            }
            if !cfg(&m.attrs).is_empty() && cfg(&m.attrs) != cfg(&u.attrs) {
                self.note(u, "exports", "check_feature_gates");
            }
            if index + 1 == i && self.gap(*m, u) == Some(0) {
                self.count("adjacent_exports");
            } else if *index < i
                && items[index + 1..i]
                    .iter()
                    .all(|it| matches!(it, Item::Mod(_) | Item::Use(_)))
            {
                self.count("grouped_exports");
            } else {
                self.note(u, "exports", "detached_export");
            }
        }
    }

    fn import_pair(&mut self, old: &str, new: &str, node: &ItemUse, gap: usize) {
        self.count("import_pairs");
        let a = band(old);
        let b = band(new);
        if b < a {
            self.note(node, "imports", "band_order");
        } else if a == 1 && b == 1 && old > new {
            self.note(node, "imports", "dependency_order");
        }
        if gap != usize::from(a != b) {
            self.note(node, "imports", "band_spacing");
        }
    }

    fn check_name(&mut self, id: &Ident, vis: &Visibility) {
        self.count("named_items");
        let name = id.to_string();
        if matches!(vis, Visibility::Public(_)) {
            self.count("public_items");
            self.out.public.insert(format!("{}::{name}", self.module));
        }
        let prefix = self.module.replace('_', "").to_ascii_lowercase();
        if prefix.len() < 3 {
            return;
        }
        let compact = name.replace('_', "");
        if compact.to_ascii_lowercase().starts_with(&prefix)
            && (name.starts_with(&format!("{}_", self.module))
                || compact
                    .chars()
                    .nth(prefix.len())
                    .is_some_and(|c| c.is_ascii_uppercase()))
        {
            self.note(id, "names", "repeated_module_prefix");
        }
    }

    fn body(&mut self, id: &Ident, block: &Block) {
        let start = self.offset + block.brace_token.span.open().byte_range().end;
        let end = self.offset + block.brace_token.span.close().byte_range().start;
        self.out
            .bodies
            .entry(id.to_string())
            .or_default()
            .push(start..end);
    }
}

impl<'ast> Visit<'ast> for Audit<'_> {
    fn visit_item(&mut self, item: &'ast Item) {
        match item {
            Item::Struct(x) => self.check_name(&x.ident, &x.vis),
            Item::Enum(x) => self.check_name(&x.ident, &x.vis),
            Item::Type(x) => self.check_name(&x.ident, &x.vis),
            Item::Trait(x) => self.check_name(&x.ident, &x.vis),
            Item::Fn(x) => self.check_name(&x.sig.ident, &x.vis),
            Item::Mod(x) => self.check_name(&x.ident, &x.vis),
            _ => {}
        }
        visit::visit_item(self, item);
    }

    fn visit_item_mod(&mut self, m: &'ast ItemMod) {
        let parent = std::mem::replace(&mut self.module, m.ident.to_string());
        if let Some((_, items)) = &m.content {
            self.items(items);
        }
        visit::visit_item_mod(self, m);
        self.module = parent;
    }

    fn visit_item_fn(&mut self, f: &'ast ItemFn) {
        if f.attrs
            .iter()
            .any(|a| a.path().segments.last().is_some_and(|s| s.ident == "test"))
        {
            self.count("tests");
            if f.sig.ident.to_string().starts_with("test_") {
                self.note(&f.sig.ident, "tests", "redundant_test_prefix");
            }
        }
        self.body(&f.sig.ident, &f.block);
        visit::visit_item_fn(self, f);
    }

    fn visit_item_impl(&mut self, item: &'ast syn::ItemImpl) {
        for member in &item.items {
            if let syn::ImplItem::Fn(f) = member {
                if matches!(f.vis, Visibility::Public(_)) {
                    self.count("public_methods");
                    self.out.public.insert(format!(
                        "{}::{}::{}",
                        self.module,
                        item.self_ty.to_token_stream(),
                        f.sig.ident
                    ));
                }
            }
        }
        visit::visit_item_impl(self, item);
    }

    fn visit_item_struct(&mut self, item: &'ast syn::ItemStruct) {
        for (n, field) in item.fields.iter().enumerate() {
            if matches!(field.vis, Visibility::Public(_)) {
                self.count("public_fields");
                let key = field
                    .ident
                    .as_ref()
                    .map_or_else(|| n.to_string(), ToString::to_string);
                self.out
                    .public
                    .insert(format!("{}::{}::{key}", self.module, item.ident));
            }
        }
        visit::visit_item_struct(self, item);
    }

    fn visit_impl_item_fn(&mut self, f: &'ast syn::ImplItemFn) {
        self.body(&f.sig.ident, &f.block);
        visit::visit_impl_item_fn(self, f);
    }

    fn visit_block(&mut self, b: &'ast Block) {
        for pair in b.stmts.windows(2) {
            if self.gap(&pair[0], &pair[1]).is_some_and(|n| n > 1) {
                self.note(&pair[1], "spacing", "multiple_blank_lines");
            }
        }

        if let [.., prev, Stmt::Expr(tail, None)] = &b.stmts[..] {
            if let (Stmt::Expr(work, Some(_)), Expr::Call(call)) = (prev, tail) {
                if writes(work)
                    && matches!(&*call.func, Expr::Path(p) if p.path.segments.last().is_some_and(|s| s.ident == "Ok"))
                {
                    self.count("success_after_write");
                    if self.gap(prev, tail) == Some(0) {
                        self.note(tail, "spacing", "success_touches_write");
                    }
                }
            }
            if let (Stmt::Local(local), Expr::Path(p)) = (prev, tail) {
                if let syn::Pat::Ident(id) = &local.pat {
                    if local.init.is_some() && p.path.is_ident(&id.ident) {
                        self.note(local, "cleanup", "immediate_binding_return");
                    }
                }
            }
        }
        visit::visit_block(self, b);
    }

    fn visit_expr_method_call(&mut self, e: &'ast syn::ExprMethodCall) {
        let method = e.method.to_string();
        if matches!(method.as_str(), "clone" | "into" | "to_owned" | "to_string") {
            self.count("clone_or_conversion_calls");
            if matches!(&*e.receiver, Expr::MethodCall(inner) if inner.method == e.method) {
                self.note(&e.method, "cleanup", "repeated_conversion_or_clone");
            }
        }
        visit::visit_expr_method_call(self, e);
    }

    fn visit_expr_call(&mut self, e: &'ast syn::ExprCall) {
        if matches!(&*e.func, Expr::Path(p) if p.path.is_ident("Ok"))
            && matches!(e.args.first(), Some(Expr::Try(_)))
        {
            self.note(e, "cleanup", "check_error_conversion");
        }
        visit::visit_expr_call(self, e);
    }
}
