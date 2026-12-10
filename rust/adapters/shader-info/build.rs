//! Reads what the revision's translator says but does not export (`shader-info-core`'s
//! `sources`: the iteration limits, the loop budget, the rule tables), and which of the public
//! functions the adapter calls the revision has; writes them for `src/main.rs`. Also gives
//! `main.rs` larp's own `emit/counted.rs` without its module docs, so it can be built here
//! against larp's public IR.

use std::path::{Path, PathBuf};

#[allow(dead_code)]
mod sources {
    include!("../shader-info-core/src/sources.rs");
}

/// The public functions the adapter calls where the revision has them: `cfg(larp_has_<name>)`.
const PROBED: [&str; 8] = [
    "set_single_return",
    "single_return",
    "set_host_point_loads",
    "host_point_loads",
    "loop_exit",
    "join_edges",
    "set_host_amd",
    "listed",
];

fn rust_files(dir: &Path, out: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for e in entries.flatten() {
        let p = e.path();
        if p.is_dir() {
            rust_files(&p, out);
        } else if p.extension().is_some_and(|x| x == "rs") {
            out.push(p);
        }
    }
}

fn main() {
    let manifest = PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").expect("cargo sets it"));
    let src = manifest.join("../../crates/larp-shader/src");
    let out = PathBuf::from(std::env::var("OUT_DIR").expect("cargo sets it"));
    println!("cargo::rerun-if-changed={}", src.display());
    let read = |p: &str| std::fs::read_to_string(src.join(p)).ok();
    let facts = sources::revision_facts(read)
        .unwrap_or_else(|e| panic!("shader-info cannot read this revision's translator: {e}"));
    std::fs::write(out.join("revision.rs"), sources::render(&facts)).expect("OUT_DIR is writable");

    println!("cargo::rustc-check-cfg=cfg(larp_counted)");
    match std::fs::read_to_string(src.join("emit/counted.rs")) {
        Ok(text) => {
            let code: Vec<&str> = text.lines().skip_while(|l| l.starts_with("//!")).collect();
            std::fs::write(out.join("counted.rs"), code.join("\n")).expect("OUT_DIR is writable");
            println!("cargo::rustc-cfg=larp_counted");
        }
        Err(_) => std::fs::write(out.join("counted.rs"), "").expect("OUT_DIR is writable"),
    }

    let mut files = Vec::new();
    rust_files(&src, &mut files);
    let all: String = files
        .iter()
        .filter_map(|f| std::fs::read_to_string(f).ok())
        .collect();
    for name in PROBED {
        println!("cargo::rustc-check-cfg=cfg(larp_has_{name})");
        if all.contains(&format!("pub fn {name}(")) {
            println!("cargo::rustc-cfg=larp_has_{name}");
        }
    }
}
