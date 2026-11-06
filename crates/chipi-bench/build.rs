//! Generate the corpus decoders the benchmark drives. Each spec under `corpus/` becomes a
//! `pub mod <name>` in `$OUT_DIR/decoders.rs` holding the generated decoder plus a `Cpu` whose
//! `Ops` handlers all do the same trivial work, so the timings measure decode and dispatch
//! rather than the handlers.

use std::path::Path;
use std::{env, fs};

const SPECS: &[&str] = &["ricoh_5a22", "spc700", "gekko", "dsp"];

fn main() {
    let corpus = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../corpus");
    let out = Path::new(&env::var("OUT_DIR").expect("OUT_DIR")).join("decoders.rs");

    let mut file = String::new();
    for name in SPECS {
        let path = corpus.join(format!("{name}.chipi"));
        println!("cargo:rerun-if-changed={}", path.display());
        let src = fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("cannot read {}: {e}", path.display()));
        let isa = chipi_core::compile(&src)
            .unwrap_or_else(|errs| panic!("`{name}` failed to compile: {} error(s)", errs.len()));

        // The decoder's inner attributes move onto the wrapping module.
        let decoder = chipi_backend_rust::emit_decoder(&isa)
            .lines()
            .filter(|l| !l.trim_start().starts_with("#!["))
            .collect::<Vec<_>>()
            .join("\n");
        let ops = trivial_ops(&chipi_backend_rust::emit_stubs(&isa));

        file.push_str(&format!(
            "pub mod {name} {{\n#![allow(warnings, clippy::all, clippy::pedantic)]\n{decoder}\n\n{ops}\n}}\n\n"
        ));
    }
    fs::write(&out, file).unwrap_or_else(|e| panic!("cannot write {}: {e}", out.display()));
}

/// Turn the editable `impl Ops for MyCpu` skeleton into a complete implementation whose every
/// handler folds the instruction word into an accumulator (cheap, but not optimisable away).
fn trivial_ops(stubs: &str) -> String {
    let body = stubs
        .lines()
        .filter(|l| !l.starts_with("//") && !l.starts_with("#![") && !l.starts_with("use "))
        .map(|l| {
            if l.trim_start().starts_with("todo!(") {
                "        self.acc = self.acc.wrapping_add(inst.0 as u64);".to_string()
            } else {
                l.replace("MyCpu", "Cpu")
            }
        })
        .collect::<Vec<_>>()
        .join("\n");
    let state = "pub struct Cpu {\n    // interpreter / lowering state\n}";
    assert_eq!(
        body.matches(state).count(),
        1,
        "the `emit_stubs` skeleton changed shape; update chipi-bench/build.rs"
    );
    body.replace(state, "pub struct Cpu {\n    pub acc: u64,\n}")
}
