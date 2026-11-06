//! Decode and dispatch throughput of the generated Rust decoders over the production specs in
//! `corpus/`. Run with `cargo run -p chipi-bench --release`.
//!
//! Each ISA reports nanoseconds per instruction for:
//! - `loop floor`: summing the sample words, the cost of the measurement loop itself;
//! - `classify`: word to opcode id;
//! - `run`: classify, then call through a function-pointer table (`Handler<Ctx>`);
//! - `run_ops`: classify, then static dispatch through the `Ops` trait;
//! - `run_direct` (byte-window ISAs): one load from a table indexed by the word itself;
//! - `stream_len` (ISAs with fetched operands): classify, then the opcode-indexed length table.
//!
//! Every handler does the same trivial work, so the numbers are the decoder's share of an
//! emulator's per-instruction cost. Word samples are deterministic: every byte value for the
//! 8-bit windows, valid encodings drawn from an LCG for the wider ones.

include!(concat!(env!("OUT_DIR"), "/decoders.rs"));

use std::hint::black_box;
use std::time::{Duration, Instant};

const WORDS: usize = 1 << 16;
const PASSES: usize = 64;
const ROUNDS: usize = 5;

/// Deterministic words: `pick` maps an LCG draw to a sample word or rejects it.
fn sample<W>(mut pick: impl FnMut(u64) -> Option<W>) -> Vec<W> {
    let mut state = 0x9E37_79B9_7F4A_7C15u64;
    let mut words = Vec::with_capacity(WORDS);
    while words.len() < WORDS {
        state = state
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        if let Some(w) = pick(state >> 11) {
            words.push(w);
        }
    }
    words
}

/// Best-of-`ROUNDS` timing of `PASSES` passes over `words`, printed as ns per word.
fn report<W, F: FnMut(&[W]) -> u64>(name: &str, words: &[W], mut f: F) {
    let mut best = Duration::MAX;
    let mut acc = 0u64;
    for _ in 0..ROUNDS {
        let t0 = Instant::now();
        for _ in 0..PASSES {
            acc = acc.wrapping_add(black_box(f(black_box(words))));
        }
        best = best.min(t0.elapsed());
    }
    let per = best.as_nanos() as f64 / (PASSES * words.len()) as f64;
    println!("  {name:<22} {per:7.2} ns/insn");
    black_box(acc);
}

/// The common rows for one decoder module. `$combo` is the host mode combination for modal ISAs.
macro_rules! bench_isa {
    ($title:expr, $m:ident, $words:expr $(, combo = $combo:expr)?) => {{
        fn handler(cpu: &mut $m::Cpu, inst: $m::Instruction) {
            cpu.acc = cpu.acc.wrapping_add(inst.0 as u64);
        }
        let words = $words;
        println!("{} ({} words)", $title, words.len());
        report("loop floor", &words, |ws| {
            ws.iter().fold(0u64, |a, &w| a.wrapping_add(w as u64))
        });
        report("classify", &words, |ws| {
            ws.iter()
                .fold(0u64, |a, &w| a.wrapping_add($m::classify($($combo,)? w) as u64))
        });
        let mut table = $m::default_table::<$m::Cpu>();
        for slot in table.iter_mut() {
            *slot = handler;
        }
        let mut cpu = $m::Cpu { acc: 0 };
        report("run", &words, |ws| {
            for &w in ws {
                $m::run($($combo,)? &table, &mut cpu, w);
            }
            cpu.acc
        });
        report("run_ops", &words, |ws| {
            for &w in ws {
                $m::run_ops($($combo,)? &mut cpu, w);
            }
            cpu.acc
        });
        (words, table, cpu)
    }};
}

fn main() {
    if cfg!(debug_assertions) {
        eprintln!("note: this is an unoptimised build; use `cargo run -p chipi-bench --release`");
    }

    let bytes = || sample(|r| Some(r as u8));

    let (words, table, mut cpu) = bench_isa!("SPC700 (8-bit window)", spc700, bytes());
    let direct = spc700::direct_table(&table);
    report("run_direct", &words, |ws| {
        for &w in ws {
            spc700::run_direct(&direct, &mut cpu, w);
        }
        cpu.acc
    });
    report("stream_len", &words, |ws| {
        ws.iter()
            .fold(0u64, |a, &w| a.wrapping_add(spc700::stream_len(w) as u64))
    });

    let (words, table, mut cpu) = bench_isa!(
        "Ricoh 5A22 (8-bit window, mode combo 0)",
        ricoh_5a22,
        bytes(),
        combo = 0
    );
    let direct = ricoh_5a22::direct_table(0, &table);
    report("run_direct", &words, |ws| {
        for &w in ws {
            ricoh_5a22::run_direct(&direct, &mut cpu, w);
        }
        cpu.acc
    });
    report("stream_len", &words, |ws| {
        ws.iter().fold(0u64, |a, &w| {
            a.wrapping_add(ricoh_5a22::stream_len(0, w) as u64)
        })
    });

    bench_isa!(
        "Gekko (32-bit window, valid encodings)",
        gekko,
        sample(|r| {
            let w = r as u32;
            (gekko::classify(w) != gekko::opcode::INVALID).then_some(w)
        })
    );

    bench_isa!(
        "GameCube DSP (32-bit window, valid encodings)",
        dsp,
        sample(|r| {
            let w = r as u32;
            (dsp::classify(w) != dsp::opcode::INVALID).then_some(w)
        })
    );
}
