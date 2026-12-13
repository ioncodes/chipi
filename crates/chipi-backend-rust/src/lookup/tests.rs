use super::*;
use chipi_core::{compile, interp::decode};

const GEKKO: &str = include_str!("../../../../corpus/gekko.chipi");
const DSP: &str = include_str!("../../../../corpus/dsp.chipi");
const RV: &str = include_str!("../../../../examples/rv32i.chipi");

/// The primary index of `word` under the key `mask`, as the emitted `index` computes it.
fn gather(mask: u32, word: u32) -> usize {
    bits(mask)
        .into_iter()
        .fold(0, |k, b| k * 2 + usize::from(word & b != 0))
}

/// The terminal that `word` reaches from `edge`.
fn evaluate(d: &Diagram, mut edge: Edge, word: u32) -> Edge {
    while let Some(b) = d.branch(edge) {
        edge = if word & b.bit == 0 { b.low } else { b.high };
    }
    edge
}

/// Gekko keys on bits that leave out reserved bits: tagged entries reject a set reserved bit,
/// and clearing a tag breaks verification.
#[test]
fn reserved_bits_are_not_part_of_the_index() {
    let isa = compile(GEKKO).unwrap();
    let mut p = Plan::build(&isa).unwrap();
    assert_eq!(p.mask, 0xfc0007ff);
    assert_eq!(p.primary.len() - p.unresolved(), 126_544);
    let mut d = Diagram::new();
    let root = d.source(&isa).unwrap();
    assert!(p.verify(&mut d, root));
    for (word, bit, name) in [
        (0x7c094040, 0x00400000, "cmpl"),
        (0x4e800020, 0x800, "bclrx"),
    ] {
        let k = gather(p.mask, word);
        assert_eq!(k, gather(p.mask, word | bit));
        let entry = usize::from(p.primary[k]);
        assert_ne!(entry & TAG, 0);
        let id = entry & 255;
        assert_eq!(isa.tree.opcodes[id].name, name);
        assert_ne!(p.reserved.as_ref().unwrap()[id] & bit, 0);
        assert_eq!(evaluate(&d, root, word), id);
        assert_eq!(evaluate(&d, root, word | bit), 0);
        assert_eq!(decode(&isa, word.into()).opcode_id, id);
        assert_eq!(decode(&isa, (word | bit).into()).opcode_id, 0);
    }
    assert_eq!(gather(p.mask, 0x7c094040), 0xf840);
    let id = usize::from(p.primary[0xf840]) & 255;
    assert_eq!(p.reserved.as_ref().unwrap()[id], 0x00400000);
    p.primary[0xf840] &= 255;
    assert!(!p.verify(&mut d, root));
}

/// RV32I resolves on its exact key. One flipped entry breaks verification, and keys that are too
/// narrow or too wide are rejected.
#[test]
fn exact_key_and_corrupted_entry() {
    let isa = compile(RV).unwrap();
    let mut p = Plan::build(&isa).unwrap();
    assert_eq!(
        (p.mask, p.primary.len(), p.unresolved()),
        (0xfe00707f, 131072, 0)
    );
    let mut d = Diagram::new();
    let root = d.source(&isa).unwrap();
    p.primary[0] ^= 1;
    assert!(!p.verify(&mut d, root));
    assert!(Plan::pack(&mut d, root, 1 << 8, 38, None).is_none());
    assert!(Plan::pack(&mut d, root, u32::MAX, 38, None).is_none());
}

/// Invalid DSP words still carry the length the length arms select, and a length flag on a
/// reserved encoding is verified too.
#[test]
fn invalid_length_is_independent_of_id() {
    let isa = compile(DSP).unwrap();
    let p = Plan::build(&isa).unwrap();
    assert_eq!(
        (p.mask, p.primary.len(), p.unresolved()),
        (0xffff0000, 65536, 0)
    );
    assert_eq!(p.widths, Some([16, 32]));
    let mut invalid = false;
    for (i, &e) in p.primary.iter().enumerate() {
        if e & 127 == 0 {
            invalid = true;
            let word = (i as u64) << 16;
            assert_eq!(
                decode(&isa, word).len_bytes,
                if e & 128 == 0 { 2 } else { 4 }
            );
        }
    }
    assert!(invalid);
    // A length arm that also covers reserved encodings.
    let mut d = Diagram::new();
    let root = d.joint(&isa, 0, [16, 32]).unwrap();
    let mut lengths = Plan::pack(&mut d, root, p.mask, p.base, p.widths).unwrap();
    assert_eq!(lengths.primary[0x60], 128);
    assert_eq!(lengths.primary[0], 0);
    lengths.primary[0x60] = 0;
    assert!(!lengths.verify(&mut d, root));
}

/// A guard in a selection condition falls through to later arms. A guard on the selected leaf
/// makes the word invalid.
#[test]
fn guards_fall_through_only_during_selection() {
    let isa = compile(include_str!("../../../../examples/guard_chain.chipi")).unwrap();
    let mut d = Diagram::new();
    let root = d.source(&isa).unwrap();
    assert_eq!(isa.tree.opcodes[evaluate(&d, root, 0x12)].name, "mov");
    assert_eq!(isa.tree.opcodes[evaluate(&d, root, 0x11)].name, "eq");
    assert_eq!(evaluate(&d, root, 0x1090), 0);
    let spec = r#"decoder Test {
width = 16
bit_order = lsb0
endian = little
}
selector op [15:12]
specific op=0 [8]=1 v:u4[3:0] when v == 1 || v == 2 | "specific"
general op=0 v:u4[3:0] | "general"
"#;
    let isa = compile(spec).unwrap();
    let root = d.source(&isa).unwrap();
    for w in 0..=0x1ff {
        assert_eq!(evaluate(&d, root, w), decode(&isa, w.into()).opcode_id);
    }
    assert_eq!(evaluate(&d, root, 0x100), 0);
    assert_ne!(evaluate(&d, root, 0x101), 0);
    assert_ne!(evaluate(&d, root, 0), 0);
}

/// Scattered keys pack the lowest and highest index correctly, and `table` takes its bits in any
/// order.
#[test]
fn arbitrary_key_order_and_boundary_indices() {
    for mask in [0x8100_0301u32, 0x00f0_0f0f, 0xaaaa_aaaa] {
        let n = 1 << mask.count_ones();
        let mut d = Diagram::new();
        let root = d.compare(mask, mask, 2, 0).unwrap();
        let p = Plan::pack(&mut d, root, mask, 3, None).unwrap();
        assert_eq!(p.primary[0], 0);
        assert_eq!(p.primary[n - 1], 2);
        assert!(p.verify(&mut d, root));
    }
    let mut d = Diagram::new();
    let root = d.table(&[1, 1 << 31], &[0, 1, 2, 3]).unwrap();
    assert_eq!(evaluate(&d, root, 1), 2);
    assert_eq!(evaluate(&d, root, 1 << 31), 1);
}

/// Secondary tables and the original fallback both reconstruct, and corrupting either one breaks
/// verification.
#[test]
fn secondary_and_original_paths_reconstruct() {
    let mut d = Diagram::new();
    for mask in [0x55, 0x1ffff] {
        let sub = d.compare(mask, mask, 1, 2).unwrap();
        let sub = d.table(&[1 << 24], &[3, sub]).unwrap();
        let root = d.table(&[1 << 23], &[0, sub]).unwrap();
        let mut p = Plan::pack(&mut d, root, 1 << 23, 4, None).unwrap();
        assert!(p.verify(&mut d, root));
        match &mut p.residuals[0] {
            Residual::Table { entries, .. } if mask == 0x55 => entries[0] = 0,
            Residual::Original if mask == 0x1ffff => p.primary[1] = 0,
            _ => panic!("wrong residual form"),
        }
        assert!(!p.verify(&mut d, root));
    }
}

/// Two residuals that reject different bits for the same id cannot share one reserved mask.
#[test]
fn conflicting_zero_masks_keep_separate_residuals() {
    let mut d = Diagram::new();
    let a = d.compare(1, 0, 1, 0).unwrap();
    let b = d.compare(2, 0, 1, 0).unwrap();
    let root = d.table(&[8, 4], &[0, 0, a, b]).unwrap();
    let mut p = Plan::pack(&mut d, root, 12, 2, None).unwrap();
    p.try_reserved();
    assert!(p.reserved.is_none());
    assert!(p.verify(&mut d, root));
}

/// Context fields, guards reading too many word bits and an exhausted budget all leave the tree
/// classifier in place.
#[test]
fn unsupported_inputs_keep_the_original_classifier() {
    let mut isa = compile(RV).unwrap();
    isa.decoder.context.push(CtxField {
        name: "flag".into(),
        width: 1,
        default: 0,
    });
    assert!(Plan::build(&isa).is_none());
    assert!(emit_decoder(&isa).contains("static SEC:"));

    let src =
        include_str!("../../../../examples/guard_chain.chipi").replace("a == b", "word[12:0] == 0");
    let unsupported = compile(&src).unwrap();
    assert!(Diagram::new().source(&unsupported).is_none());
    let mut d = Diagram::new();
    assert!(d.charge(usize::MAX).is_none());
}

/// Byte-length rows follow each mode combination's tree. A combination-independent table guards
/// out-of-range combos.
#[test]
fn dense_byte_lengths_follow_the_selected_tree() {
    let isa = compile(
        r#"decoder Byte {
        width = 8
        bit_order = lsb0
        endian = little
        mode m: bool = 0
    }
    selector op [7:0]
    one op=0 m=0 | "one"
    two op=0 m=1 arg:u8 = fetch(8) | "two {arg}"
    "#,
    )
    .unwrap();
    let m = Model::new(&isa);
    let lens = stream_len_table(&isa, &m, 1);
    assert_eq!(lens.len(), 1);
    let body = byte_lengths(&isa, &m, &lens).unwrap();
    let mut rows = body.lines().filter(|l| l.starts_with("        ["));
    assert!(rows.next().unwrap().starts_with("        [1,1,"));
    assert!(rows.next().unwrap().starts_with("        [2,1,"));
    assert!(body.contains("if combo >= MODE_COMBOS { return 1; }"));
    let isa = compile(include_str!("../../../../corpus/ricoh_5a22.chipi")).unwrap();
    let m = Model::new(&isa);
    let lens = stream_len_table(&isa, &m, 1);
    assert_eq!(lens.len(), 4);
    let body = byte_lengths(&isa, &m, &lens).unwrap();
    assert!(body.contains("BYTE_LENGTHS[combo][word as usize]"));
    assert!(!body.contains("if combo"));
}

/// Grouped dispatch projects the table onto the top five selector bits, and needs all five in
/// the key.
#[test]
fn grouped_dispatch_requires_all_five_bits() {
    let mut src = String::from(
        "decoder Grouped { width = 32 bit_order = lsb0 endian = little }\nselector op [31:27]\n",
    );
    for i in 0..32 {
        let _ = writeln!(src, "op{i} op={i} [0]=0 | \"op{i}\"");
    }
    src.push_str("dispatch group { op0, op1 }\n");
    let isa = compile(&src).unwrap();
    let m = Model::new(&isa);
    let mut p = Plan::build(&isa).unwrap();
    let body = p.dispatch(&isa, &m).unwrap();
    assert!(body.contains("h.group(GroupKind::Op0, inst)"));
    assert!(body.contains("_ => h.on_invalid(inst)"));
    p.mask &= !(1 << 27);
    assert!(p.dispatch(&isa, &m).is_none());
}
