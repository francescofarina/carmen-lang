use super::sequence::integer;
use super::{BuiltinFunction, BuiltinRegistry};
use crate::core::traits::Transpose;
use crate::core::{Pitch, PitchClass, PitchClassSet};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::collections::HashMap;
use std::sync::OnceLock;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use SetTheoryBuiltin::*;
    for (function, parameters, summary) in [
        (
            ForteName,
            "set_or_chord",
            "Identify the Allen Forte set-class label (e.g. \"3-11\", \"4-Z15\") of a set, chord, or pitch list.",
        ),
        (
            ForteSet,
            "label",
            "Construct a PitchClassSet in prime form from an Allen Forte label.",
        ),
        (
            ZMate,
            "set_or_chord",
            "Find the Z-related set class sharing the same interval-class vector, or nil if none exists.",
        ),
        (
            Complement,
            "set_or_chord",
            "Compute the mod-12 pitch-class complement of a set, chord, or pitch list.",
        ),
        (
            RowForm,
            "row, form, transposition=0",
            "Compute P, I, R, or RI form of a pitch or pitch-class row at transposition n (0-11).",
        ),
        (
            InvarianceMatrix,
            "row",
            "Compute the 12x12 T/I common-tone invariance counts for a pitch-class row.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum SetTheoryBuiltin {
    ForteName,
    ForteSet,
    ZMate,
    Complement,
    RowForm,
    InvarianceMatrix,
}

#[derive(Clone)]
struct ForteEntry {
    label: String,
    prime: Vec<u8>,
    z_mate_label: Option<String>,
}

struct ForteCatalog {
    by_prime: HashMap<Vec<u8>, ForteEntry>,
    by_label: HashMap<String, ForteEntry>,
}

// Allen Forte (1973) set classes for cardinalities 0..=6.
// Cardinalities 7..=12 are generated deterministically as exact pitch-class complements.
const BASE_FORTE_SETS: &[(&str, &[u8], Option<&str>)] = &[
    // Card 0
    ("0-1", &[], None),
    // Card 1
    ("1-1", &[0], None),
    // Card 2
    ("2-1", &[0, 1], None),
    ("2-2", &[0, 2], None),
    ("2-3", &[0, 3], None),
    ("2-4", &[0, 4], None),
    ("2-5", &[0, 5], None),
    ("2-6", &[0, 6], None),
    // Card 3
    ("3-1", &[0, 1, 2], None),
    ("3-2", &[0, 1, 3], None),
    ("3-3", &[0, 1, 4], None),
    ("3-4", &[0, 1, 5], None),
    ("3-5", &[0, 1, 6], None),
    ("3-6", &[0, 2, 4], None),
    ("3-7", &[0, 2, 5], None),
    ("3-8", &[0, 2, 6], None),
    ("3-9", &[0, 2, 7], None),
    ("3-10", &[0, 3, 6], None),
    ("3-11", &[0, 3, 7], None),
    ("3-12", &[0, 4, 8], None),
    // Card 4
    ("4-1", &[0, 1, 2, 3], None),
    ("4-2", &[0, 1, 2, 4], None),
    ("4-3", &[0, 1, 3, 4], None),
    ("4-4", &[0, 1, 2, 5], None),
    ("4-5", &[0, 1, 2, 6], None),
    ("4-6", &[0, 1, 2, 7], None),
    ("4-7", &[0, 1, 4, 5], None),
    ("4-8", &[0, 1, 5, 6], None),
    ("4-9", &[0, 1, 6, 7], None),
    ("4-10", &[0, 2, 3, 5], None),
    ("4-11", &[0, 1, 3, 5], None),
    ("4-12", &[0, 2, 3, 6], None),
    ("4-13", &[0, 1, 3, 6], None),
    ("4-14", &[0, 2, 3, 7], None),
    ("4-Z15", &[0, 1, 4, 6], Some("4-Z29")),
    ("4-16", &[0, 1, 5, 7], None),
    ("4-17", &[0, 3, 4, 7], None),
    ("4-18", &[0, 1, 4, 7], None),
    ("4-19", &[0, 1, 4, 8], None),
    ("4-20", &[0, 1, 5, 8], None),
    ("4-21", &[0, 2, 4, 6], None),
    ("4-22", &[0, 2, 4, 7], None),
    ("4-23", &[0, 2, 5, 7], None),
    ("4-24", &[0, 2, 4, 8], None),
    ("4-25", &[0, 2, 6, 8], None),
    ("4-26", &[0, 3, 5, 8], None),
    ("4-27", &[0, 2, 5, 8], None),
    ("4-28", &[0, 3, 6, 9], None),
    ("4-Z29", &[0, 1, 3, 7], Some("4-Z15")),
    // Card 5
    ("5-1", &[0, 1, 2, 3, 4], None),
    ("5-2", &[0, 1, 2, 3, 5], None),
    ("5-3", &[0, 1, 2, 4, 5], None),
    ("5-4", &[0, 1, 2, 3, 6], None),
    ("5-5", &[0, 1, 2, 3, 7], None),
    ("5-6", &[0, 1, 2, 5, 6], None),
    ("5-7", &[0, 1, 2, 6, 7], None),
    ("5-8", &[0, 2, 3, 4, 6], None),
    ("5-9", &[0, 1, 2, 4, 6], None),
    ("5-10", &[0, 1, 3, 4, 6], None),
    ("5-11", &[0, 2, 3, 4, 7], None),
    ("5-Z12", &[0, 1, 3, 5, 6], Some("5-Z36")),
    ("5-13", &[0, 1, 2, 4, 8], None),
    ("5-14", &[0, 1, 2, 5, 7], None),
    ("5-15", &[0, 1, 2, 6, 8], None),
    ("5-16", &[0, 1, 3, 4, 7], None),
    ("5-Z17", &[0, 1, 3, 4, 8], Some("5-Z37")),
    ("5-Z18", &[0, 1, 4, 5, 7], Some("5-Z38")),
    ("5-19", &[0, 1, 3, 6, 7], None),
    ("5-20", &[0, 1, 3, 7, 8], None),
    ("5-21", &[0, 1, 4, 5, 8], None),
    ("5-22", &[0, 1, 4, 7, 8], None),
    ("5-23", &[0, 2, 3, 5, 7], None),
    ("5-24", &[0, 1, 3, 5, 7], None),
    ("5-25", &[0, 2, 3, 5, 8], None),
    ("5-26", &[0, 2, 4, 5, 8], None),
    ("5-27", &[0, 1, 3, 5, 8], None),
    ("5-28", &[0, 2, 3, 6, 8], None),
    ("5-29", &[0, 1, 3, 6, 8], None),
    ("5-30", &[0, 1, 4, 6, 8], None),
    ("5-31", &[0, 1, 3, 6, 9], None),
    ("5-32", &[0, 1, 4, 6, 9], None),
    ("5-33", &[0, 2, 4, 6, 8], None),
    ("5-34", &[0, 2, 4, 6, 9], None),
    ("5-35", &[0, 2, 4, 7, 9], None),
    ("5-Z36", &[0, 1, 2, 4, 7], Some("5-Z12")),
    ("5-Z37", &[0, 3, 4, 5, 8], Some("5-Z17")),
    ("5-Z38", &[0, 1, 2, 5, 8], Some("5-Z18")),
    // Card 6 (all 50 hexachords)
    ("6-1", &[0, 1, 2, 3, 4, 5], None),
    ("6-2", &[0, 1, 2, 3, 4, 6], None),
    ("6-Z3", &[0, 1, 2, 3, 5, 6], Some("6-Z36")),
    ("6-Z4", &[0, 1, 2, 4, 5, 6], Some("6-Z37")),
    ("6-5", &[0, 1, 2, 3, 6, 7], None),
    ("6-Z6", &[0, 1, 2, 5, 6, 7], Some("6-Z38")),
    ("6-7", &[0, 1, 2, 6, 7, 8], None),
    ("6-8", &[0, 2, 3, 4, 5, 7], None),
    ("6-9", &[0, 1, 2, 3, 5, 7], None),
    ("6-Z10", &[0, 1, 3, 4, 5, 7], Some("6-Z39")),
    ("6-Z11", &[0, 1, 2, 4, 5, 7], Some("6-Z40")),
    ("6-Z12", &[0, 1, 2, 4, 6, 7], Some("6-Z41")),
    ("6-Z13", &[0, 1, 3, 4, 6, 7], Some("6-Z42")),
    ("6-14", &[0, 1, 3, 4, 5, 8], None),
    ("6-15", &[0, 1, 2, 4, 5, 8], None),
    ("6-16", &[0, 1, 4, 5, 6, 8], None),
    ("6-Z17", &[0, 1, 2, 4, 7, 8], Some("6-Z43")),
    ("6-18", &[0, 1, 2, 5, 7, 8], None),
    ("6-Z19", &[0, 1, 3, 4, 7, 8], Some("6-Z44")),
    ("6-20", &[0, 1, 4, 5, 8, 9], None),
    ("6-21", &[0, 2, 3, 4, 6, 8], None),
    ("6-22", &[0, 1, 2, 4, 6, 8], None),
    ("6-Z23", &[0, 2, 3, 5, 6, 8], Some("6-Z45")),
    ("6-Z24", &[0, 1, 3, 4, 6, 8], Some("6-Z46")),
    ("6-Z25", &[0, 1, 3, 5, 6, 8], Some("6-Z47")),
    ("6-Z26", &[0, 1, 3, 5, 7, 8], Some("6-Z48")),
    ("6-27", &[0, 1, 3, 4, 6, 9], None),
    ("6-Z28", &[0, 1, 3, 5, 6, 9], Some("6-Z49")),
    ("6-Z29", &[0, 1, 3, 6, 8, 9], Some("6-Z50")),
    ("6-30", &[0, 1, 3, 6, 7, 9], None),
    ("6-31", &[0, 1, 3, 5, 8, 9], None),
    ("6-32", &[0, 2, 4, 5, 7, 9], None),
    ("6-33", &[0, 2, 3, 5, 7, 9], None),
    ("6-34", &[0, 1, 3, 5, 7, 9], None),
    ("6-35", &[0, 2, 4, 6, 8, 10], None),
    ("6-Z36", &[0, 1, 2, 3, 4, 7], Some("6-Z3")),
    ("6-Z37", &[0, 1, 2, 3, 4, 8], Some("6-Z4")),
    ("6-Z38", &[0, 1, 2, 3, 7, 8], Some("6-Z6")),
    ("6-Z39", &[0, 2, 3, 4, 5, 8], Some("6-Z10")),
    ("6-Z40", &[0, 1, 2, 3, 5, 8], Some("6-Z11")),
    ("6-Z41", &[0, 1, 2, 3, 6, 8], Some("6-Z12")),
    ("6-Z42", &[0, 1, 2, 3, 6, 9], Some("6-Z13")),
    ("6-Z43", &[0, 1, 2, 5, 6, 8], Some("6-Z17")),
    ("6-Z44", &[0, 1, 2, 5, 6, 9], Some("6-Z19")),
    ("6-Z45", &[0, 2, 3, 4, 6, 9], Some("6-Z23")),
    ("6-Z46", &[0, 1, 2, 4, 6, 9], Some("6-Z24")),
    ("6-Z47", &[0, 1, 2, 4, 7, 9], Some("6-Z25")),
    ("6-Z48", &[0, 1, 2, 5, 7, 9], Some("6-Z26")),
    ("6-Z49", &[0, 1, 3, 4, 7, 9], Some("6-Z28")),
    ("6-Z50", &[0, 1, 4, 6, 7, 9], Some("6-Z29")),
];

fn canonical_prime_vec(pcs: &PitchClassSet) -> Vec<u8> {
    let prime = pcs.prime_form();
    let mut vals: Vec<u8> = prime.classes.iter().map(|pc| pc.0).collect();
    vals.sort_unstable();
    vals
}

fn complement_pcs(pcs: &PitchClassSet) -> PitchClassSet {
    let present: [bool; 12] =
        std::array::from_fn(|i| pcs.classes.contains(&PitchClass::new(i as u8)));
    let classes = (0..12)
        .filter(|&i| !present[i])
        .map(|i| PitchClass::new(i as u8))
        .collect();
    PitchClassSet { classes }
}

fn catalog() -> &'static ForteCatalog {
    static CATALOG: OnceLock<ForteCatalog> = OnceLock::new();
    CATALOG.get_or_init(|| {
        let mut by_prime = HashMap::new();
        let mut by_label = HashMap::new();

        for &(label, pcs, z_mate) in BASE_FORTE_SETS {
            let set = PitchClassSet::from_u8_values(pcs.to_vec());
            let key = canonical_prime_vec(&set);
            let entry = ForteEntry {
                label: label.to_string(),
                prime: key.clone(),
                z_mate_label: z_mate.map(str::to_string),
            };
            by_prime.insert(key, entry.clone());
            by_label.insert(label.to_ascii_uppercase(), entry);

            if pcs.len() < 6 {
                let comp_card = 12 - pcs.len();
                let (_, suffix) = label.split_once('-').expect("valid Forte label");
                let comp_label = format!("{comp_card}-{suffix}");
                let comp_z = z_mate.map(|zm| {
                    let (_, zs) = zm.split_once('-').expect("valid Z-mate label");
                    format!("{comp_card}-{zs}")
                });
                let comp_set = complement_pcs(&set);
                let comp_key = canonical_prime_vec(&comp_set);
                let comp_entry = ForteEntry {
                    label: comp_label.clone(),
                    prime: comp_key.clone(),
                    z_mate_label: comp_z,
                };
                by_prime.insert(comp_key, comp_entry.clone());
                by_label.insert(comp_label.to_ascii_uppercase(), comp_entry);
            }
        }
        ForteCatalog { by_prime, by_label }
    })
}

pub fn forte_label_for_pcs(pcs: &PitchClassSet) -> Option<String> {
    let key = canonical_prime_vec(pcs);
    catalog().by_prime.get(&key).map(|e| e.label.clone())
}

pub fn forte_z_mate_for_pcs(pcs: &PitchClassSet) -> Option<PitchClassSet> {
    let key = canonical_prime_vec(pcs);
    let entry = catalog().by_prime.get(&key)?;
    let z_label = entry.z_mate_label.as_ref()?;
    let z_entry = catalog().by_label.get(&z_label.to_ascii_uppercase())?;
    Some(PitchClassSet::from_u8_values(z_entry.prime.clone()))
}

fn value_to_pcs(val: &Value, span: Span) -> Result<PitchClassSet> {
    match val {
        Value::PitchClassSet(pcs) => Ok(pcs.clone()),
        Value::Chord(c) => Ok(PitchClassSet::from_pitches(&c.pitches)),
        Value::List(items) | Value::Set(items) => {
            let mut classes = Vec::with_capacity(items.len());
            for item in items {
                match item {
                    Value::Pitch(p) => classes.push(p.pitch_class),
                    Value::PitchClass(pc) => classes.push(*pc),
                    Value::Number(n) if n.fract() == 0.0 => {
                        classes.push(PitchClass::new((*n as i32).rem_euclid(12) as u8));
                    }
                    _ => {
                        return Err(ErrorSource::Type(
                            "Expected pitches, pitch classes, or integers 0..11".into(),
                        )
                        .with_span(span))
                    }
                }
            }
            Ok(PitchClassSet::new(classes))
        }
        _ => Err(
            ErrorSource::Type("Expected a PitchClassSet, Chord, Set, or pitch list".into())
                .with_span(span),
        ),
    }
}

impl BuiltinFunction for SetTheoryBuiltin {
    fn name(&self) -> &'static str {
        match self {
            Self::ForteName => "forte_name",
            Self::ForteSet => "forte_set",
            Self::ZMate => "z_mate",
            Self::Complement => "complement",
            Self::RowForm => "row_form",
            Self::InvarianceMatrix => "invariance_matrix",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::ForteName, [target], []) => {
                let pcs = value_to_pcs(target, *span)?;
                let label = forte_label_for_pcs(&pcs)
                    .ok_or_else(|| invalid("Could not match pitch-class set in Forte table"))?;
                Ok(Value::String(label))
            }
            (Self::ForteSet, [Value::String(label)], []) => {
                let normalized = label.trim().to_ascii_uppercase();
                let entry = catalog()
                    .by_label
                    .get(&normalized)
                    .ok_or_else(|| invalid(&format!("Unknown Forte set-class label '{label}'")))?;
                Ok(Value::PitchClassSet(PitchClassSet::from_u8_values(
                    entry.prime.clone(),
                )))
            }
            (Self::ZMate, [target], []) => {
                let pcs = value_to_pcs(target, *span)?;
                Ok(match forte_z_mate_for_pcs(&pcs) {
                    Some(mate) => Value::PitchClassSet(mate),
                    None => Value::Nil,
                })
            }
            (Self::Complement, [target], []) => {
                let pcs = value_to_pcs(target, *span)?;
                Ok(Value::PitchClassSet(complement_pcs(&pcs)))
            }
            (Self::RowForm, args, kwargs) => row_form(args, kwargs, *span),
            (Self::InvarianceMatrix, [Value::List(row)], []) => invariance_matrix(row, *span),
            _ => Err(invalid("Invalid arguments for set theory function")),
        }
    }
}

fn row_form(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (row, form, trans) = match (args, kwargs) {
        ([Value::List(r), Value::String(f)], []) => (r.as_slice(), f.as_str(), 0),
        ([Value::List(r), Value::String(f), Value::Number(t)], []) => (
            r.as_slice(),
            f.as_str(),
            integer(*t, "Transposition", span)?,
        ),
        ([Value::List(r), Value::String(f)], [(k, Value::Number(t))]) if k == "transposition" => (
            r.as_slice(),
            f.as_str(),
            integer(*t, "Transposition", span)?,
        ),
        _ => {
            return Err(invalid(
                "Use row_form(row, \"P\"|\"I\"|\"R\"|\"RI\", transposition=0)",
            ))
        }
    };
    if row.is_empty() {
        return Err(invalid("Row cannot be empty"));
    }
    enum RowElem {
        Pitch(Pitch),
        Pc(PitchClass),
        Num(i32),
    }
    let parsed: Vec<RowElem> = row
        .iter()
        .map(|v| match v {
            Value::Pitch(p) => Ok(RowElem::Pitch(*p)),
            Value::PitchClass(pc) => Ok(RowElem::Pc(*pc)),
            Value::Number(n) if n.fract() == 0.0 => Ok(RowElem::Num(*n as i32)),
            _ => Err(invalid(
                "Row must contain pitches, pitch classes, or integers",
            )),
        })
        .collect::<Result<_>>()?;

    let form_upper = form.trim().to_ascii_uppercase();
    let (invert, reverse) = match form_upper.as_str() {
        "P" => (false, false),
        "I" => (true, false),
        "R" => (false, true),
        "RI" | "IR" => (true, true),
        _ => return Err(invalid("Row form must be \"P\", \"I\", \"R\", or \"RI\"")),
    };

    let first_semi = match parsed[0] {
        RowElem::Pitch(p) => p.sounding_semitone(),
        RowElem::Pc(pc) => i32::from(pc.0),
        RowElem::Num(n) => n,
    };

    let mut result: Vec<Value> = parsed
        .into_iter()
        .map(|elem| match elem {
            RowElem::Pitch(p) => {
                let delta = if invert {
                    2 * first_semi - 2 * p.sounding_semitone()
                } else {
                    0
                };
                Value::Pitch(p.transpose(delta + trans))
            }
            RowElem::Pc(pc) => {
                let base = if invert {
                    (2 * first_semi - i32::from(pc.0)).rem_euclid(12)
                } else {
                    i32::from(pc.0)
                };
                Value::PitchClass(PitchClass::new((base + trans).rem_euclid(12) as u8))
            }
            RowElem::Num(n) => {
                let base = if invert {
                    (2 * first_semi - n).rem_euclid(12)
                } else {
                    n.rem_euclid(12)
                };
                Value::Number(f64::from((base + trans).rem_euclid(12)))
            }
        })
        .collect();

    if reverse {
        result.reverse();
    }
    Ok(Value::List(result))
}

fn invariance_matrix(row: &[Value], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    if row.is_empty() || row.len() > 24 {
        return Err(invalid(
            "invariance_matrix needs a row of 1 to 24 pitch classes",
        ));
    }
    let pcs: Vec<u8> = row
        .iter()
        .map(|v| match v {
            Value::Pitch(p) => Ok(p.pitch_class.0),
            Value::PitchClass(pc) => Ok(pc.0),
            Value::Number(n) if n.fract() == 0.0 => Ok((*n as i32).rem_euclid(12) as u8),
            _ => Err(invalid(
                "Row must contain pitches, pitch classes, or integers",
            )),
        })
        .collect::<Result<_>>()?;

    let mut matrix = Vec::with_capacity(12);
    for t in 0..12u8 {
        let mut r_row = Vec::with_capacity(12);
        for i in 0..12u8 {
            // Count elements in row[0..n] invariant between P_t and I_i
            let p_t: Vec<u8> = pcs.iter().map(|&pc| (pc + t) % 12).collect();
            let i_i: Vec<u8> = pcs.iter().map(|&pc| (12 + i - (pc % 12)) % 12).collect();
            let common = p_t.iter().filter(|pc| i_i.contains(pc)).count();
            r_row.push(Value::Number(common as f64));
        }
        matrix.push(Value::List(r_row));
    }
    Ok(Value::List(matrix))
}
