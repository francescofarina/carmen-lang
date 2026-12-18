use carmen_lang::core::PitchClassSet;
use carmen_lang::run;
use std::collections::{BTreeMap, HashSet};

#[test]
fn forte_table_is_complete_and_bijective_across_all_4096_subsets() {
    let mut distinct_primes: HashSet<Vec<u8>> = HashSet::new();
    for mask in 0u16..4096 {
        let vals: Vec<u8> = (0..12u8).filter(|&i| (mask & (1 << i)) != 0).collect();
        let prime = PitchClassSet::from_u8_values(vals).prime_form();
        let mut sorted: Vec<u8> = prime.classes.iter().map(|pc| pc.0).collect();
        sorted.sort_unstable();
        distinct_primes.insert(sorted);
    }
    assert_eq!(distinct_primes.len(), 224);

    let mut labels = HashSet::new();
    let mut by_card: BTreeMap<usize, usize> = BTreeMap::new();
    for prime in &distinct_primes {
        let nums: Vec<String> = prime.iter().map(|n| n.to_string()).collect();
        let expr = if nums.is_empty() {
            "forte_name({});".to_string()
        } else {
            format!("forte_name({{{}}});", nums.join(", "))
        };
        let label = format!("{}", run(&expr).unwrap());
        let label = label.trim_matches('"').to_string();
        assert!(
            labels.insert(label.clone()),
            "Duplicate Forte label {label}"
        );
        *by_card.entry(prime.len()).or_default() += 1;

        // Round-trip forte_set(label) back to the same prime form
        let round_trip = run(&format!("forte_set(\"{label}\");")).unwrap();
        if !nums.is_empty() {
            let rt_prime = run(&format!("prime_form(forte_set(\"{label}\"));")).unwrap();
            let ex_prime = run(&format!("prime_form({{{}}});", nums.join(", "))).unwrap();
            assert_eq!(rt_prime, ex_prime, "Mismatch for {label}");
        } else {
            assert_eq!(format!("{round_trip}"), "{}");
        }

        // Verify Z-mates share the exact same ICV and are not identical set classes
        let z = run(&format!("z_mate(forte_set(\"{label}\"));")).unwrap();
        let has_z = format!("{z}") != "nil";
        if has_z {
            let z_label = format!("{}", run(&format!("forte_name({z});")).unwrap());
            assert_ne!(
                format!("\"{label}\""),
                z_label,
                "Z-mate of {label} cannot be itself"
            );
            let icv_orig = run(&format!("ic_vector(forte_set(\"{label}\"));")).unwrap();
            let icv_mate = run(&format!("ic_vector({z});")).unwrap();
            assert_eq!(icv_orig, icv_mate, "Z-mate ICV mismatch for {label}");
        }
    }
    assert_eq!(labels.len(), 224);
}

#[test]
fn scales_chords_tonality_map_harmonic_path_and_ambitus_work() {
    let source = r#"
        let scales = list_scales();
        let chords = list_chords();
        let f_maj = scale(f4, "major");
        let dom9 = chord(g3, "dom9", drop=2);
        let phrase = [1/4 c4, 1/4 c#4, 1/4 f#4, 1/4 b4];
        let mapped = tonality_map(phrase, scale(c4, "pentatonic_major"));
        let path = harmonic_path(phrase, [chord(c4, "major"), chord(g3, "dom7")]);
        let bounded = ambitus([c2, g4, c7], c3, c5, mode="fold");
        [
            length(scales) >= 35,
            length(chords) >= 24,
            length(f_maj) == 7,
            length(arpeggiate(dom9, pattern="up_down")) == 8,
            length(mapped) == 4,
            length(path) == 4,
            bounded[0] == c3 and bounded[2] == c5
        ];
    "#;
    assert_eq!(
        format!("{}", run(source).unwrap()),
        "[true, true, true, true, true, true, true]"
    );
}

#[test]
fn all_five_counterpoint_species_and_serial_forms_work() {
    let source = r#"
        let cantus = [c4, d4, f4, e4, d4, c4];
        let sp1 = counterpoint_species(cantus, 1, c4, g5);
        let sp2 = counterpoint_species(cantus, 2, c4, g5);
        let sp3 = counterpoint_species(cantus, 3, c4, g5);
        let sp4 = counterpoint_species(cantus, 4, c4, g5);
        let sp5 = counterpoint_species(cantus, 5, c4, g5);
        let row = [0, 4, 7, 1, 2, 11, 3, 5, 6, 8, 9, 10];
        let ri = row_form(row, "RI", 2);
        let inv = invariance_matrix(row);
        [
            length(sp1) == 6,
            length(sp2) == 11,
            length(sp3) == 21,
            length(sp4) >= 6,
            length(sp5) >= 6,
            length(ri) == 12,
            length(inv) == 12
        ];
    "#;
    assert_eq!(
        format!("{}", run(source).unwrap()),
        "[true, true, true, true, true, true, true]"
    );
}

#[test]
fn generalized_n_voice_harmonize_supports_3_4_and_5_voices() {
    let source = r#"
        let chords = [(c4, e4, g4), (f4, a4, c5), (g3, b3, d4), (c4, e4, g4)];
        let trio = harmonize(chords, [(c2, c4), (c3, a4), (c4, g5)]);
        let satb = harmonize(chords, [(c2, c4), (c3, g4), (c4, a4), (c4, e5)]);
        let quintet = harmonize(
            [(c4, e4, g4, b4), (f4, a4, c5, e5)],
            [(c2, c4), (g2, g4), (c3, c5), (g3, e5), (c4, g5)]
        );
        [length(trio) == 3, length(satb) == 4, length(quintet) == 5];
    "#;
    assert_eq!(format!("{}", run(source).unwrap()), "[true, true, true]");
}

#[test]
fn roman_numerals_analyzes_bach_chorale_cleanly() {
    let bach = include_str!("../../examples/bach-bwv-269.carmen");
    let carmen_lang::interpreter::Value::Score(score) = run(bach).unwrap() else {
        panic!("Expected score");
    };
    let analysis = carmen_lang::analysis::ScoreAnalysis::from_score(&score).unwrap();
    let rn = analysis.roman_numerals(&score).unwrap();
    assert!(
        rn.len() > 5,
        "Expected Roman numerals in BWV 269, got {rn:?}"
    );
}
