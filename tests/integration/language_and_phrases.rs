use carmen_lang::run;

#[test]
fn lambdas_closures_and_indexing_work_across_values() {
    let source = r#"
        def make_transposer(semitones) {
            return fn(note) => note + semitones;
        };
        let up3 = make_transposer(3);
        let mapped = map([c4, d4, e4], up3);
        let total = reduce([1, 2, 3, 4], 0, fn(acc, x) { return acc + x; });
        let triad = (c4, e4, g4);
        let text = "carmen";
        [mapped[0], mapped[-1], total, triad[1], triad[-1], text[0], text[-1], [10, 20, 30][1]];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(out, "[d#4, g4, 10, e4, g4, \"c\", \"n\", 20]");
}

#[test]
fn duration_arithmetic_and_set_algebra_are_exact() {
    let source = r#"
        let dur1 = 1/2 - 1/8;
        let dur2 = 1/4 * 1.5;
        let dur3 = 3/4 / 3;
        let ratio = (3/4) / (1/4);
        let pcs_u = {0, 4} + {4, 7};
        let pcs_i = {0, 4, 7} & {4, 7, 11};
        let pcs_d = {0, 4, 7} - {7};
        let set_i = {1, 2, 2, 3} & {2, 3, 4};
        let set_eq = {1, 2, 2} == {2, 1};
        [dur1 == 3/8, dur2 == 3/8, dur3 == 1/4, ratio == 3, pcs_u == {0, 4, 7}, pcs_i == {4, 7}, pcs_d == {0, 4}, set_i == {2, 3}, set_eq];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(
        out,
        "[true, true, true, true, true, true, true, true, true]"
    );
}

#[test]
fn functional_math_and_string_builtins_work() {
    let source = r#"
        let xs = [3, 1, 4, 1, 5];
        let uniq = unique(xs);
        let sorted = sort(uniq);
        let chunks = partition([1, 2, 3, 4, 5], 2);
        let rotated = rotate([1, 2, 3, 4], 1);
        let flat = flatten([[1, 2], [3, [4]]]);
        let evens = filter(range(1, 7), fn(x) => x % 2 == 0);
        let words = join(split("carmen-music-lang", "-"), "_");
        [sorted, chunks, rotated, flat, evens, words, abs(-5), clamp(12, 0, 10), mod_wrap(-1, 12)];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(
        out,
        "[[1, 3, 4, 5], [[1, 2], [3, 4], [5]], [2, 3, 4, 1], [1, 2, 3, [4]], [2, 4, 6], \"carmen_music_lang\", 5, 10, 11]"
    );
}

#[test]
fn phrase_disassembly_reassembly_and_rhythm_transforms_round_trip() {
    let source = r#"
        let phrase = [1/4 c4 mp staccato, 1/4 e4 mf, 1/4 ~, 1/4 g4 f accent];
        let durs = extract_rhythms(phrase);
        let pitches = extract_pitches(phrase, include_rests=true);
        let dyns = extract_dynamics(phrase);
        let arts = extract_articulations(phrase);
        let rebuilt = make_phrase(durs, pitches, dyns, arts);
        let tied = filter_tie([1/4 c4, 1/4 c4, 1/2 d4]);
        let rep = filter_repeat([1/4 c4, 1/4 c4, 1/4 d4]);
        let aug = augment([1/4 c4, 1/8 d4], 2);
        let dim = diminish(aug, 2);
        let poly = polyrhythm([[1, 1, 1], [1, 1, 1, 1]], 1/1);
        let v_merged = merge_voices([[1/2 c4, 1/2 d4], [1/4 e4, 1/4 f4, 1/2 g4]]);
        let demixed = demix_chords(v_merged, 0);
        [
            length(rebuilt) == 4,
            extract_rhythms(tied) == [1/2, 1/2],
            extract_pitches(rep, include_rests=true) == [c4, ~, d4],
            extract_rhythms(dim) == [1/4, 1/8],
            poly[0][0] == 1/3 and poly[1][0] == 1/4,
            length(v_merged) == 3,
            length(demixed) == 3
        ];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(out, "[true, true, true, true, true, true, true]");
}

#[test]
fn lambdas_work_inside_constraint_solvers() {
    let source = r#"
        let grid = [[[c4, e4]], [[d4, f4, a4]], [[e4, g4]]];
        let solved = solve_grid(grid, [fn(step, prev, curr) => step == 1 or curr[0] != prev[0]]);
        length(solved) == 3 and solved[0][0] != solved[1][0];
    "#;
    assert_eq!(format!("{}", run(source).unwrap()), "true");
}
