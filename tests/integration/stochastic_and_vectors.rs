use carmen_lang::run;

#[test]
fn stochastic_distributions_and_bridges_are_deterministic_and_bounded() {
    let source = r#"
        let gauss1 = gaussian(16, mean=10, std_dev=2, seed=42);
        let gauss2 = gaussian(16, mean=10, std_dev=2, seed=42);
        let exp_v = exponential(12, lambda=2, seed=7);
        let pois_v = poisson(12, 4, seed=9);
        let cauchy_v = cauchy(10, scale=1, seed=3);
        let beta_v = beta_dist(10, 2, 5, seed=11);
        let walk_v = brownian(20, 0.25, seed=5, low=-1, high=1);
        let bridge_v = brownian_bridge(9, 0, 12, 1.5, seed=13);
        [
            gauss1 == gauss2,
            length(exp_v) == 12 and all(exp_v, fn(x) => x >= 0),
            length(pois_v) == 12 and all(pois_v, fn(x) => x >= 0),
            length(cauchy_v) == 10,
            length(beta_v) == 10 and all(beta_v, fn(x) => x >= 0 and x <= 1),
            length(walk_v) == 20 and all(walk_v, fn(x) => x >= -1 and x <= 1),
            bridge_v[0] == 0 and bridge_v[-1] == 12
        ];
    "#;
    assert_eq!(
        format!("{}", run(source).unwrap()),
        "[true, true, true, true, true, true, true]"
    );
}

#[test]
fn markov_chains_cellular_automata_and_waves_work() {
    let source = r#"
        let seq = [c4, d4, e4, d4, c4, g4, e4, c4];
        let table = markov_learn(seq, order=1);
        let gen = markov_generate(seq, 12, seed=99, order=1);
        let explicit = markov_from_transitions([c4, e4, g4], [[0, 1, 0], [0, 0, 1], [1, 0, 0]], 6, seed=1);
        let ca = cellular_automaton(30, [0, 0, 0, 1, 0, 0, 0], 4);
        let blinker = [
            [0, 0, 0, 0, 0],
            [0, 0, 1, 0, 0],
            [0, 0, 1, 0, 0],
            [0, 0, 1, 0, 0],
            [0, 0, 0, 0, 0]
        ];
        let life = game_of_life(blinker, 1);
        let sine = gen_sine(8, cycles=1);
        let env = gen_envelope([[0, 0], [0.5, 1], [1, 0]], 5, curve="linear");
        let tend = gen_tendency(10, [0, 0.5], [0.2, 1.0], seed=4);
        let noise = gen_noise(16, kind="pink", seed=8);
        let chaos = logistic_map(3.9, 0.4, 8);
        [
            length(table) > 0,
            length(gen) == 12,
            explicit == [c4, e4, g4, c4, e4, g4],
            ca[1] == [0, 0, 1, 1, 1, 0, 0],
            life[2] == [0, 1, 1, 1, 0],
            length(sine) == 8,
            env == [0, 0.5, 1, 0.5, 0],
            length(tend) == 10 and length(noise) == 16 and length(chaos) == 8,
            fibonacci(7) == [0, 1, 1, 2, 3, 5, 8],
            prime_numbers(5) == [2, 3, 5, 7, 11]
        ];
    "#;
    assert_eq!(
        format!("{}", run(source).unwrap()),
        "[true, true, true, true, true, true, true, true, true, true]"
    );
}

#[test]
fn vector_to_music_pipeline_builds_valid_carmen_score() {
    let source = r#"
        let curve = brownian(16, 0.3, seed=42) |> vector_smooth(window=3);
        let pitches = vector_to_pitch(curve, c4, c6, scale=scale(c4, "lydian"));
        let durs = vector_to_rhythm(curve, [1/8, 1/4, 1/16]);
        let dyns = vector_to_dynamic(curve, low="p", high="ff");
        let phrase = make_phrase(durs, pitches, dyns);
        score "Stochastic Study" {
            timeline {
                part "Flute" {
                    phrase;
                };
            };
        };
    "#;
    let carmen_lang::interpreter::Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = carmen_lang::performance::Performance::from_score(&score).unwrap();
    assert_eq!(perf.tracks[0].notes.len(), 16);
}
