use carmen_lang::{
    common::fraction::Fraction,
    interpreter::{Interpreter, Value},
    run, run_with_interpreter,
};

#[test]
fn test_multivoice_staff() {
    let source = r#"
let x = 1/4 [c4, d, e, f];
let y = x |> transpose(4);
let z = (x, y);

score "Voices" {
    timeline {
        part "Violin" {
            @clef "treble";
            z;
        };
    };
};
"#;

    let result = run(source).unwrap();
    match result {
        Value::Score(score) => {
            assert_eq!(score.timeline.as_ref().unwrap().parts.len(), 1);
            let part = &score.timeline.as_ref().unwrap().parts[0];
            assert_eq!(part.staves.len(), 1);
            let staff = &part.staves[0];
            assert_eq!(staff.voices.len(), 2);
            assert_eq!(staff.voices[0].events.len(), 4);
            assert_eq!(staff.voices[1].events.len(), 4);
        }
        _ => panic!("Expected a score"),
    }
}

#[test]
fn test_part_concatenation() {
    let source = r#"
let part1 = part "Violin" {
    1/4 c4;
    1/4 d4;
};

let part2 = part "Violin" {
    1/4 e4;
    1/4 f4;
};

part1 + part2;
"#;

    let result = run(source).unwrap();
    match result {
        Value::Part(part) => {
            assert_eq!(part.events.len(), 4);
            // Check offsets to ensure they are sequential
            let offsets: Vec<_> = part.events.iter().map(|e| e.offset.to_f64()).collect();
            assert_eq!(offsets, vec![0.0, 0.25, 0.5, 0.75]);
        }
        _ => panic!("Expected a Part value, got {result:?}"),
    }
}

#[test]
fn a_failed_part_restores_the_session_scope_and_time() {
    let mut session = Interpreter::new();
    let mut eval = |source| run_with_interpreter(&mut session, source);
    eval("let theme = 1;").unwrap();
    assert!(eval("part { let theme = 2; 1/4 c4; missing; };").is_err());
    assert_eq!(eval("theme;").unwrap(), Value::Number(1.0));
    let Value::ContextChange(change) = eval("@tempo 120;").unwrap() else {
        panic!("Expected a tempo change");
    };
    assert_eq!(change.time_offset, Fraction::new(0, 1));
}

#[test]
fn nested_return_reaches_the_function_boundary() {
    let source = "def pick() { for (flag in [false, true]) { if (flag) { return 42; }; }; return 7; }; pick();";
    assert_eq!(run(source).unwrap(), Value::Number(42.0));
}

#[test]
fn evaluation_limits_report_errors_and_allow_the_next_command() {
    let mut session = Interpreter::new();
    let mut eval = |source| run_with_interpreter(&mut session, source);
    let source =
        "def countdown(n) { if (n > 0) { countdown(n - 1); } else { 0; }; }; countdown(1024);";
    let error = eval(source).unwrap_err();
    assert!(error.to_string().contains("Function call depth"), "{error}");
    assert_eq!(eval("countdown(4);").unwrap(), Value::Number(0.0));
    let error = eval("[1] * 1000001;").unwrap_err();
    assert!(error.to_string().contains("work limit"), "{error}");
    let error = eval("let cell = [1] * 500; [cell] * 2000;").unwrap_err();
    assert!(error.to_string().contains("work limit"), "{error}");
}

#[test]
fn rhythmic_arithmetic_reduces_before_checking_storage_range() {
    let sum = Fraction::new(1, 65536) + Fraction::new(1, 65536);
    assert_eq!(sum, Fraction::new(1, 32768));
    for source in [
        "1/61 + 1/59 + 1/53 + 1/47 + 1/43 + 1/41;",
        "part { 1/61 c4; 1/59 c4; 1/53 c4; 1/47 c4; 1/43 c4; 1/41 c4; };",
    ] {
        let error = run(source).unwrap_err();
        assert!(error.to_string().contains("out of range"), "{error}");
    }
}

#[test]
fn strings_handle_quotes_and_unfinished_escapes() {
    assert_eq!(
        run(r#""Theme \"A\"";"#).unwrap(),
        Value::String("Theme \"A\"".into()),
    );
    assert!(run("\"unfinished\\")
        .unwrap_err()
        .to_string()
        .contains("Unterminated string"));
}

#[test]
fn durations_accept_multi_digit_numerators() {
    let Value::MusicalEvent(event) = run("12/16 c4;").unwrap() else {
        panic!("Expected a musical event");
    };
    assert_eq!(event.duration.fraction, Fraction::new(3, 4));
    assert_eq!(run("12 / 16;").unwrap(), Value::Number(0.75));
}
