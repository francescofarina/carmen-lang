use carmen_lang::editor::{
    evaluate_plot_json, evaluate_plot_json_cancellable, experiment_source, format_source,
    function_catalog_json, source_graph, source_inlay_hints_json,
    source_inlay_hints_json_cancellable, value_plot_json,
};
use carmen_lang::interpreter::builtins::{function_categories, search_functions_in_category};
use carmen_lang::{project::ProjectSource, run_cancellable, EvaluationCancellation};
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;
use std::process::Command;

#[test]
fn selection_prefix_only_gains_a_missing_terminator_before_trailing_comments() {
    let expected = "// 🎹\r\nlet phrase = 1/4 c4;\r\nphrase;  // listen\r\n";
    for input in [expected.to_owned(), expected.replace("phrase;", "phrase")] {
        let wrapped = experiment_source("", &input).unwrap();
        let prefix = wrapped
            .strip_prefix('\n')
            .unwrap()
            .strip_suffix('\n')
            .unwrap();
        assert_eq!(prefix, expected);
        assert_eq!(carmen_lang::run(prefix).unwrap().to_string(), "1/4 c4");
    }
}

#[test]
fn graph_locates_only_the_seed_literal_in_pipes_and_nested_calls() {
    for expr in [
        "theme |> shuffle_pitches(§)",
        "transpose(theme, 7) |> shuffle_pitches(§)",
        "transpose(shuffle_pitches(theme, §), 7)",
        "theme |> shuffle_pitches(§) |> transpose(7)",
        "markov_generate([1, 2, 1], 8, seed = §, order=1)",
        "gaussian(8, 0, 1, §)",
        "gen_noise(8, \"white\", seed=§) |> vector_scale(0, 1)",
        "[ // seed=88\n random_int(1, 7, §)]",
    ] {
        let template =
            format!("// 🎹\nlet theme = 1/4 [c4, e4];\nlet result = {expr}; // seed=9\n");
        let source = template.replace('§', "-11");
        let graph = source_graph(&source).unwrap();
        let seed = &graph[1]["seed"];
        assert_eq!(seed["value"], -11, "{expr}");
        let range = &seed["range"];
        let mut units: Vec<_> = source.encode_utf16().collect();
        let offset = |i: usize| range[i].as_u64().unwrap() as usize;
        units.splice(offset(0)..offset(1), "12".encode_utf16());
        assert_eq!(
            String::from_utf16(&units).unwrap(),
            template.replace('§', "12")
        );
    }
}

#[test]
fn graph_does_not_offer_ambiguous_unsupported_or_shadowed_seed_edits() {
    for expr in [
        "transpose(theme, 7)",
        "poisson(8, 7)",
        "markov_generate(theme, 12, order=1)",
        "theme |> shuffle_pitches(my_seed)",
        "theme |> shuffle_pitches(2 + 3)",
        "theme |> shuffle_pitches(4.5)",
        "theme |> shuffle_pitches(2147483648)",
        "gaussian(8, seed=2, seed=4)",
        "gaussian(8, 0, 1, 7, seed=4)",
        "gaussian(8, 0, seed=4)",
        "choose(theme, 7, unrelated=9)",
        "shuffle_pitches(theme, seed=7)",
        "custom(seed=7)",
        "\"seed=3 shuffle_pitches(7)\"",
        "choose(permute(theme, 7), 11)",
        "fn(choose) => choose(theme, 7)",
    ] {
        let graph = source_graph(&format!("let result = {expr};")).unwrap();
        assert!(graph[0]["seed"].is_null(), "{expr}");
    }
    let graph = source_graph("def choose(x, y) { x; }; let result = choose(theme, 7);").unwrap();
    assert!(graph[1]["seed"].is_null());
}

#[test]
fn project_experiments_report_the_included_source_and_protect_output() {
    let dir = std::env::temp_dir().join(format!("carmen-cli-experiment-{}", std::process::id()));
    fs::create_dir_all(&dir).unwrap();
    fs::write(
        dir.join("main.carmen"),
        "// 🎹\ninclude \"notes.carmen\";\n",
    )
    .unwrap();
    fs::write(
        dir.join("notes.carmen"),
        "// Part\nlet intro = 1/4 [c4, e4, ;\n",
    )
    .unwrap();
    for args in [
        &["--eval", "main.carmen", "intro"][..],
        &["--audition", "main.carmen", "intro", "preview.wav"],
    ] {
        let output = Command::new(env!("CARGO_BIN_EXE_carmen"))
            .current_dir(&dir)
            .args(args)
            .output()
            .unwrap();
        assert!(!output.status.success());
        let error = String::from_utf8(output.stderr).unwrap();
        assert!(
            error.contains("notes.carmen:2:") && error.contains("let intro ="),
            "{error}"
        );
        assert!(!dir.join("preview.wav").exists());
    }
    fs::write(dir.join("notes.carmen"), "let intro = 1/4 c4;\n").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .current_dir(&dir)
        .args(["--eval", "main.carmen", "\nmissing"])
        .output()
        .unwrap();
    assert!(!output.status.success());
    let error = String::from_utf8(output.stderr).unwrap();
    assert!(
        error.contains("<expression>:2:1") && error.contains("missing"),
        "{error}"
    );
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn categorized_function_catalog_covers_every_builtin_with_examples() {
    let categories = function_categories();
    assert_eq!(categories.len(), 12);

    let all = search_functions_in_category("", None);
    assert!(all.len() >= 180);
    assert!(include_str!("../../README.md").contains(&format!("{} built-in functions", all.len())));
    for help in &all {
        assert!(
            categories.contains(&help.category),
            "Unexpected category '{}' for {}",
            help.category,
            help.name
        );
        assert!(
            !help.example.trim().is_empty(),
            "Missing example for {}",
            help.name
        );
    }

    let catalog: serde_json::Value = serde_json::from_str(&function_catalog_json()).unwrap();
    assert_eq!(catalog["categories"].as_array().unwrap().len(), 12);
    assert_eq!(catalog["functions"].as_array().unwrap().len(), all.len());

    let output = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--functions", "forte", "--category", "Set Theory & Serial"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let stdout = String::from_utf8(output.stdout).unwrap();
    assert!(stdout.contains("[Set Theory & Serial] forte_name("));
}

#[test]
fn formatter_is_idempotent_and_preserves_comments_across_examples() {
    let examples_dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("examples");
    for entry in fs::read_dir(examples_dir).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().and_then(|e| e.to_str()) != Some("carmen") {
            continue;
        }
        let source = fs::read_to_string(&path).unwrap();
        let once = format_source(&source).unwrap_or_else(|e| panic!("{path:?}: {e}"));
        let twice = format_source(&once).unwrap_or_else(|e| panic!("{path:?}: {e}"));
        assert_eq!(once, twice, "Formatter was not idempotent on {path:?}");
        assert!(carmen_lang::parse(&once).is_ok());
    }

    let commented =
        "score \"Test\" {\n// leading comment\ntimeline {\npart \"Vln\" {1/4 [c4,e4,g4];};\n};\n};";
    let formatted = format_source(commented).unwrap();
    assert!(formatted.contains("// leading comment"));
    assert!(formatted.contains("        part \"Vln\""));
    assert!(formatted.contains("[c4, e4, g4]"));
}

#[test]
fn formatting_preserves_multiline_literals_and_indents_surrounding_code() {
    let title = "\"🎹 \\\"A\\\"  \r\n \t// { [ ,\n\n\n   /* */ B\\\\\"";
    let source = format!(
        "// \"\nscore   {title} {{\ntimeline {{\npart \"P\" {{ 1/4 c4; }};\n}};\n}}; // end\n"
    );
    let formatted = format_source(&source).unwrap();
    assert!(formatted.contains(title), "{formatted:?}");
    assert!(formatted.contains("\n    timeline {\n        part"));
    assert!(formatted.starts_with("// \"\nscore "));
    assert!(formatted.ends_with("// end\n"));
    assert_eq!(format_source(&formatted).unwrap(), formatted);
    assert_eq!(
        carmen_lang::run(&source).unwrap(),
        carmen_lang::run(&formatted).unwrap()
    );
}

#[test]
fn compact_summaries_report_exact_written_whole_notes() {
    let source = include_str!("../../examples/countercurrent.carmen");
    let result = carmen_lang::run(source).unwrap().to_string();
    assert!(result.contains("12/1 whole notes"), "{result}");
    let part = carmen_lang::run("part \"Solo\" { 1/4 c4; };")
        .unwrap()
        .to_string();
    assert!(part.contains("1/4 whole notes"), "{part}");
}

#[test]
fn cancellable_hints_use_draft_bindings_and_entry_offsets_even_before_runtime_errors() {
    let entry = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/return-project/Return.carmen");
    let included = entry
        .with_file_name("Material")
        .join("Phrases.carmen")
        .canonicalize()
        .unwrap();
    let drafts = HashMap::from([(included, "let pitches = [c4, d4];\n".to_owned())]);
    let source =
        "include \"Material/Phrases.carmen\";\nlet label = \"🎹\"; let phrase = 1/4 pitches;";
    let signal = EvaluationCancellation::default();
    let hints = |input: &str| {
        source_inlay_hints_json_cancellable(input, Some(&entry), &drafts, Some(&signal))
    };
    let expected = source_inlay_hints_json(source, Some(&entry), &drafts);
    let parsed: serde_json::Value = serde_json::from_str(&expected).unwrap();
    assert_eq!(
        parsed[0]["offset"],
        source.trim_end_matches(';').encode_utf16().count()
    );
    assert_eq!(parsed[0]["label"], ": 2 beats");
    assert_eq!(hints(&format!("{source}\nmissing;")), expected);
    assert_eq!(hints("let broken = ["), "[]");

    let expanded = ProjectSource::expand_with_drafts(&entry, source.into(), &drafts).unwrap();
    let plot = evaluate_plot_json_cancellable(&expanded.source, "pitches", Some(&signal));
    assert_eq!(plot, evaluate_plot_json("", "[c4, d4]"));
    signal.clone().cancel();
    assert_eq!(hints(source), "[]");
    let cancelled = evaluate_plot_json_cancellable(&expanded.source, "pitches", Some(&signal));
    let error: serde_json::Value = serde_json::from_str(&cancelled).unwrap();
    assert_eq!(error["ok"], false);
    assert_eq!(error["error"], "Evaluation cancelled");
}

#[test]
fn completed_values_reuse_the_same_data_plots_without_rebuilding_musical_previews() {
    let signal = EvaluationCancellation::default();
    for (expr, kind) in [
        ("[1, 2]", "numeric_vector"),
        ("[[1], [2]]", "matrix_2d"),
        ("[c4, d4]", "pitch_sequence"),
        ("{0, 1, 4, 6}", "pitch_class_set"),
        ("1/4 c4", "musical_preview"),
        ("42", "text"),
    ] {
        let value = run_cancellable(&format!("{expr};"), &signal).unwrap();
        let completed = value_plot_json(&value);
        assert_eq!(
            completed.is_none(),
            matches!(kind, "text" | "musical_preview")
        );
        for payload in [
            evaluate_plot_json("", expr),
            evaluate_plot_json_cancellable("", expr, Some(&signal)),
        ]
        .into_iter()
        .chain(completed)
        {
            let parsed: serde_json::Value = serde_json::from_str(&payload).unwrap();
            assert_eq!(parsed["kind"], kind);
            assert_eq!(parsed["display"], value.to_string());
            if kind == "pitch_class_set" {
                assert_eq!(parsed["forteName"], "4-Z15");
            }
        }
    }
    for expr in ["", "[", "missing"] {
        let preview = evaluate_plot_json_cancellable("", expr, Some(&signal));
        assert_eq!(preview, evaluate_plot_json("", expr));
        assert_eq!(
            serde_json::from_str::<serde_json::Value>(&preview).unwrap()["ok"],
            false
        );
    }
}

#[test]
fn every_catalog_example_evaluates_without_error() {
    let catalog: serde_json::Value = serde_json::from_str(&function_catalog_json()).unwrap();
    let functions = catalog["functions"].as_array().unwrap();
    assert!(functions.len() >= 180);

    let mut failures = Vec::new();
    for entry in functions {
        let name = entry["name"].as_str().unwrap();
        let example = entry["example"].as_str().unwrap();
        let result: serde_json::Value =
            serde_json::from_str(&evaluate_plot_json("", example)).unwrap();
        if result["ok"].as_bool() != Some(true) {
            failures.push(format!("`{name}`: `{example}` -> {result:?}"));
        }
    }
    assert!(
        failures.is_empty(),
        "Catalog examples failed ({}):\n{}",
        failures.len(),
        failures.join("\n")
    );
}

#[test]
fn optional_builtins_accept_keyword_arguments() {
    let calls = [
        r#"augment(1/8 [c4, e4, g4], factor=3)"#,
        r#"diminish(1/4 [c4, e4, g4], factor=2)"#,
        r#"invert_rhythm([1/8 c4, 1/8 ~, 1/4 e4], pitch=g4)"#,
        r#"make_phrase([1/8, 1/8, 1/4], [c4, e4, g4], dynamics=["mp", "mf", "f"], articulations=["staccato", [], "tenuto"])"#,
        r#"join(["p", "mp", "mf"], separator=" ")"#,
        r#"log(8, base=2)"#,
        r#"row_form([0, 1, 4, 2, 9, 5, 11, 3, 8, 10, 7, 6], "RI", transposition=5)"#,
    ];
    for expr in calls {
        let result: serde_json::Value =
            serde_json::from_str(&evaluate_plot_json("", expr)).unwrap();
        assert_eq!(
            result["ok"].as_bool(),
            Some(true),
            "Keyword call failed: `{expr}` -> {result:?}"
        );
    }
}
