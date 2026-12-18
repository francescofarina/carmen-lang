use carmen_lang::editor::{evaluate_plot_json, format_source, function_catalog_json};
use carmen_lang::interpreter::builtins::{function_categories, search_functions_in_category};
use std::fs;
use std::path::PathBuf;
use std::process::Command;

#[test]
fn categorized_function_catalog_covers_every_builtin_with_examples() {
    let categories = function_categories();
    assert_eq!(categories.len(), 12);

    let all = search_functions_in_category("", None);
    assert!(all.len() >= 180);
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
