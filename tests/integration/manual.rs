use carmen_lang::{
    exporter::{lilypond::LilyPondExporter, Exporter},
    interpreter::Value,
    run,
};

#[test]
fn language_manual_examples_run() {
    let manual = include_str!("../../docs/language_manual.md");
    let mut lines = manual.lines().enumerate();
    let mut checked = 0;
    while let Some((index, line)) = lines.next() {
        let export = match line.trim() {
            "```carmen" => false,
            "```carmen export" => true,
            _ => continue,
        };
        let mut source = String::new();
        for (_, line) in lines.by_ref().take_while(|(_, line)| line.trim() != "```") {
            source.push_str(line);
            source.push('\n');
        }
        let value =
            run(&source).unwrap_or_else(|error| panic!("Manual line {}: {error}", index + 1));
        if export {
            let Value::Score(score) = value else {
                panic!("Expected a score at manual line {}", index + 1);
            };
            LilyPondExporter {}.export(&score, &mut Vec::new()).unwrap();
        }
        checked += 1;
    }
    assert!(checked > 0);
}
