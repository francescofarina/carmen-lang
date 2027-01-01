use carmen_lang::exporter::{lilypond::LilyPondExporter, musicxml::MusicXmlExporter, Exporter};
use carmen_lang::interpreter::Value;

#[test]
fn example_scores_show_their_gestures_without_a_print_override() {
    for (source, marks) in [
        (
            include_str!("../examples/spectra-drive4x.carmen"),
            [("8 ×", 1), ("100%", 1)],
        ),
        (
            include_str!("../examples/independent-gestures.carmen"),
            [("veiled", 2), ("bloom", 2)],
        ),
        (
            include_str!("../examples/tide-lines.carmen"),
            [("450 Hz", 1), ("3600 Hz", 1)],
        ),
    ] {
        let Value::Score(score) = carmen_lang::run(source).unwrap() else {
            panic!("expected a score")
        };
        let mut xml = Vec::new();
        let mut ly = Vec::new();
        MusicXmlExporter.export(&score, &mut xml).unwrap();
        LilyPondExporter {}.export(&score, &mut ly).unwrap();
        let xml = roxmltree::Document::parse(std::str::from_utf8(&xml).unwrap()).unwrap();
        let ly = std::str::from_utf8(&ly).unwrap();
        for (mark, count) in marks {
            let words = xml
                .descendants()
                .filter(|node| node.has_tag_name("words"))
                .filter_map(|node| node.text());
            assert_eq!(
                words.filter(|word| word.contains(mark)).count(),
                count,
                "{mark}"
            );
            assert_eq!(ly.matches(&format!("\"{mark}\"")).count(), count, "{mark}");
        }
    }
}
