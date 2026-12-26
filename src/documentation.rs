//! Markdown rendering for the offline Studio manuals.

use pulldown_cmark::{html, Event, Options, Parser, Tag, TagEnd};

/// Render a bundled manual with stable section anchors and links to repository examples.
pub fn render_manual(markdown: &str) -> String {
    let mut events: Vec<_> = Parser::new_ext(markdown, Options::ENABLE_TABLES).collect();
    for index in 0..events.len() {
        if matches!(events[index], Event::Start(Tag::Heading { .. })) {
            let title: String = events[index + 1..]
                .iter()
                .take_while(|event| !matches!(event, Event::End(TagEnd::Heading(_))))
                .filter_map(|event| match event {
                    Event::Text(text) | Event::Code(text) => Some(text.as_ref()),
                    _ => None,
                })
                .collect();
            let id = title
                .to_lowercase()
                .chars()
                .filter(|character| {
                    character.is_alphanumeric() || character.is_whitespace() || *character == '-'
                })
                .collect::<String>()
                .split_whitespace()
                .collect::<Vec<_>>()
                .join("-");
            if let Event::Start(Tag::Heading { id: heading_id, .. }) = &mut events[index] {
                *heading_id = Some(id.into());
            }
        }
        if let Event::Start(Tag::Link { dest_url, .. }) = &mut events[index] {
            if let Some(path) = dest_url.strip_prefix("../") {
                *dest_url =
                    format!("https://github.com/francescofarina/carmen-lang/blob/main/{path}")
                        .into();
            }
        }
    }
    let mut result = String::new();
    html::push_html(&mut result, events.into_iter());
    result
}

#[cfg(test)]
mod tests {
    use super::render_manual;

    #[test]
    fn offline_manuals_keep_sections_and_links() {
        let language = render_manual(include_str!("../docs/language_manual.md"));
        assert!(language.contains("id=\"editor-integration\""));
        assert!(language.contains("id=\"exporting-scores\""));
        assert!(language.contains(
            "https://github.com/francescofarina/carmen-lang/blob/main/tests/fixtures/workspace/pitch-study.carmen"
        ));
        let studio = render_manual(include_str!("../docs/studio_guide.md"));
        assert!(studio.contains("href=\"language_manual.md#exporting-scores\""));
        assert!(studio.contains("href=\"studio_first_piece.md\""));
    }
}
