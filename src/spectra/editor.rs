//! Source edits never reconstruct a score from its evaluated notes. Resolve one
//! authored part (or the shared top-level literal it names), then splice it.

use super::Patch;
use crate::ast::{Expression, Literal, Program, SpannedExpression, Statement, UnaryOp};
use crate::core::{MetadataKey, MetadataValue, Part, Score, SynthSettings};
use crate::errors::Span;
use crate::performance::{audition_score, Performance};
use serde_json::json;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::ops::Range;

mod bindings;
mod gestures;

const UNEDITABLE: &str =
    "This sound is computed, shared indirectly, commented or sampled. Edit it in source.";

fn revision(source: &str, track: usize, site: Option<&Site>) -> String {
    let mut hash = DefaultHasher::new();
    // Re-evaluation can select a different part or turn a local target into
    // a shared one without a single character of the document changing.
    (source, track, site).hash(&mut hash);
    format!("{:016x}", hash.finish())
}

fn literal(value: &SpannedExpression) -> bool {
    match &value.node {
        Expression::List { elements } | Expression::Tuple { elements } => {
            elements.iter().all(literal)
        }
        Expression::Literal(Literal::Number(_) | Literal::Duration { .. } | Literal::String(_)) => {
            true
        }
        Expression::Unary {
            operator: UnaryOp::Minus,
            operand,
        } => {
            matches!(operand.node, Expression::Literal(Literal::Number(_)))
        }
        Expression::Call {
            callee,
            args,
            kwargs,
        } => {
            matches!(&callee.node, Expression::Identifier(id) if id == "spectra")
                && args.is_empty()
                && kwargs.iter().any(|(key, _)| key == "harmonics")
                && kwargs.iter().all(|(_, v)| literal(v))
        }
        _ => false,
    }
}

fn bytes(source: &str, base: usize, span: Span) -> Range<usize> {
    let at = |offset| {
        source
            .char_indices()
            .nth(base + offset)
            .map_or(source.len(), |(i, _)| i)
    };
    at(span.start.offset)..at(span.end.offset)
}

#[derive(Hash)]
struct Site {
    range: Range<usize>,
    name: String,
    statement: bool,
    remove: Option<Range<usize>>,
    members: Vec<bindings::Member>,
    locked: Option<&'static str>,
}

fn site(source: &str, score: &Score, part: &Part, parsed: &Program) -> Option<Site> {
    let span = **part.source.as_ref()?;
    if part.soundfont().is_some() {
        return None;
    }
    let base = span.start.offset;
    let text = source.get(bytes(source, 0, span))?;
    let program = crate::parse(&format!("{text};")).ok()?;
    let Statement::Expression(expr) = &program.statements.first()?.node else {
        return None;
    };
    let Expression::Part { body, .. } = &expr.node else {
        return None;
    };
    let Expression::Block { statements } = &body.node else {
        return None;
    };
    let mut synth = None;
    let mut harmonics = None;
    for stmt in statements {
        if let Statement::Metadata { key, value } = &stmt.node {
            match key.as_str() {
                "synth" if synth.is_none() => synth = Some(value),
                "harmonics" if harmonics.is_none() && literal(value) => {
                    harmonics = Some(bytes(source, base, stmt.span));
                }
                "synth" | "harmonics" => return None,
                _ => {}
            }
        }
    }
    // A function or an inner scope may also have yielded a context change.
    let evaluated = part
        .context_changes
        .iter()
        .filter(|c| matches!(c.key, MetadataKey::Harmonics | MetadataKey::Synth))
        .count();
    if evaluated != usize::from(synth.is_some()) + usize::from(harmonics.is_some()) {
        return None;
    }
    let mut name = String::new();
    let mut members = Vec::new();
    let mut locked = None;
    let range = match synth {
        Some(value) if literal(value) => bytes(source, base, value.span),
        Some(value) => {
            let Expression::Identifier(_) = &value.node else {
                return None;
            };
            // A named legacy envelope can be paired with different initial spectra.
            Patch::for_part(part)?;
            let shared = bindings::shared(parsed, score, span)?;
            name = shared.name;
            members = shared.members;
            locked = shared.locked;
            bytes(source, 0, shared.value)
        }
        None => harmonics.take().unwrap_or_else(|| {
            let start = bytes(source, base, body.span).start + 1;
            start..start
        }),
    };
    // Named instruments explicitly edit every use. A local gesture must not
    // affect another track, including a concatenation starting with this part.
    if name.is_empty()
        && score
            .timelines()
            .flat_map(|(t, _)| &t.parts)
            .filter(|p| p.source == part.source)
            .nth(1)
            .is_some()
    {
        return None;
    }
    if std::iter::once(&range)
        .chain(&harmonics)
        .any(|r| source.get(r.clone()).is_none_or(|text| text.contains("//")))
    {
        return None;
    }
    Some(Site {
        range,
        name,
        statement: synth.is_none(),
        remove: harmonics,
        members,
        locked,
    })
}

fn part_at(score: &Score, track: usize) -> Result<&Part, String> {
    score
        .timelines()
        .flat_map(|(t, _)| &t.parts)
        .nth(track)
        .ok_or_else(|| "Choose a track from the current score".into())
}

/// Inspect the same expanded source and traced score used by Studio. The range
/// is in UTF-16 code units. A default patch is a proposal, not a sampled preset.
pub fn inspect_json(source: &str, score: &Score, track: usize) -> Result<String, String> {
    let part = part_at(score, track)?;
    let (kind, patch) = if let Some(patch) = Patch::for_part(part) {
        ("spectra", patch.json())
    } else if let Some(patch) = crate::audio::legacy_patch(part, track)? {
        let kind = if crate::audio::needs_legacy_replacement(part) {
            "legacyApproximation"
        } else {
            "legacy"
        };
        (kind, patch.json())
    } else {
        (
            "default",
            Patch::new(
                vec![1.0, 0.3, 0.12],
                SynthSettings {
                    attack_ms: 8.0,
                    decay_ms: 120.0,
                    sustain: 0.65,
                    release_ms: 40.0,
                    target: vec![1.0, 0.06],
                    lowpass_hz: 3200.0,
                },
            )?
            .json(),
        )
    };
    let kind = if part.soundfont().is_some() {
        "soundfont"
    } else {
        kind
    };
    let parsed = crate::parse(source).map_err(|e| e.to_string())?;
    let site = site(source, score, part, &parsed);
    let lock = site.as_ref().map_or(Some(UNEDITABLE), |s| s.locked);
    let (start, length, name) = site.as_ref().map_or((0, 0, ""), |s| {
        (
            source[..s.range.start].encode_utf16().count(),
            source[s.range.clone()].encode_utf16().count(),
            s.name.as_str(),
        )
    });
    let local = gestures::inspect(source, score, track, site.as_ref(), &parsed)?;
    Ok(
        json!({"kind":kind,"patch":patch,"editable":lock.is_none(),"locked_reason":lock,"name":name,
        "start":start,"length":length,"revision":revision(source, track, site.as_ref()),"local":local})
        .to_string(),
    )
}

fn evaluate(source: &str) -> Result<Score, String> {
    let value = crate::run_with_source_trace(source).map_err(|e| e.to_string())?;
    audition_score(&value).ok_or_else(|| "Expected a playable score".into())
}

/// Return a complete replacement for one standalone source document. The
/// caller must still check that its live document has not changed before Undo.
/// Set `replace_legacy: true` only after the user accepts an approximate conversion.
/// A `{"local":{"parameter":...,"points":[...]}}` request uses a local target's
/// revision, never the shared patch revision. Point times are local fractions.
pub fn edit_json(
    source: &str,
    track: usize,
    expected: &str,
    patch_json: &str,
) -> Result<String, String> {
    let request: serde_json::Value = serde_json::from_str(patch_json).map_err(|e| e.to_string())?;
    if let Some(local) = request.get("local") {
        if request.as_object().is_none_or(|fields| fields.len() != 1) {
            return Err("Choose a local gesture or a shared patch, not both.".into());
        }
        return gestures::edit(source, track, expected, local);
    }
    let patch = Patch::from_payload(&request)?;
    let mut score = evaluate(source)?;
    let part = part_at(&score, track)?;
    let parsed = crate::parse(source).map_err(|e| e.to_string())?;
    let site = site(source, &score, part, &parsed).ok_or(UNEDITABLE)?;
    if let Some(reason) = site.locked {
        return Err(reason.into());
    }
    if expected != revision(source, track, Some(&site)) {
        return Err("The score, track or instrument changed. Inspect the instrument again.".into());
    }
    if crate::audio::needs_legacy_replacement(part) && request["replace_legacy"] != true {
        return Err("Replacing a program-dependent sound with Spectra may change its tone and loudness. Confirm the replacement first.".into());
    }
    let mut replacement = patch.source();
    let prefix = &source[..site.range.start];
    let indent: String = prefix
        .rsplit('\n')
        .next()
        .unwrap_or("")
        .chars()
        .take_while(|c| c.is_whitespace())
        .collect();
    let insert_line = site.range.is_empty() && source[site.range.start..].starts_with('\n');
    if replacement.contains('\n') {
        let extra = if insert_line { "    " } else { "" };
        replacement = replacement.replace('\n', &format!("\n{indent}{extra}"));
    }
    if site.statement {
        replacement = format!("@synth {replacement};");
        if site.range.is_empty() {
            replacement = if insert_line {
                format!("\n{indent}    {replacement}")
            } else {
                format!(" {replacement} ")
            };
        }
    }
    let mut edits = vec![(site.range, replacement)];
    if let Some(range) = site.remove {
        edits.push((range, String::new()));
    }
    edits.sort_by_key(|(range, _)| std::cmp::Reverse(range.start));
    let mut edited = source.to_string();
    for (range, text) in edits {
        edited.replace_range(range, &text);
    }
    let mut checked = evaluate(&edited)?;
    if site.name.is_empty() && other_parts(&score, track).ne(other_parts(&checked, track)) {
        return Err(
            "This edit would change another part. Use a named instrument or edit the source."
                .into(),
        );
    }
    if Patch::for_part(part_at(&checked, track)?) != Some(&patch) {
        return Err("The edit did not produce the requested instrument on this track".into());
    }
    check_render(&checked, patch.graph.is_some())?;
    if !site.name.is_empty() {
        verify_members(&mut score, &mut checked, &site.members, &patch)?;
    }
    Ok(edited)
}

fn verify_members(
    before: &mut Score,
    after: &mut Score,
    members: &[bindings::Member],
    requested: &Patch,
) -> Result<(), String> {
    fn tracks(score: &mut Score) -> impl Iterator<Item = &mut Part> {
        score
            .timeline
            .iter_mut()
            .chain(score.movements.iter_mut().map(|m| &mut m.timeline))
            .flat_map(|t| &mut t.parts)
    }
    let mut expected = members.iter().peekable();
    for (track, (old, new)) in tracks(before).zip(tracks(after)).enumerate() {
        if expected.next_if(|member| member.track == track).is_none() {
            continue;
        }
        if Patch::for_part(new) != Some(requested) {
            return Err(bindings::INDIRECT.into());
        }
        for part in [old, new] {
            part.context_changes
                .retain(|c| !matches!(c.value, MetadataValue::Spectra(_)));
        }
    }
    if members.is_empty() || expected.next().is_some() || before != after {
        return Err("This edit would change music outside the identified instrument uses. Edit its definition in Source.".into());
    }
    Ok(())
}

fn check_render(checked: &Score, check_modular: bool) -> Result<(), String> {
    let performance = Performance::from_score(checked).map_err(|e| e.to_string())?;
    if check_modular && performance.length.numerator > 0 {
        // A valid graph can still exceed the voice budget on a chord. Check
        // all modular parts before committing a shared edit, without opening banks.
        let modular: Vec<_> = checked
            .timelines()
            .flat_map(|(t, _)| &t.parts)
            .map(|part| {
                part.soundfont().is_none()
                    && Patch::for_part(part).is_some_and(|p| p.graph.is_some())
            })
            .collect();
        crate::audio::AudioRender::new(
            checked,
            &performance,
            0.0..performance.length.to_f64(),
            |i| modular[i],
        )
        .map_err(|e| e.source.to_string())?;
    }
    Ok(())
}

fn other_parts(score: &Score, track: usize) -> impl Iterator<Item = (usize, &Part)> {
    score
        .timelines()
        .enumerate()
        .flat_map(|(movement, (timeline, _))| {
            timeline.parts.iter().map(move |part| (movement, part))
        })
        .enumerate()
        .filter_map(move |(i, part)| (i != track).then_some(part))
}
