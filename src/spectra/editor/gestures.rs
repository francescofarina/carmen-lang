//! Local edits splice written points. A direct use of a named, piped gesture
//! can be detached at that use; its input phrase stays a reference.

use super::{bytes, check_render, evaluate, literal, part_at, Site};
use crate::ast::{Expression, Literal, Program, SpannedExpression, SpannedStatement, Statement};
use crate::common::fraction::Fraction;
use crate::core::{MetadataValue, Part, Score};
use crate::errors::Span;
use crate::spectra::{Automation, AutomationScope, Patch};
use serde_json::{json, Value as Json};
use std::collections::BTreeSet;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::ops::Range;

const INDIRECT: &str =
    "This gesture is computed, repeated indirectly or retimed. Edit it in Source.";
const AMBIGUOUS: &str = "This player is generated or used more than once. Edit it in Source.";
const STALE: &str =
    "The source, player or gesture changed. Run the score and select the lane again.";
const POINTS: &str = "Use 1 to 1024 literal points with increasing times inside the gesture.";

#[derive(Hash)]
enum Edit {
    Add(usize),
    Points {
        list: Range<usize>,
        remove: Option<Range<usize>>,
    },
    Detach {
        identifier: Range<usize>,
        input: String,
    },
}

struct Target {
    index: Option<usize>,
    revision: String,
    edit: Result<Edit, &'static str>,
    info: Json,
}

fn location(source: &str, span: Span) -> Json {
    let range = bytes(source, 0, span);
    if range.is_empty() {
        return Json::Null;
    }
    json!({"start":source[..range.start].encode_utf16().count(),
           "length":source[range].encode_utf16().count(),"line":span.start.line})
}

fn direct_body(statements: &[SpannedStatement], span: Span) -> Option<&[SpannedStatement]> {
    for statement in statements {
        if statement.span.start.offset > span.start.offset
            || statement.span.end.offset < span.end.offset
        {
            continue;
        }
        let expr = match &statement.node {
            Statement::Expression(expr) | Statement::VariableDeclaration { value: expr, .. } => {
                expr
            }
            _ => continue,
        };
        let body = match &expr.node {
            Expression::Part { body, .. } if expr.span == span => body,
            Expression::Score { body, .. }
            | Expression::Timeline { body }
            | Expression::Movement { body, .. } => body,
            _ => continue,
        };
        if let Expression::Block { statements } = &body.node {
            if matches!(expr.node, Expression::Part { .. }) {
                return Some(statements);
            }
            if let Some(part) = direct_body(statements, span) {
                return Some(part);
            }
        }
    }
    None
}

fn unique_body<'a>(
    program: &'a Program,
    score: &Score,
    part: &Part,
) -> Option<&'a [SpannedStatement]> {
    let span = **part.source.as_ref()?;
    if score
        .timelines()
        .flat_map(|(t, _)| &t.parts)
        .filter(|p| p.source == part.source)
        .nth(1)
        .is_some()
    {
        return None;
    }
    direct_body(&program.statements, span)
}

fn plain_list<'a>(
    fields: &'a [SpannedExpression],
    parameter: &str,
) -> Option<&'a SpannedExpression> {
    let [name, list] = fields else { return None };
    if !matches!(&name.node, Expression::Literal(Literal::String(id)) if id == parameter) {
        return None;
    }
    (matches!(list.node, Expression::List { .. }) && literal(list)).then_some(list)
}

fn phrase_list<'a>(expr: &'a SpannedExpression, parameter: &str) -> Option<&'a SpannedExpression> {
    let (call, first) = match &expr.node {
        Expression::Pipe { right, .. } => (&right.node, 0),
        _ => (&expr.node, 1),
    };
    let Expression::Call {
        callee,
        args,
        kwargs,
    } = call
    else {
        return None;
    };
    if !kwargs.is_empty()
        || !matches!(&callee.node, Expression::Identifier(name) if name == "automate")
    {
        return None;
    }
    plain_list(args.get(first..)?, parameter)
}

fn edit_site(
    source: &str,
    program: &Program,
    body: &[SpannedStatement],
    lane: &Automation,
) -> Result<Edit, &'static str> {
    let points = |list: &SpannedExpression, remove: Option<Range<usize>>| {
        let list = bytes(source, 0, list.span);
        if source[list.clone()].contains("//") {
            return Err("Points contain comments. Edit them in Source to keep the comments.");
        }
        Ok(Edit::Points { list, remove })
    };
    if lane.scope == AutomationScope::Part {
        let statement = body
            .iter()
            .find(|s| s.span == lane.source)
            .ok_or(INDIRECT)?;
        let Statement::Metadata { key, value } = &statement.node else {
            return Err(INDIRECT);
        };
        let Expression::Tuple { elements } = &value.node else {
            return Err(INDIRECT);
        };
        let range = bytes(source, 0, statement.span);
        if key != "automation" || source[range.clone()].contains("//") {
            return Err(INDIRECT);
        }
        return points(
            plain_list(elements, &lane.parameter).ok_or(INDIRECT)?,
            Some(range),
        );
    }
    let mut expr = body
        .iter()
        .find_map(|s| match &s.node {
            Statement::Expression(expr) if Some(expr.span) == lane.occurrence => Some(expr),
            _ => None,
        })
        .ok_or(INDIRECT)?;
    while expr.span != lane.source {
        let Expression::Pipe { left, right } = &expr.node else {
            break;
        };
        let Expression::Call { callee, .. } = &right.node else {
            return Err(INDIRECT);
        };
        if !matches!(&callee.node, Expression::Identifier(id) if id == "transpose") {
            return Err(INDIRECT);
        }
        expr = left;
    }
    if expr.span == lane.source {
        return points(phrase_list(expr, &lane.parameter).ok_or(INDIRECT)?, None);
    }

    let Expression::Identifier(alias) = &expr.node else {
        return Err(INDIRECT);
    };
    let declaration = crate::lexer::identifier_bindings(source, alias)
        .into_iter()
        .find(|(span, _)| *span == expr.span)
        .and_then(|(_, binding)| binding)
        .ok_or(INDIRECT)?;
    let value = program
        .statements
        .iter()
        .find_map(|s| match &s.node {
            Statement::VariableDeclaration { name, value }
                if name == alias
                    && value.span == lane.source
                    && s.span.start.offset <= declaration.start.offset
                    && declaration.end.offset <= value.span.start.offset =>
            {
                Some(value)
            }
            _ => None,
        })
        .ok_or(INDIRECT)?;
    let Expression::Pipe { left, .. } = &value.node else {
        return Err(INDIRECT);
    };
    let Expression::Identifier(input) = &left.node else {
        return Err(INDIRECT);
    };
    let list = phrase_list(value, &lane.parameter).ok_or(INDIRECT)?;
    points(list, None)?;
    let bindings = crate::lexer::identifier_bindings(source, input);
    if bindings
        .iter()
        .filter(|(s, decl)| Some(*s) == *decl)
        .count()
        != 1
        || !bindings
            .iter()
            .any(|(s, decl)| *s == left.span && decl.is_some())
        || source[bytes(source, 0, expr.span)] != **alias
    {
        return Err(INDIRECT);
    }
    Ok(Edit::Detach {
        identifier: bytes(source, 0, expr.span),
        input: input.clone(),
    })
}

fn targets(
    source: &str,
    score: &Score,
    track: usize,
    site: Option<&Site>,
    parsed: &Program,
) -> Result<Vec<Target>, String> {
    let part = part_at(score, track)?;
    let mut movement = Fraction::new(0, 1);
    let mut remaining = track;
    for (timeline, _) in score.timelines() {
        if remaining < timeline.parts.len() {
            break;
        }
        remaining -= timeline.parts.len();
        movement += timeline.total_duration();
    }
    let start = movement + part.offset;
    let duration = part.automation_duration();
    let body = unique_body(parsed, score, part);
    let synth = body.and_then(|statements| {
        statements
            .iter()
            .find(|s| matches!(&s.node, Statement::Metadata { key, .. } if key == "synth"))
    });
    let locked = if body.is_none() {
        Some(AMBIGUOUS)
    } else if site.is_none() || synth.is_none() || part.soundfont().is_some() {
        Some("Use a literal Spectra instrument in this part. Computed or sampled sounds are read-only.")
    } else {
        site.and_then(|site| site.locked)
    };
    let mut identity = DefaultHasher::new();
    (source, track, site, start.to_string(), duration.to_string()).hash(&mut identity);
    let mut result = Vec::new();
    let mut push = |index: Option<usize>, edit: Result<Edit, &'static str>, mut info: Json| {
        let mut hash = identity.clone();
        (index, &edit, &info).hash(&mut hash);
        let revision = format!("local-{:016x}", hash.finish());
        info["revision"] = json!(revision);
        info["locked_reason"] = json!(edit.as_ref().err());
        info["detaches"] = json!(matches!(edit, Ok(Edit::Detach { .. })));
        result.push(Target {
            index,
            revision,
            edit,
            info,
        });
    };
    let add = match (locked, synth) {
        (None, Some(stmt)) if duration.numerator > 0 => {
            Ok(Edit::Add(bytes(source, 0, stmt.span).end))
        }
        (reason, _) => Err(reason.unwrap_or("Write some music in this player first.")),
    };
    push(
        None,
        add,
        json!({"scope":"player","origin":start.to_string(),"duration":duration.to_string(),
        "source":synth.map(|s|location(source,s.span)), "points":[]}),
    );
    for (index, (offset, lane)) in part.automation().enumerate() {
        let (scope, span) = match lane.scope {
            AutomationScope::Part => ("player", duration),
            AutomationScope::Phrase { duration } => ("phrase", duration),
        };
        let points: Vec<_> = lane
            .points
            .iter()
            .map(|(t, v)| json!({"time":t.to_string(),"value":v}))
            .collect();
        let authored_offsets = lane.authored_offsets.as_ref().map(|times| {
            debug_assert_eq!(times.len(), points.len());
            times.iter().map(ToString::to_string).collect::<Vec<_>>()
        });
        let edit = match (locked, body) {
            (None, _) if authored_offsets.is_some() => Err(INDIRECT),
            (None, Some(body)) => edit_site(source, parsed, body, lane),
            (reason, _) => Err(reason.unwrap_or(AMBIGUOUS)),
        };
        push(
            Some(index),
            edit,
            json!({"scope":scope,"origin":(start+offset).to_string(),"duration":span.to_string(),
            "parameter":lane.parameter,"points":points,"source":location(source,lane.source),
            "authored_offsets":authored_offsets,
            "occurrence":lane.occurrence.map(|s|location(source,s))}),
        );
    }
    Ok(result)
}

pub(super) fn inspect(
    source: &str,
    score: &Score,
    track: usize,
    site: Option<&Site>,
    parsed: &Program,
) -> Result<Json, String> {
    if Patch::for_part(part_at(score, track)?).is_none() {
        return Ok(Json::Null);
    }
    let mut all = targets(source, score, track, site, parsed)?.into_iter();
    let player = all.next().ok_or(STALE)?.info;
    let lanes: Vec<_> = all.map(|target| target.info).collect();
    let mut users = vec![track];
    let mut occupied = BTreeSet::new();
    if let Some(site) = site {
        for member in &site.members {
            if member.track != track {
                users.push(member.track);
                occupied.extend(&member.parameters);
            }
        }
    }
    users.sort_unstable();
    Ok(
        json!({"player":player,"lanes":lanes,"shared_tracks":users,"other_local_parameters":occupied}),
    )
}

fn read_points(request: &Json) -> Result<Vec<(Fraction, f64)>, String> {
    let points = request["points"].as_array().ok_or(POINTS)?;
    if points.len() > 1024 {
        return Err(POINTS.into());
    }
    points
        .iter()
        .map(|p| {
            let time = p["time"].as_str().ok_or(POINTS)?.parse::<Fraction>()?;
            let value = p["value"].as_f64().ok_or(POINTS)?;
            Ok((time, value))
        })
        .collect()
}

fn written(points: &[(Fraction, f64)]) -> String {
    let pairs = points
        .iter()
        .map(|(t, v)| {
            let at = if t.denominator == 1 {
                t.numerator.to_string()
            } else if t.denominator <= 128 && t.numerator <= 4 * t.denominator {
                t.to_string()
            } else {
                format!("\"{t}\"")
            };
            format!("({at}, {v})")
        })
        .collect::<Vec<_>>();
    format!("[{}]", pairs.join(", "))
}

fn remove(score: &mut Score, track: usize, parameter: &str) -> Result<(), String> {
    let part = score
        .timeline
        .iter_mut()
        .chain(score.movements.iter_mut().map(|m| &mut m.timeline))
        .flat_map(|t| &mut t.parts)
        .nth(track)
        .ok_or(STALE)?;
    let index = part.context_changes.iter().position(|c|
        matches!(&c.value, MetadataValue::Automation(a) if a.parameter == parameter && a.scope == AutomationScope::Part)
    ).ok_or(STALE)?;
    part.context_changes.remove(index);
    Ok(())
}

pub(super) fn edit(
    source: &str,
    track: usize,
    expected: &str,
    request: &Json,
) -> Result<String, String> {
    let mut original = evaluate(source)?;
    let part = part_at(&original, track)?;
    let parsed = crate::parse(source).map_err(|e| e.to_string())?;
    let site = super::site(source, &original, part, &parsed);
    let patch = Patch::for_part(part).ok_or(STALE)?;
    let modular = patch.graph.is_some();
    let parameter = request["parameter"].as_str().ok_or(POINTS)?;
    let (min, max, _) = patch.control(parameter).ok_or("Unknown gesture control.")?;
    let target = targets(source, &original, track, site.as_ref(), &parsed)?
        .into_iter()
        .find(|target| target.revision == expected)
        .ok_or(STALE)?;
    let points = read_points(request)?;
    if points.windows(2).any(|w| w[0].0 >= w[1].0)
        || points.iter().any(|(_, v)| !(min..=max).contains(v))
    {
        return Err(POINTS.into());
    }
    if let Some(index) = target.index {
        let (_, lane) = part.automation().nth(index).ok_or(STALE)?;
        if lane.parameter != parameter {
            return Err(STALE.into());
        }
    } else if points.is_empty()
        || part
            .automation()
            .any(|(_, lane)| lane.parameter == parameter)
    {
        return Err("Choose an unused player parameter or edit its existing lane.".into());
    }
    let mut edited = source.to_owned();
    let list = written(&points);
    match target.edit? {
        Edit::Add(at) => {
            let line = source[..at].rsplit('\n').next().unwrap_or_default();
            let indent: String = line.chars().take_while(|c| c.is_whitespace()).collect();
            let newline = if source.contains("\r\n") {
                "\r\n"
            } else {
                "\n"
            };
            edited.insert_str(
                at,
                &format!("{newline}{indent}@automation (\"{parameter}\", {list});"),
            );
        }
        Edit::Points {
            remove: Some(range),
            ..
        } if points.is_empty() => edited.replace_range(range, ""),
        _ if points.is_empty() => {
            return Err("Remove the phrase wrapper in Source to delete its last point.".into())
        }
        Edit::Points { list: range, .. } => edited.replace_range(range, &list),
        Edit::Detach { identifier, input } => edited.replace_range(
            identifier,
            &format!("{input} |> automate(\"{parameter}\", {list})"),
        ),
    }
    let mut checked = evaluate(&edited)?;
    check_render(&checked, modular)?;
    if points.is_empty() {
        remove(&mut original, track, parameter)?;
    } else if let Some(index) = target.index {
        let part = original
            .timeline
            .iter_mut()
            .chain(original.movements.iter_mut().map(|m| &mut m.timeline))
            .flat_map(|t| &mut t.parts)
            .nth(track)
            .ok_or(STALE)?;
        let mut changes = part
            .context_changes
            .iter_mut()
            .chain(
                part.staves
                    .iter_mut()
                    .flat_map(|staff| &mut staff.context_changes),
            )
            .filter_map(|c| match &mut c.value {
                MetadataValue::Automation(a) => Some(a),
                _ => None,
            });
        let gesture = changes.nth(index).ok_or(STALE)?;
        debug_assert_eq!(gesture.parameter, parameter);
        debug_assert!(!points.is_empty() && points.len() <= 1024);
        gesture.points = points.into();
    } else {
        if !part_at(&checked, track)?
            .automation()
            .any(|(_, a)| a.parameter == parameter && a.points.as_ref() == points)
        {
            return Err(STALE.into());
        }
        remove(&mut checked, track, parameter)?;
    }
    if original != checked {
        return Err(
            "The edit would change music outside this gesture. Edit the expression in Source."
                .into(),
        );
    }
    Ok(edited)
}
