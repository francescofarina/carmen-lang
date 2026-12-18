use super::phrases::flatten_events;
use super::sequence::integer;
use super::study::playable_pitch;
use super::tonality::find_scale;
use super::{BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{Duration, EventContent, MusicalEvent, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(
        Box::new(CounterpointSpecies),
        "cantus, species, low, high, max_leap=7, above=true, scale_name=\"major\"",
        "Generate Fuxian species counterpoint (species 1-5) against a cantus firmus as a timed phrase.",
    );
}

struct CounterpointSpecies;

impl BuiltinFunction for CounterpointSpecies {
    fn name(&self) -> &'static str {
        "counterpoint_species"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        let [cantus_val, Value::Number(species_num), low_val, high_val] = args else {
            return Err(invalid(
                "Use counterpoint_species(cantus, species, low, high, max_leap=7, above=true, scale_name=\"major\")",
            ));
        };
        let species = integer(*species_num, "Species", *span)?;
        if !(1..=5).contains(&species) {
            return Err(invalid("Counterpoint species must be 1, 2, 3, 4, or 5"));
        }
        let low = playable_pitch(low_val)
            .ok_or_else(|| invalid("low must be a playable twelve-tone pitch"))?;
        let high = playable_pitch(high_val)
            .ok_or_else(|| invalid("high must be a playable twelve-tone pitch"))?;
        let lo_midi = low.to_midi();
        let hi_midi = high.to_midi();
        if lo_midi > hi_midi {
            return Err(invalid("Counterpoint range low cannot exceed high"));
        }

        let mut max_leap = 7i32;
        let mut above = true;
        let mut scale_name = "major".to_string();
        for (k, v) in kwargs {
            match (k.as_str(), v) {
                ("max_leap", Value::Number(n)) => {
                    max_leap = integer(*n, "Maximum leap", *span)?;
                    if !(1..=16).contains(&max_leap) {
                        return Err(invalid("max_leap must be between 1 and 16"));
                    }
                }
                ("above", Value::Boolean(b)) => above = *b,
                ("scale_name", Value::String(s)) => scale_name = s.clone(),
                _ => return Err(invalid(
                    "counterpoint_species accepts max_leap=1..16, above=bool, scale_name=string",
                )),
            }
        }

        let cantus = extract_cantus(cantus_val, *span)?;
        if cantus.len() < 2 || cantus.len() > 64 {
            return Err(invalid("Cantus firmus must have 2 to 64 notes"));
        }
        let scale_intervals = find_scale(&scale_name)
            .ok_or_else(|| invalid(&format!("Unknown scale '{scale_name}'")))?;
        let tonic_pc = cantus[0].0.pitch_class.0;
        let mut scale_pcs = [false; 12];
        for &iv in scale_intervals {
            scale_pcs[((tonic_pc + iv) % 12) as usize] = true;
        }
        // Allow raised leading tone for cadence in minor-type scales
        let leading_pc = (tonic_pc + 11) % 12;

        let events = solve_species(
            &cantus, species, lo_midi, hi_midi, max_leap, above, &scale_pcs, leading_pc, *span,
        )?;
        Ok(Value::List(
            events.into_iter().map(Value::MusicalEvent).collect(),
        ))
    }
}

fn extract_cantus(val: &Value, span: Span) -> Result<Vec<(Pitch, Duration)>> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    match val {
        Value::List(items)
            if !items.is_empty() && items.iter().all(|v| matches!(v, Value::Pitch(_))) =>
        {
            items
                .iter()
                .map(|v| {
                    let p = playable_pitch(v)
                        .ok_or_else(|| invalid("Cantus pitches must be 12-TET playable pitches"))?;
                    Ok((p, Duration::whole()))
                })
                .collect()
        }
        Value::List(_) | Value::MusicalEvent(_) => {
            let events = flatten_events(val, span)?;
            let mut out = Vec::with_capacity(events.len());
            for ev in events {
                match ev.content {
                    EventContent::Note(p) => {
                        let p = playable_pitch(&Value::Pitch(p)).ok_or_else(|| {
                            invalid("Cantus pitches must be 12-TET playable pitches")
                        })?;
                        out.push((p, ev.duration));
                    }
                    _ => {
                        return Err(invalid(
                            "Cantus phrase must contain single notes without rests or chords",
                        ))
                    }
                }
            }
            Ok(out)
        }
        _ => Err(invalid(
            "Cantus must be a list of pitches or a monophonic phrase",
        )),
    }
}

fn is_consonant_interval(semitones: i32, allow_unison: bool) -> bool {
    let abs_iv = semitones.abs();
    let ic = abs_iv % 12;
    if abs_iv == 0 {
        allow_unison
    } else {
        matches!(ic, 0 | 3 | 4 | 7 | 8 | 9)
    }
}

fn is_perfect_interval(semitones: i32) -> bool {
    matches!(semitones.abs() % 12, 0 | 7)
}

fn is_in_scale(midi: u8, scale_pcs: &[bool; 12], allow_leading: bool, leading_pc: u8) -> bool {
    let pc = (midi % 12) as usize;
    scale_pcs[pc] || (allow_leading && pc as u8 == leading_pc)
}

#[derive(Clone)]
struct BarState {
    notes: Vec<(u8, Fraction)>, // midi + duration
    first_midi: u8,
    last_midi: u8,
    cost: i64,
    prev_idx: Option<usize>,
}

#[allow(clippy::too_many_arguments)]
fn solve_species(
    cantus: &[(Pitch, Duration)],
    species: i32,
    lo_midi: u8,
    hi_midi: u8,
    max_leap: i32,
    above: bool,
    scale_pcs: &[bool; 12],
    leading_pc: u8,
    span: Span,
) -> Result<Vec<MusicalEvent>> {
    const BEAM: usize = 64;
    let n_bars = cantus.len();
    let mut layers: Vec<Vec<BarState>> = Vec::with_capacity(n_bars);

    for (bar_idx, (c_pitch, c_dur)) in cantus.iter().enumerate() {
        let c_midi = i32::from(c_pitch.to_midi());
        let is_first = bar_idx == 0;
        let is_last = bar_idx + 1 == n_bars;
        let is_penultimate = bar_idx + 2 == n_bars;
        let allow_leading = is_penultimate;

        let valid_note = |m: u8, strong: bool, allow_unison: bool| -> bool {
            if !(lo_midi..=hi_midi).contains(&m) {
                return false;
            }
            if !is_in_scale(m, scale_pcs, allow_leading, leading_pc) {
                return false;
            }
            let diff = i32::from(m) - c_midi;
            if above && diff < 0 {
                return false;
            }
            if !above && diff > 0 {
                return false;
            }
            if strong {
                is_consonant_interval(diff, allow_unison)
            } else {
                true
            }
        };

        let bar_mode = if is_last {
            1
        } else {
            match species {
                1..=4 => species,
                _ => match bar_idx % 3 {
                    0 => 2,
                    1 => 4,
                    _ => 3,
                },
            }
        };

        let half = (c_dur.fraction / Fraction::new(2, 1)).checked(span)?;
        let qtr = (c_dur.fraction / Fraction::new(4, 1)).checked(span)?;
        let candidates_for_bar = |prev_state: Option<&BarState>| -> Vec<BarState> {
            let mut out = Vec::new();
            let prev_end = prev_state.map(|s| s.last_midi);
            let prev_strong = prev_state.map(|s| s.first_midi);
            let prev_cantus = if bar_idx > 0 {
                Some(i32::from(cantus[bar_idx - 1].0.to_midi()))
            } else {
                None
            };

            let check_strong_transition = |m1: u8| -> Option<i64> {
                if let (Some(pe), Some(ps), Some(pc)) = (prev_end, prev_strong, prev_cantus) {
                    let leap = i32::from(m1) - i32::from(pe);
                    if leap.abs() > max_leap {
                        return None;
                    }
                    // No parallel 5ths/8ves from previous bar's strong beat OR previous note
                    let iv_prev_end = i32::from(pe) - pc;
                    let iv_prev_strong = i32::from(ps) - pc;
                    let iv_curr = i32::from(m1) - c_midi;
                    let c_dir = (c_midi - pc).signum();
                    let v_dir_end = leap.signum();
                    if is_perfect_interval(iv_curr) && v_dir_end != 0 && c_dir == v_dir_end {
                        if iv_prev_end.abs() % 12 == iv_curr.abs() % 12 {
                            return None;
                        }
                        if leap.abs() > 2 && !is_first {
                            // Direct/hidden perfect interval by leap in similar motion
                            return None;
                        }
                    }
                    if is_perfect_interval(iv_curr)
                        && iv_prev_strong.abs() % 12 == iv_curr.abs() % 12
                        && (i32::from(m1) - i32::from(ps)).signum() == c_dir
                        && c_dir != 0
                    {
                        return None;
                    }
                    // Prefer contrary motion and small steps
                    let contrary_bonus = if c_dir != 0 && v_dir_end == -c_dir {
                        0
                    } else {
                        4
                    };
                    let step_cost = i64::from(leap.abs()) * 2 + if leap == 0 { 3 } else { 0 };
                    Some(contrary_bonus + step_cost)
                } else {
                    // First bar: prefer P1, P5, or P8
                    let iv = (i32::from(m1) - c_midi).abs() % 12;
                    if matches!(iv, 0 | 7) {
                        Some(0)
                    } else {
                        None
                    }
                }
            };

            let end_bonus = |m: u8| -> i64 {
                if is_last {
                    let iv = (i32::from(m) - c_midi).abs() % 12;
                    if iv == 0 {
                        0
                    } else {
                        10_000
                    }
                } else if is_penultimate {
                    let iv = (i32::from(m) - c_midi).abs();
                    if (above && iv % 12 == 9) || (!above && iv % 12 == 3) {
                        0
                    } else {
                        8
                    }
                } else {
                    0
                }
            };

            match bar_mode {
                1 => {
                    for m in lo_midi..=hi_midi {
                        if !valid_note(m, true, is_first || is_last) {
                            continue;
                        }
                        if is_last && (i32::from(m) - c_midi).abs() % 12 != 0 {
                            continue;
                        }
                        let Some(trans_cost) = check_strong_transition(m) else {
                            continue;
                        };
                        out.push(BarState {
                            notes: vec![(m, c_dur.fraction)],
                            first_midi: m,
                            last_midi: m,
                            cost: trans_cost + end_bonus(m),
                            prev_idx: None,
                        });
                    }
                }
                2 => {
                    for m1 in lo_midi..=hi_midi {
                        if !valid_note(m1, true, is_first) {
                            continue;
                        }
                        let Some(trans_cost) = check_strong_transition(m1) else {
                            continue;
                        };
                        for m2 in lo_midi..=hi_midi {
                            if !is_in_scale(m2, scale_pcs, allow_leading, leading_pc) {
                                continue;
                            }
                            if above && i32::from(m2) < c_midi {
                                continue;
                            }
                            if !above && i32::from(m2) > c_midi {
                                continue;
                            }
                            let step12 = (i32::from(m2) - i32::from(m1)).abs();
                            if step12 == 0 || step12 > max_leap {
                                continue;
                            }
                            let cons2 = is_consonant_interval(i32::from(m2) - c_midi, false);
                            // Dissonance on weak beat allowed if stepwise passing/neighbor
                            if !cons2 && step12 > 2 {
                                continue;
                            }
                            let weak_cost =
                                if cons2 { 1 } else { 2 } + i64::from(step12) + end_bonus(m2);
                            out.push(BarState {
                                notes: vec![(m1, half), (m2, half)],
                                first_midi: m1,
                                last_midi: m2,
                                cost: trans_cost + weak_cost,
                                prev_idx: None,
                            });
                        }
                    }
                }
                3 => {
                    for m1 in lo_midi..=hi_midi {
                        if !valid_note(m1, true, is_first) {
                            continue;
                        }
                        let Some(trans_cost) = check_strong_transition(m1) else {
                            continue;
                        };
                        // Build smooth stepwise/consonant 4-note figures from m1
                        let scale_list: Vec<u8> = (lo_midi..=hi_midi)
                            .filter(|&m| {
                                is_in_scale(m, scale_pcs, allow_leading, leading_pc)
                                    && ((above && i32::from(m) >= c_midi)
                                        || (!above && i32::from(m) <= c_midi))
                            })
                            .collect();
                        let Some(pos1) = scale_list.iter().position(|&m| m == m1) else {
                            continue;
                        };
                        for &d2 in &[-2isize, -1, 1, 2] {
                            let Some(pos2) = pos1
                                .checked_add_signed(d2)
                                .filter(|&p| p < scale_list.len())
                            else {
                                continue;
                            };
                            let m2 = scale_list[pos2];
                            for &d3 in &[-1isize, 1, 2] {
                                let Some(pos3) = pos2
                                    .checked_add_signed(d3)
                                    .filter(|&p| p < scale_list.len())
                                else {
                                    continue;
                                };
                                let m3 = scale_list[pos3];
                                for &d4 in &[-1isize, 1] {
                                    let Some(pos4) = pos3
                                        .checked_add_signed(d4)
                                        .filter(|&p| p < scale_list.len())
                                    else {
                                        continue;
                                    };
                                    let m4 = scale_list[pos4];
                                    if m2 == m1 || m3 == m2 || m4 == m3 {
                                        continue;
                                    }
                                    // Beat 3 should be consonant or passing
                                    let cons3 =
                                        is_consonant_interval(i32::from(m3) - c_midi, false);
                                    let cost3 = if cons3 { 0 } else { 3 };
                                    out.push(BarState {
                                        notes: vec![(m1, qtr), (m2, qtr), (m3, qtr), (m4, qtr)],
                                        first_midi: m1,
                                        last_midi: m4,
                                        cost: trans_cost + cost3 + end_bonus(m4),
                                        prev_idx: None,
                                    });
                                }
                            }
                        }
                    }
                }
                4 => {
                    // Species 4: Suspension (if prev_end creates a 7-6, 4-3, 9-8 above or 2-3 below) or consonant 2:1
                    if let Some(pe) = prev_end {
                        let iv_held = (i32::from(pe) - c_midi).abs() % 12;
                        let is_valid_susp = if above {
                            matches!(iv_held, 1 | 2 | 5 | 6 | 10 | 11) // 9th/2nd, 4th, 7th
                        } else {
                            matches!(iv_held, 1 | 2 | 5 | 6)
                        };
                        if is_valid_susp && valid_note(pe, false, false) {
                            // Resolve down by step (1 or 2 semitones)
                            for step_down in [1i32, 2] {
                                let res = i32::from(pe) - step_down;
                                if let Ok(res_u8) = u8::try_from(res) {
                                    if valid_note(res_u8, true, false) {
                                        // Emit resolved syncopation (strong beat held = tied from previous half, plus resolution)
                                        out.push(BarState {
                                            notes: vec![(pe, half), (res_u8, half)],
                                            first_midi: pe,
                                            last_midi: res_u8,
                                            cost: end_bonus(res_u8),
                                            prev_idx: None,
                                        });
                                    }
                                }
                            }
                        }
                    }
                    // Also allow consonant 2:1 fallback so species 4 never gets stuck
                    for m1 in lo_midi..=hi_midi {
                        if !valid_note(m1, true, is_first) {
                            continue;
                        }
                        let Some(trans_cost) = check_strong_transition(m1) else {
                            continue;
                        };
                        for m2 in lo_midi..=hi_midi {
                            if !valid_note(m2, true, false) || m2 == m1 {
                                continue;
                            }
                            if (i32::from(m2) - i32::from(m1)).abs() > max_leap {
                                continue;
                            }
                            out.push(BarState {
                                notes: vec![(m1, half), (m2, half)],
                                first_midi: m1,
                                last_midi: m2,
                                cost: trans_cost + 5 + end_bonus(m2),
                                prev_idx: None,
                            });
                        }
                    }
                }
                _ => unreachable!(),
            }

            out.sort_by_key(|s| s.cost);
            out.truncate(BEAM);
            out
        };

        let mut next_layer: Vec<BarState> = Vec::new();
        if bar_idx == 0 {
            next_layer = candidates_for_bar(None);
        } else {
            for (prev_idx, prev_state) in layers[bar_idx - 1].iter().enumerate() {
                for mut cand in candidates_for_bar(Some(prev_state)) {
                    cand.cost += prev_state.cost;
                    cand.prev_idx = Some(prev_idx);
                    next_layer.push(cand);
                }
            }
            next_layer.sort_by_key(|s| s.cost);
            next_layer.truncate(BEAM);
        }

        if next_layer.is_empty() {
            return Err(ErrorSource::Argument(format!(
                "No valid species-{species} counterpoint found at cantus note {} within range",
                bar_idx + 1
            ))
            .with_span(span));
        }
        layers.push(next_layer);
    }

    // Backtrack best complete path
    let mut chosen_bars = Vec::with_capacity(n_bars);
    let mut curr_idx = 0usize;
    for bar_idx in (0..n_bars).rev() {
        let state = &layers[bar_idx][curr_idx];
        chosen_bars.push(state.notes.clone());
        if let Some(prev) = state.prev_idx {
            curr_idx = prev;
        }
    }
    chosen_bars.reverse();

    // Assemble events, tying syncopated species-4 suspensions across barlines
    let mut raw_notes: Vec<(u8, Fraction, bool)> = Vec::new();
    for (bar_idx, bar_notes) in chosen_bars.into_iter().enumerate() {
        let is_sp4_tie = (species == 4
            || (species == 5 && !is_last_bar(bar_idx, n_bars) && bar_idx % 3 == 1))
            && bar_idx > 0
            && bar_notes.len() == 2
            && raw_notes
                .last()
                .is_some_and(|(m, _, _)| *m == bar_notes[0].0);
        for (j, (midi, dur)) in bar_notes.into_iter().enumerate() {
            if j == 0 && is_sp4_tie {
                if let Some(prev) = raw_notes.last_mut() {
                    prev.1 = (prev.1 + dur).checked(span)?;
                    continue;
                }
            }
            raw_notes.push((midi, dur, false));
        }
    }

    let mut events = Vec::with_capacity(raw_notes.len());
    let mut offset = Fraction::new(0, 1);
    for (midi, dur, _) in raw_notes {
        let pitch = Pitch::from_midi(midi);
        let mut ev = MusicalEvent::note(pitch, Duration { fraction: dur });
        ev.offset = offset;
        offset = (offset + dur).checked(span)?;
        events.push(ev);
    }
    Ok(events)
}

fn is_last_bar(idx: usize, len: usize) -> bool {
    idx + 1 == len
}
