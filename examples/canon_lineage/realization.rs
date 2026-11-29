use super::project::{AuthoredNote, Correction};
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{
    Clef, ContextChange, Duration, EventContent, MetadataKey, MetadataValue, MusicalEvent, Part,
    Pitch, Score, Timeline, Transpose,
};

pub const DELAY_BARS: u32 = 1;
pub const TRANSPOSE_SEMITONES: i32 = -12;
pub const TEMPO_BPM: u32 = 120;

#[derive(Debug, PartialEq, Eq)]
pub enum CorrectionStatus {
    Applied {
        source_id: u32,
        generated: Pitch,
        corrected: Pitch,
        onset: Fraction,
    },
    Unresolved(u32),
}

pub fn realize(
    theme: Vec<AuthoredNote>,
    correction: Option<Correction>,
) -> (Score, Option<CorrectionStatus>) {
    let zero = Fraction::new(0, 1);
    let delay = Fraction::new(DELAY_BARS, 1);
    let mut piano = Part::new(Some("Piano".into()));
    let mut cello = Part::new(Some("Cello".into()))
        .with_context_change(ContextChange {
            key: MetadataKey::Clef,
            value: MetadataValue::Clef(Clef::Bass),
            time_offset: zero,
        })
        .with_event(MusicalEvent::rest(Duration { fraction: delay }));
    let mut status =
        correction.map(|correction| CorrectionStatus::Unresolved(correction.source_id));
    let mut onset = zero;
    for AuthoredNote { id, event } in theme {
        let mut answer = event
            .transpose(TRANSPOSE_SEMITONES)
            .with_offset(onset + delay);
        if let Some(correction) = correction.filter(|correction| correction.source_id == id) {
            let EventContent::Note(generated) = answer.content else {
                unreachable!("The theme contains only notes");
            };
            status = Some(CorrectionStatus::Applied {
                source_id: id,
                generated,
                corrected: correction.pitch,
                onset: answer.offset,
            });
            answer.content = EventContent::Note(correction.pitch);
        }
        let duration = event.duration.fraction;
        piano.add_event(event.with_offset(onset));
        cello.add_event(answer);
        onset += duration;
    }

    let score = Score::default()
        .with_context_change(ContextChange {
            key: MetadataKey::Title,
            value: MetadataValue::String("Canon for Piano & Cello".into()),
            time_offset: zero,
        })
        .with_context_change(ContextChange {
            key: MetadataKey::Tempo,
            value: MetadataValue::Number(f64::from(TEMPO_BPM)),
            time_offset: zero,
        })
        .with_context_change(ContextChange {
            key: MetadataKey::TimeSignature,
            value: MetadataValue::TimeSignature(4, 4),
            time_offset: zero,
        })
        .with_timeline(Timeline::default().with_part(piano).with_part(cello));
    (score, status)
}
