pub(crate) fn pitch_literal_parts(text: &str) -> Option<(char, i32, &str)> {
    let letter = text.as_bytes().first()?.to_ascii_lowercase();
    if !matches!(letter, b'a'..=b'g') {
        return None;
    }

    let mut end_of_accidentals = 1;
    let mut accidentals: i32 = 0;
    let mut sign: i32 = 0;
    for byte in text.bytes().skip(1) {
        let change = match byte {
            b'#' | b's' => 1,
            b'b' => -1,
            _ => break,
        };
        if sign != 0 && sign != change {
            return None;
        }
        sign = change;
        accidentals = accidentals.checked_add(change)?;
        end_of_accidentals += 1;
    }

    let octave = &text[end_of_accidentals..];
    octave.bytes().all(|byte| byte.is_ascii_digit()).then_some((
        letter as char,
        accidentals,
        octave,
    ))
}
