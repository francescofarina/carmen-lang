//! Import a Scala scale as editable pitch intervals in cents.

use std::{fs::File, io::Read, path::Path};

pub(crate) fn import(path: &Path) -> Result<String, String> {
    let mut bytes = Vec::new();
    File::open(path)
        .and_then(|file| file.take(65537).read_to_end(&mut bytes))
        .map_err(|error| error.to_string())?;
    if bytes.len() > 65536 {
        return Err("The Scala file exceeds 64 KiB".into());
    }
    let text = String::from_utf8_lossy(&bytes);
    let steps = parse(text.trim_start_matches('\u{feff}'))?;
    let steps: Vec<_> = steps.iter().map(f64::to_string).collect();
    Ok(format!(
        "// Scala steps in cents, ending with the period. Degree zero is implicit.\nlet scala_steps = [{}];\n",
        steps.join(", ")
    ))
}

fn parse(text: &str) -> Result<Vec<f64>, String> {
    let mut lines = text
        .lines()
        .map(str::trim)
        .filter(|line| !line.starts_with('!'));
    lines
        .next()
        .ok_or("The Scala file needs a description line")?;
    let count = lines
        .next()
        .and_then(|line| line.parse::<usize>().ok())
        .filter(|&count| count <= 1200)
        .ok_or("The Scala file needs a step count from 0 to 1200")?;
    let mut steps = Vec::with_capacity(count);
    for (index, line) in lines.filter(|line| !line.is_empty()).enumerate() {
        let step = interval(line)
            .ok_or_else(|| format!("Invalid Scala pitch value at step {}", index + 1))?;
        steps.push(step);
        if steps.len() > count {
            return Err(format!(
                "The Scala file declares {count} steps but contains more"
            ));
        }
    }
    if steps.len() != count {
        return Err(format!(
            "The Scala file declares {count} steps but contains {}",
            steps.len()
        ));
    }
    Ok(steps)
}

fn interval(line: &str) -> Option<f64> {
    let end = line
        .find(|ch: char| !ch.is_ascii_digit() && !matches!(ch, '+' | '-' | '/' | '.'))
        .unwrap_or(line.len());
    let value = &line[..end];
    if value.contains('.') {
        return value.parse::<f64>().ok().filter(|cents| cents.is_finite());
    }
    let (numerator, denominator) = value.split_once('/').unwrap_or((value, "1"));
    let numerator: u64 = numerator.parse().ok()?;
    let denominator: u64 = denominator.parse().ok()?;
    if numerator == 0 || denominator == 0 {
        return None;
    }
    Some(1200.0 * (numerator as f64 / denominator as f64).log2())
}

#[cfg(test)]
mod tests {
    use super::parse;

    #[test]
    fn scala_preserves_tuning_order_and_accepts_ratios_and_cent_annotations() {
        let steps = parse("! tuning\n\n 5\n 5/4   E\n-10.0\n62.0cents\n10/20\n2\n").unwrap();
        assert!((steps[0] - 386.313_713_864_834_8).abs() < 0.000_001);
        assert_eq!(&steps[1..], &[-10.0, 62.0, -1200.0, 1200.0]);
        for malformed in ["Tuning\n2\n3/2", "Tuning\n1\n1/0", "Tuning\n1\n-2"] {
            assert!(parse(malformed).is_err(), "{malformed}");
        }
    }
}
