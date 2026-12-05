use carmen_lang::common::fraction::Fraction;
use std::collections::{BTreeMap, VecDeque};

#[derive(Default)]
pub(super) struct Midi {
    pub notes: Vec<(u8, Fraction, Fraction)>,
    pub tempos: Vec<(Fraction, u32)>,
    pub keys: Vec<(Fraction, i8, bool)>,
    pub meters: Vec<(Fraction, u8, u16)>,
    pub track_names: Vec<String>,
    pub track_ends: Vec<Fraction>,
    pub programs: Vec<(Fraction, u8, u8)>,
    pub bends: Vec<(Fraction, u8, u16)>,
    pub smpte: Option<[u8; 5]>,
}

impl Midi {
    pub fn parse(mut input: &[u8]) -> Self {
        let mut header = chunk(&mut input, b"MThd");
        let format = u16::from_be_bytes(read(&mut header));
        let tracks = u16::from_be_bytes(read(&mut header));
        let ticks_per_quarter = u16::from_be_bytes(read(&mut header));
        assert!(
            format == 1 || (format == 0 && tracks == 1),
            "Expected a MIDI type 1 or single-track type 0 file"
        );
        assert!((1..=0x7fff).contains(&ticks_per_quarter));
        let mut midi = Self::default();
        for _ in 0..tracks {
            midi.read_track(chunk(&mut input, b"MTrk"), u32::from(ticks_per_quarter) * 4);
        }
        midi.notes.sort_by_key(|&(pitch, start, _)| (start, pitch));
        midi.tempos.sort_unstable();
        midi.keys.sort_unstable();
        midi.meters.sort_unstable();
        midi
    }

    fn read_track(&mut self, mut track: &[u8], ticks_per_whole: u32) {
        let mut tick = 0;
        let mut running_status = 0;
        let mut active_notes = BTreeMap::<_, VecDeque<_>>::new();
        while !track.is_empty() {
            tick += read_variable_length(&mut track);
            let time = Fraction::new(tick, ticks_per_whole);
            let status = if track[0] < 0x80 {
                running_status
            } else {
                read::<1>(&mut track)[0]
            };
            match status {
                0xff => {
                    let [kind] = read(&mut track);
                    let length = read_variable_length(&mut track) as usize;
                    match (kind, take(&mut track, length)) {
                        (0x03, name) => self
                            .track_names
                            .push(String::from_utf8(name.to_vec()).unwrap()),
                        (0x2f, &[]) => self.track_ends.push(time),
                        (0x51, &[high, middle, low]) => self
                            .tempos
                            .push((time, u32::from_be_bytes([0, high, middle, low]))),
                        (0x59, &[fifths, minor]) => {
                            self.keys.push((time, fifths as i8, minor != 0))
                        }
                        (0x58, &[numerator, exponent, _, _]) => {
                            self.meters.push((time, numerator, 1 << exponent))
                        }
                        (0x54, &[h, m, s, f, subframe]) => {
                            self.smpte = Some([h, m, s, f, subframe])
                        }
                        _ => {}
                    }
                }
                0xf0 | 0xf7 => {
                    let length = read_variable_length(&mut track) as usize;
                    take(&mut track, length);
                }
                0x80..=0xef => {
                    running_status = status;
                    let message = status & 0xf0;
                    let [pitch] = read(&mut track);
                    if message == 0xc0 {
                        self.programs.push((time, status & 0xf, pitch));
                    }
                    if matches!(message, 0xc0 | 0xd0) {
                        continue;
                    }
                    let [velocity] = read(&mut track);
                    if message == 0xe0 {
                        self.bends.push((
                            time,
                            status & 0xf,
                            u16::from(pitch) | (u16::from(velocity) << 7),
                        ));
                    }
                    let note = (status & 0xf, pitch);
                    if message == 0x90 && velocity > 0 {
                        active_notes.entry(note).or_default().push_back(time);
                    } else if matches!(message, 0x80 | 0x90) {
                        let start = active_notes
                            .get_mut(&note)
                            .and_then(VecDeque::pop_front)
                            .expect("note off without note on");
                        self.notes.push((pitch, start, time - start));
                    }
                }
                _ => panic!("Unexpected MIDI status {status:#x}"),
            }
        }
        assert!(
            active_notes.values().all(VecDeque::is_empty),
            "Unterminated MIDI note"
        );
    }
}

fn take<'a>(input: &mut &'a [u8], length: usize) -> &'a [u8] {
    let (bytes, remaining) = input.split_at(length);
    *input = remaining;
    bytes
}

fn read<const N: usize>(input: &mut &[u8]) -> [u8; N] {
    take(input, N).try_into().unwrap()
}

fn chunk<'a>(input: &mut &'a [u8], expected: &[u8; 4]) -> &'a [u8] {
    assert_eq!(&read(input), expected, "Unexpected MIDI chunk type");
    let length = u32::from_be_bytes(read(input)) as usize;
    take(input, length)
}

fn read_variable_length(input: &mut &[u8]) -> u32 {
    let mut value = 0;
    for _ in 0..4 {
        let [byte] = read(input);
        value = (value << 7) | u32::from(byte & 0x7f);
        if byte < 0x80 {
            return value;
        }
    }
    panic!("Invalid variable-length MIDI value");
}
