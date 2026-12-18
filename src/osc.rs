//! Zero-dependency Open Sound Control (OSC 1.0) packet encoding and UDP streaming.

#[cfg(not(target_arch = "wasm32"))]
use crate::performance::Performance;
#[cfg(not(target_arch = "wasm32"))]
use std::time::Duration;

/// An OSC 1.0 argument value.
#[derive(Debug, Clone, PartialEq)]
pub enum OscType {
    Int(i32),
    Float(f32),
    String(String),
    Blob(Vec<u8>),
}

impl OscType {
    fn tag(&self) -> char {
        match self {
            Self::Int(_) => 'i',
            Self::Float(_) => 'f',
            Self::String(_) => 's',
            Self::Blob(_) => 'b',
        }
    }

    fn encode_into(&self, out: &mut Vec<u8>) {
        match self {
            Self::Int(v) => out.extend_from_slice(&v.to_be_bytes()),
            Self::Float(v) => out.extend_from_slice(&v.to_be_bytes()),
            Self::String(s) => encode_osc_string(s, out),
            Self::Blob(bytes) => {
                out.extend_from_slice(&(bytes.len() as i32).to_be_bytes());
                out.extend_from_slice(bytes);
                pad_4(out);
            }
        }
    }
}

/// An OSC 1.0 message (`/address` + typed arguments).
#[derive(Debug, Clone, PartialEq)]
pub struct OscMessage {
    pub address: String,
    pub args: Vec<OscType>,
}

impl OscMessage {
    pub fn new(address: impl Into<String>, args: Vec<OscType>) -> Self {
        Self {
            address: address.into(),
            args,
        }
    }

    /// Encode this message into a 4-byte-aligned OSC 1.0 packet.
    pub fn encode(&self) -> Vec<u8> {
        let mut out = Vec::new();
        encode_osc_string(&self.address, &mut out);
        let mut tags = String::with_capacity(1 + self.args.len());
        tags.push(',');
        for arg in &self.args {
            tags.push(arg.tag());
        }
        encode_osc_string(&tags, &mut out);
        for arg in &self.args {
            arg.encode_into(&mut out);
        }
        out
    }
}

/// An OSC 1.0 time-tagged bundle containing messages.
#[derive(Debug, Clone, PartialEq)]
pub struct OscBundle {
    /// NTP 64-bit timetag (`1` = immediate).
    pub timetag: u64,
    pub messages: Vec<OscMessage>,
}

impl OscBundle {
    pub fn immediate(messages: Vec<OscMessage>) -> Self {
        Self {
            timetag: 1,
            messages,
        }
    }

    pub fn encode(&self) -> Vec<u8> {
        let mut out = Vec::new();
        encode_osc_string("#bundle", &mut out);
        out.extend_from_slice(&self.timetag.to_be_bytes());
        for msg in &self.messages {
            let encoded = msg.encode();
            out.extend_from_slice(&(encoded.len() as i32).to_be_bytes());
            out.extend_from_slice(&encoded);
        }
        out
    }
}

fn encode_osc_string(s: &str, out: &mut Vec<u8>) {
    out.extend_from_slice(s.as_bytes());
    out.push(0);
    pad_4(out);
}

fn pad_4(out: &mut Vec<u8>) {
    while !out.len().is_multiple_of(4) {
        out.push(0);
    }
}

/// Native UDP OSC 1.0 sender for live synthesis and DAW/Max/SuperCollider control.
#[cfg(not(target_arch = "wasm32"))]
pub struct OscSender {
    socket: std::net::UdpSocket,
    target: String,
    prefix: String,
}

#[cfg(not(target_arch = "wasm32"))]
impl OscSender {
    /// Create a UDP sender targeting `host:port` (e.g. `"127.0.0.1:57120"`).
    pub fn new(target: impl Into<String>, prefix: impl Into<String>) -> std::io::Result<Self> {
        let socket = std::net::UdpSocket::bind("0.0.0.0:0")?;
        let mut prefix = prefix.into();
        if !prefix.starts_with('/') {
            prefix.insert(0, '/');
        }
        let prefix = prefix.trim_end_matches('/').to_string();
        Ok(Self {
            socket,
            target: target.into(),
            prefix,
        })
    }

    pub fn send_packet(&self, packet: &[u8]) -> std::io::Result<usize> {
        self.socket.send_to(packet, &self.target)
    }

    pub fn send_message(&self, message: &OscMessage) -> std::io::Result<usize> {
        self.send_packet(&message.encode())
    }

    pub fn send_note(
        &self,
        part: &str,
        midi: f32,
        velocity: i32,
        duration_seconds: f32,
        cents: i32,
    ) -> std::io::Result<usize> {
        let msg = OscMessage::new(
            format!("{}/note", self.prefix),
            vec![
                OscType::String(part.to_string()),
                OscType::Float(midi),
                OscType::Int(velocity),
                OscType::Float(duration_seconds),
                OscType::Int(cents),
            ],
        );
        self.send_message(&msg)
    }

    pub fn send_control(&self, subaddress: &str, value: f32) -> std::io::Result<usize> {
        let path = if subaddress.starts_with('/') {
            format!("{}{subaddress}", self.prefix)
        } else {
            format!("{}/{subaddress}", self.prefix)
        };
        self.send_message(&OscMessage::new(path, vec![OscType::Float(value)]))
    }

    /// Stream an evaluated `Performance` in real time over UDP OSC.
    pub fn stream_performance(&self, performance: &Performance) -> std::io::Result<()> {
        let mut timeline_secs: Vec<(f64, OscMessage)> = Vec::new();
        let mut tempos: Vec<(f64, f64, f64)> = vec![(0.0, 0.0, 2.0)];
        for (at, micros) in &performance.tempos {
            let at_f = at.to_f64();
            let (from, elapsed, rate) = *tempos.last().unwrap();
            let secs = elapsed + (at_f - from) * rate;
            let next_rate = 4.0 * f64::from(*micros) / 1_000_000.0;
            tempos.push((at_f, secs, next_rate));
            let bpm = 60_000_000.0 / f64::from(*micros);
            timeline_secs.push((
                secs,
                OscMessage::new(
                    format!("{}/tempo", self.prefix),
                    vec![OscType::Float(bpm as f32)],
                ),
            ));
        }
        let to_secs = |t: f64| -> f64 {
            let idx = tempos
                .partition_point(|&(at, _, _)| at <= t)
                .saturating_sub(1);
            let (from, elapsed, rate) = tempos[idx];
            elapsed + (t - from) * rate
        };

        for track in &performance.tracks {
            for note in &track.notes {
                let start_s = to_secs(note.start.to_f64());
                let end_s = to_secs(note.sounding_end.to_f64());
                let dur_s = (end_s - start_s).max(0.005) as f32;
                let midi_f = note.midi as f32 + (note.pitch.cents() as f32 / 100.0);
                timeline_secs.push((
                    start_s,
                    OscMessage::new(
                        format!("{}/note", self.prefix),
                        vec![
                            OscType::String(track.name.clone()),
                            OscType::Float(midi_f),
                            OscType::Int(i32::from(note.velocity)),
                            OscType::Float(dur_s),
                            OscType::Int(i32::from(note.pitch.cents())),
                        ],
                    ),
                ));
            }
        }
        timeline_secs.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
        let start_instant = std::time::Instant::now();
        for (at_secs, msg) in timeline_secs {
            let target = Duration::from_secs_f64(at_secs.max(0.0));
            let elapsed = start_instant.elapsed();
            if target > elapsed {
                std::thread::sleep(target - elapsed);
            }
            self.send_message(&msg)?;
        }
        Ok(())
    }
}
