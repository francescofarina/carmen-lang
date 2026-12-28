use carmen_lang::{
    audio_import::{import_audio_file, import_audio_file_cancellable, import_audio_samples},
    common::fraction::Fraction,
    core::MidiEvent,
    exporter::{lilypond::LilyPondExporter, musicxml::MusicXmlExporter, Exporter},
    interpreter::Value,
    midi_import::import_midi,
    musicxml_import::import_musicxml,
    performance::Performance,
    run, EvaluationCancellation,
};

fn perf(source: &str) -> Performance {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score from:\n{source}");
    };
    Performance::from_score(&score).unwrap()
}

#[test]
fn musicxml_imports_composite_and_unmeasured_time_signatures() {
    let base = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>2</divisions><time><beats>3+2</beats><beat-type>8</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>5</duration></note>
        </measure>
      </part>
    </score-partwise>"#;
    let additive = import_musicxml(base).unwrap();
    assert!(additive.source.contains("@time_signature 5/8;"));
    assert!(additive
        .warnings
        .iter()
        .any(|w| w.contains("Composite time signature summed to single meter")));
    assert_eq!(perf(&additive.source).meters[&Fraction::new(0, 1)], (5, 8));

    let mixed_xml = base
        .replace(
            "<beats>3+2</beats><beat-type>8</beat-type>",
            "<beats>3</beats><beat-type>8</beat-type><beats>2</beats><beat-type>4</beat-type>",
        )
        .replace("<duration>5</duration>", "<duration>7</duration>");
    let mixed = import_musicxml(&mixed_xml).unwrap();
    assert!(mixed.source.contains("@time_signature 7/8;"));
    assert_eq!(perf(&mixed.source).meters[&Fraction::new(0, 1)], (7, 8));

    let free_xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><senza-measure/></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>5</duration></note>
        </measure>
        <measure number="2">
          <attributes><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>D</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
    </score-partwise>"#;
    let free = import_musicxml(free_xml).unwrap();
    assert!(free.source.contains("@time_signature \"free\";"));
    assert!(free
        .warnings
        .iter()
        .any(|w| w.contains("Unmeasured time signature imported as free meter")));
    assert!(
        !free
            .warnings
            .iter()
            .any(|w| w.contains("Irregular measure boundaries")),
        "Unexpected irregular bar warning in free span: {:?}",
        free.warnings
    );
    assert_eq!(perf(&free.source).length, Fraction::new(9, 4));

    let invalid_xml = base.replace("<beats>3+2</beats>", "<beats>0</beats>");
    assert!(import_musicxml(&invalid_xml).is_err());
}

#[test]
fn musicxml_pads_minor_measure_length_and_count_mismatches() {
    let minor_xml = r#"<score-partwise version="4.0">
      <part-list>
        <score-part id="P1"><part-name>Flute</part-name></score-part>
        <score-part id="P2"><part-name>Oboe</part-name></score-part>
      </part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>5</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="2">
          <note><pitch><step>D</step><octave>5</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
      <part id="P2">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>G</step><octave>4</octave></pitch><duration>3</duration></note>
        </measure>
        <measure number="2">
          <sound tempo="96"/>
          <note><pitch><step>A</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(minor_xml).unwrap();
    assert!(
        imported
            .warnings
            .iter()
            .any(|w| w.contains("Minor measure-length mismatch")),
        "{:?}",
        imported.warnings
    );
    let p = perf(&imported.source);
    assert_eq!(p.length, Fraction::new(2, 1));
    // Oboe measure 2 shifted cleanly to 1/1
    assert_eq!(p.tracks[1].notes[1].start, Fraction::new(1, 1));
    assert_eq!(p.tempos[&Fraction::new(1, 1)], 625_000);

    let count_diff_xml = r#"<score-partwise version="4.0">
      <part-list>
        <score-part id="P1"><part-name>Flute</part-name></score-part>
        <score-part id="P2"><part-name>Oboe</part-name></score-part>
      </part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>5</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="2">
          <note><pitch><step>D</step><octave>5</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
      <part id="P2">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>G</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
    </score-partwise>"#;
    let count_imported = import_musicxml(count_diff_xml).unwrap();
    assert!(count_imported
        .warnings
        .iter()
        .any(|w| w.contains("Measure count difference")));
    assert_eq!(perf(&count_imported.source).length, Fraction::new(2, 1));

    let large_mismatch = minor_xml.replace(
        "<note><pitch><step>C</step><octave>5</octave></pitch><duration>4</duration></note>",
        "<note><pitch><step>C</step><octave>5</octave></pitch><duration>8</duration></note>",
    );
    assert!(import_musicxml(&large_mismatch).is_err());
}

#[test]
fn musicxml_preserves_partial_chord_ties_cross_change_ties_and_tied_dynamics() {
    let xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Piano</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <direction><direction-type><dynamics><p/></dynamics></direction-type></direction>
          <note>
            <pitch><step>C</step><octave>4</octave></pitch><duration>2</duration>
            <tie type="start"/>
          </note>
          <note>
            <chord/>
            <pitch><step>E</step><octave>4</octave></pitch><duration>2</duration>
          </note>
          <sound tempo="90"/>
          <direction><direction-type><dynamics><f/></dynamics></direction-type></direction>
          <note>
            <pitch><step>C</step><octave>4</octave></pitch><duration>2</duration>
            <tie type="stop"/>
          </note>
          <note>
            <chord/>
            <pitch><step>G</step><octave>4</octave></pitch><duration>2</duration>
          </note>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(xml).unwrap();
    assert!(
        imported.warnings.is_empty(),
        "Unexpected warnings: {:?}",
        imported.warnings
    );
    assert!(imported.source.contains("tie"), "{}", imported.source);
    let p = perf(&imported.source);
    let c4_notes: Vec<_> = p.tracks[0].notes.iter().filter(|n| n.midi == 60).collect();
    assert_eq!(c4_notes.len(), 1, "C4 should not rearticulate");
    assert_eq!(c4_notes[0].start, Fraction::new(0, 1));
    assert_eq!(c4_notes[0].end, Fraction::new(1, 1));
    let g4 = p.tracks[0].notes.iter().find(|n| n.midi == 67).unwrap();
    assert_eq!(g4.velocity, 96);
    assert_eq!(p.tempos[&Fraction::new(1, 2)], 666_667);
}

#[test]
fn musicxml_and_exporters_support_octave_clefs() {
    let xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Tenor Guitar</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes>
            <divisions>1</divisions>
            <time><beats>4</beats><beat-type>4</beat-type></time>
            <clef number="1"><sign>G</sign><line>2</line><clef-octave-change>-1</clef-octave-change></clef>
            <clef number="2"><sign>F</sign><line>4</line><clef-octave-change>-1</clef-octave-change></clef>
          </attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>4</duration><staff>1</staff></note>
          <backup><duration>4</duration></backup>
          <note><pitch><step>C</step><octave>3</octave></pitch><duration>4</duration><staff>2</staff></note>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    assert!(imported.source.contains("@clef \"treble_8\";"));
    assert!(imported.source.contains("@clef \"bass_8\";"));

    let Value::Score(score) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let mut out_xml = Vec::new();
    MusicXmlExporter.export(&score, &mut out_xml).unwrap();
    let out_xml = String::from_utf8(out_xml).unwrap();
    assert!(out_xml.contains("<clef-octave-change>-1</clef-octave-change>"));

    let mut out_ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut out_ly).unwrap();
    let out_ly = String::from_utf8(out_ly).unwrap();
    assert!(out_ly.contains("\\clef \"treble_8\""));
    assert!(out_ly.contains("\\clef \"bass_8\""));
}

#[test]
fn musicxml_attaches_between_staff_piano_dynamics() {
    let xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Piano</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <direction><direction-type><dynamics><ff/></dynamics></direction-type></direction>
          <note><pitch><step>E</step><octave>5</octave></pitch><duration>4</duration><voice>1</voice><staff>1</staff></note>
          <backup><duration>4</duration></backup>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>4</duration><voice>2</voice><staff>1</staff></note>
          <backup><duration>4</duration></backup>
          <note><pitch><step>C</step><octave>3</octave></pitch><duration>4</duration><voice>3</voice><staff>2</staff></note>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let p = perf(&imported.source);
    assert!(p.tracks[0].notes.iter().all(|n| n.velocity == 112));
}

#[test]
fn musicxml_unfolds_complex_repeats_voltas_ds_dc_and_free_meter_repeats() {
    // >2 voltas (1, 2, 3)
    let three_voltas = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <barline location="left"><repeat direction="forward"/></barline>
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="2">
          <barline location="left"><ending number="1" type="start"/></barline>
          <note><pitch><step>D</step><octave>4</octave></pitch><duration>4</duration></note>
          <barline location="right"><ending number="1" type="stop"/><repeat direction="backward"/></barline>
        </measure>
        <measure number="3">
          <barline location="left"><ending number="2" type="start"/></barline>
          <note><pitch><step>E</step><octave>4</octave></pitch><duration>4</duration></note>
          <barline location="right"><ending number="2" type="stop"/><repeat direction="backward"/></barline>
        </measure>
        <measure number="4">
          <barline location="left"><ending number="3" type="start"/></barline>
          <note><pitch><step>F</step><octave>4</octave></pitch><duration>4</duration></note>
          <barline location="right"><ending number="3" type="stop"/></barline>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(three_voltas).unwrap();
    assert!(imported
        .warnings
        .iter()
        .any(|w| w.contains("Expanded complex repeat")));
    let pitches: Vec<_> = perf(&imported.source).tracks[0]
        .notes
        .iter()
        .map(|n| n.midi)
        .collect();
    assert_eq!(pitches, [60, 62, 60, 64, 60, 65]);

    // Nested repeats: |: C |: D :| E :| -> C D D E C D D E
    let nested = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <barline location="left"><repeat direction="forward"/></barline>
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="2">
          <barline location="left"><repeat direction="forward"/></barline>
          <note><pitch><step>D</step><octave>4</octave></pitch><duration>4</duration></note>
          <barline location="right"><repeat direction="backward"/></barline>
        </measure>
        <measure number="3">
          <note><pitch><step>E</step><octave>4</octave></pitch><duration>4</duration></note>
          <barline location="right"><repeat direction="backward"/></barline>
        </measure>
      </part>
    </score-partwise>"#;
    let nested_imported = import_musicxml(nested).unwrap();
    assert!(
        !nested_imported
            .warnings
            .iter()
            .any(|w| w.contains("Nested repeat starts omitted from playback")),
        "Contradictory warning on unfolded nested repeat: {:?}",
        nested_imported.warnings
    );
    let nested_pitches: Vec<_> = perf(&nested_imported.source).tracks[0]
        .notes
        .iter()
        .map(|n| n.midi)
        .collect();
    assert_eq!(nested_pitches, [60, 62, 62, 64, 60, 62, 62, 64]);

    // D.S. al Coda: C -> D (Segno) -> E (To Coda) -> F (D.S. al Coda) -> D -> E -> G (Coda)
    let ds_coda = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="2">
          <direction><direction-type><segno/></direction-type><sound segno="S1"/></direction>
          <note><pitch><step>D</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="3">
          <direction><direction-type><words>To Coda</words></direction-type><sound tocoda="C1"/></direction>
          <note><pitch><step>E</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="4">
          <direction><direction-type><words>D.S. al Coda</words></direction-type><sound dalsegno="S1"/></direction>
          <note><pitch><step>F</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
        <measure number="5">
          <direction><direction-type><coda/></direction-type><sound coda="C1"/></direction>
          <note><pitch><step>G</step><octave>4</octave></pitch><duration>4</duration></note>
        </measure>
      </part>
    </score-partwise>"#;
    let ds_imported = import_musicxml(ds_coda).unwrap();
    assert!(
        !ds_imported
            .warnings
            .iter()
            .any(|w| w.contains("Unsupported")),
        "{:?}",
        ds_imported.warnings
    );
    let ds_pitches: Vec<_> = perf(&ds_imported.source).tracks[0]
        .notes
        .iter()
        .map(|n| n.midi)
        .collect();
    assert_eq!(ds_pitches, [60, 62, 64, 65, 62, 64, 67]);

    // Repeat overlapping free meter span unfolds cleanly
    let free_repeat = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <barline location="left"><repeat direction="forward"/></barline>
          <attributes><divisions>1</divisions><time><senza-measure/></time></attributes>
          <note><pitch><step>C</step><octave>4</octave></pitch><duration>5</duration></note>
          <barline location="right"><repeat direction="backward"/></barline>
        </measure>
      </part>
    </score-partwise>"#;
    let free_rep = import_musicxml(free_repeat).unwrap();
    assert!(!free_rep.source.contains("@repeat"));
    assert_eq!(perf(&free_rep.source).tracks[0].notes.len(), 2);
}

#[test]
fn musicxml_imports_ornaments_tremolos_glissandos_and_pedals() {
    let xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Piano</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>2</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <direction><direction-type><pedal type="start"/></direction-type></direction>
          <note>
            <pitch><step>C</step><octave>4</octave></pitch><duration>2</duration>
            <notations>
              <ornaments><inverted-mordent/><wavy-line type="start"/></ornaments>
              <glissando type="start"/>
            </notations>
          </note>
          <note>
            <pitch><step>D</step><octave>4</octave></pitch><duration>2</duration>
            <notations>
              <ornaments><inverted-turn/><wavy-line type="stop"/></ornaments>
              <glissando type="stop"/>
            </notations>
          </note>
          <direction><direction-type><pedal type="change"/></direction-type></direction>
          <note>
            <pitch><step>E</step><octave>4</octave></pitch><duration>2</duration>
            <notations><ornaments><shake/><tremolo type="single">3</tremolo></ornaments></notations>
          </note>
          <note>
            <pitch><step>F</step><octave>4</octave></pitch><duration>2</duration>
            <notations><ornaments><delayed-turn/></ornaments></notations>
          </note>
          <direction><direction-type><pedal type="stop"/></direction-type></direction>
        </measure>
      </part>
    </score-partwise>"#;
    let imported = import_musicxml(xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    for kw in [
        "mordent",
        "turn",
        "trill",
        "tremolo",
        "glissando",
        "pedal_down",
        "pedal_up",
    ] {
        assert!(
            imported.source.contains(kw),
            "Missing {kw} in:\n{}",
            imported.source
        );
    }
    let p = perf(&imported.source);
    assert!(p.tracks[0]
        .midi_events
        .contains(&(Fraction::new(0, 1), MidiEvent::Control(64, 127))));
    assert!(p.tracks[0]
        .midi_events
        .contains(&(Fraction::new(1, 2), MidiEvent::Control(64, 0))));
    assert!(p.tracks[0]
        .midi_events
        .contains(&(Fraction::new(1, 2), MidiEvent::Control(64, 127))));
    assert!(p.tracks[0]
        .midi_events
        .contains(&(Fraction::new(1, 1), MidiEvent::Control(64, 0))));

    // Pedal start/stop on a >4/1 rest falls back cleanly to @midi_event instead of failing write_staff
    let long_rest_pedal = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Piano</part-name></score-part></part-list>
      <part id="P1">
        <measure number="1">
          <attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
          <direction><direction-type><pedal type="start"/></direction-type></direction>
          <note><rest/><duration>20</duration></note>
          <direction><direction-type><pedal type="stop"/></direction-type></direction>
        </measure>
      </part>
    </score-partwise>"#;
    let long_rest = import_musicxml(long_rest_pedal).unwrap();
    assert!(
        long_rest
            .source
            .contains("@midi_event (0, \"cc\", 64, 127);")
            && long_rest.source.contains("@midi_event (5, \"cc\", 64, 0);"),
        "{}",
        long_rest.source
    );
    let long_perf = perf(&long_rest.source);
    assert!(long_perf.tracks[0]
        .midi_events
        .contains(&(Fraction::new(0, 1), MidiEvent::Control(64, 127))));
    assert!(long_perf.tracks[0]
        .midi_events
        .contains(&(Fraction::new(5, 1), MidiEvent::Control(64, 0))));
}

#[test]
fn midi_importer_clamps_hanging_notes_preserves_keys_and_avoids_verbose_wrappers() {
    fn smf(tracks: &[&[u8]]) -> Vec<u8> {
        let mut midi = b"MThd\0\0\0\x06\0\x01".to_vec();
        midi.extend((tracks.len() as u16).to_be_bytes());
        midi.extend(480u16.to_be_bytes());
        for track in tracks {
            midi.extend(b"MTrk");
            midi.extend((track.len() as u32).to_be_bytes());
            midi.extend(*track);
        }
        midi
    }

    // Track 0: G major at 0, D minor at 1/2 (960 ticks = 0x87 0x40)
    // Track 1: two notes at vel=96 (f), one at vel=64 (mp) hanging until track end (1440 ticks = 3/4)
    let clock = b"\0\xff\x59\x02\x01\x00\x87\x40\xff\x59\x02\xff\x01\0\xff\x2f\0";
    // Note 1: 0..480 (1/4) C4 vel 96 (f)
    // Note 2: 480..960 (1/4) D4 vel 96 (inherits f)
    // Note 3: 960..1440 (1/4) E4 vel 64 (mp) hanging until EndOfTrack at 1440
    let notes = b"\0\x90\x3c\x60\x83\x60\x80\x3c\0\0\x90\x3e\x60\x83\x60\x80\x3e\0\0\x90\x40\x40\x83\x60\xff\x2f\0";
    let imported = import_midi(&smf(&[clock, notes]), "Keyed", None).unwrap();
    assert!(imported
        .warnings
        .iter()
        .any(|w| w.contains("clamped to the track end")));
    assert!(imported.source.contains("@key_signature \"G major\";"));
    assert!(imported
        .source
        .contains("@key_signature (\"D minor\", 1/2);"));
    assert!(!imported.source.contains("with_dynamics("));
    assert!(!imported.source.contains("duration("));
    assert!(imported.source.contains("1/4 c4 f;"));
    assert!(imported.source.contains("1/4 d4;"));

    let p = perf(&imported.source);
    assert_eq!(p.tracks[0].notes.len(), 3);
    assert_eq!(p.tracks[0].notes[2].end, Fraction::new(3, 4));
    assert_eq!(p.tracks[0].notes[0].velocity, 96);
    assert_eq!(p.tracks[0].notes[1].velocity, 96);
    assert_eq!(p.tracks[0].notes[2].velocity, 64);

    // Non-named carrying velocity + >4/1 literal note + polyphonic tuple syntax
    // Note 1: 0..9600 (5/1) C4 vel 90 -> 4/1 + 1/1 tie, single with_dynamics on first chunk
    // Note 2: 0..480 (1/4) E4 vel 90 -> second voice triggers polyphonic tuple syntax
    let poly_exact =
        b"\0\x90\x3c\x5a\0\x90\x40\x5a\x83\x60\x80\x40\0\xc7\x20\x80\x3c\0\0\xff\x2f\0";
    let poly = import_midi(&smf(&[poly_exact]), "Poly", None).unwrap();
    assert!(poly.source.contains("(\n"), "{}", poly.source);
    assert!(
        poly.source.contains("4/1 c4 tie")
            || poly.source.contains("with_dynamics(4/1 c4 tie, [90])"),
        "{}",
        poly.source
    );
    assert!(!poly.source.contains("duration("), "{}", poly.source);
    let poly_perf = perf(&poly.source);
    assert_eq!(poly_perf.tracks[0].notes.len(), 2);
    let c4 = poly_perf.tracks[0]
        .notes
        .iter()
        .find(|n| n.midi == 60)
        .unwrap();
    let e4 = poly_perf.tracks[0]
        .notes
        .iter()
        .find(|n| n.midi == 64)
        .unwrap();
    assert_eq!(c4.end, Fraction::new(5, 1));
    assert_eq!(c4.velocity, 90);
    assert_eq!(e4.end, Fraction::new(1, 4));
    assert_eq!(e4.velocity, 90);

    // Single track where channel 0 has released notes and channel 1 has only a hanging NoteOn
    let multi_channel_hanging =
        b"\0\xff\x03\x05Synth\0\x90\x3c\x60\x83\x60\x80\x3c\0\0\x91\x43\x50\x83\x60\xff\x2f\0";
    let mc = import_midi(&smf(&[multi_channel_hanging]), "Multi", None).unwrap();
    assert!(mc
        .warnings
        .iter()
        .any(|w| w.contains("clamped to the track end")));
    assert!(
        mc.source.contains("part \"Synth · Channel 1\""),
        "{}",
        mc.source
    );
    assert!(
        mc.source.contains("part \"Synth · Channel 2\""),
        "{}",
        mc.source
    );
    let mc_perf = perf(&mc.source);
    assert_eq!(mc_perf.tracks.len(), 2);
    assert_eq!(mc_perf.tracks[0].channel, Some(1));
    assert_eq!(mc_perf.tracks[1].channel, Some(2));
    assert_eq!(mc_perf.tracks[1].notes[0].end, Fraction::new(1, 2));
}

#[test]
fn audio_importer_suppresses_overtones_and_supports_non_wav_formats() {
    // Test centered CQT + extended harmonic suppression (+12, +19, +24, +28, +31, +36)
    let sr = 22050u32;
    let f0 = 130.81278f64; // C3
    let samples: Vec<f32> = (0..(sr as usize))
        .map(|i| {
            let t = i as f64 / f64::from(sr);
            let env = if t < 0.02 { t / 0.02 } else { 1.0 };
            let wave = 0.55 * (2.0 * std::f64::consts::PI * f0 * t).sin()
                + 0.48 * (2.0 * std::f64::consts::PI * 2.0 * f0 * t).sin()
                + 0.35 * (2.0 * std::f64::consts::PI * 3.0 * f0 * t).sin()
                + 0.28 * (2.0 * std::f64::consts::PI * 4.0 * f0 * t).sin()
                + 0.22 * (2.0 * std::f64::consts::PI * 5.0 * f0 * t).sin()
                + 0.18 * (2.0 * std::f64::consts::PI * 6.0 * f0 * t).sin()
                + 0.14 * (2.0 * std::f64::consts::PI * 8.0 * f0 * t).sin();
            (env * wave) as f32
        })
        .collect();
    let imported = import_audio_samples(&samples, sr, "C3", Some(16), Some(120.0)).unwrap();
    assert!(imported.source.contains("c3"), "{}", imported.source);
    for overtone in ["c4", "g4", "c5", "e5", "g5", "c6"] {
        assert!(!imported.source.contains(overtone), "{}", imported.source);
    }

    // Test pure-Rust AIFF file import via import_audio_file
    let pcm: Vec<i16> = (0..(sr as usize / 2))
        .map(|i| {
            let t = i as f64 / f64::from(sr);
            ((2.0 * std::f64::consts::PI * 440.0 * t).sin() * 16000.0) as i16
        })
        .collect();
    let num_frames = pcm.len() as u32;
    let ssnd_size = 8 + num_frames * 2;
    let form_size = 4 + (8 + 18) + (8 + ssnd_size);
    let mut aiff = Vec::new();
    aiff.extend_from_slice(b"FORM");
    aiff.extend_from_slice(&form_size.to_be_bytes());
    aiff.extend_from_slice(b"AIFFCOMM");
    aiff.extend_from_slice(&18u32.to_be_bytes());
    aiff.extend_from_slice(&1u16.to_be_bytes());
    aiff.extend_from_slice(&num_frames.to_be_bytes());
    aiff.extend_from_slice(&16u16.to_be_bytes());
    let exp = (16383 + (31 - sr.leading_zeros() as i32)) as u16;
    let mantissa = u64::from(sr) << (32 + sr.leading_zeros());
    aiff.extend_from_slice(&exp.to_be_bytes());
    aiff.extend_from_slice(&mantissa.to_be_bytes());
    aiff.extend_from_slice(b"SSND");
    aiff.extend_from_slice(&ssnd_size.to_be_bytes());
    aiff.extend_from_slice(&0u32.to_be_bytes());
    aiff.extend_from_slice(&0u32.to_be_bytes());
    for s in pcm {
        aiff.extend_from_slice(&s.to_be_bytes());
    }

    let tmp_dir = std::env::temp_dir();
    let aiff_path = tmp_dir.join(format!("carmen_importer_test_{}.aiff", std::process::id()));
    std::fs::write(&aiff_path, &aiff).unwrap();
    let aiff_imported = import_audio_file(&aiff_path, Some(16), Some(120.0));
    let signal = EvaluationCancellation::default();
    let import = || import_audio_file_cancellable(&aiff_path, Some(16), Some(120.0), Some(&signal));
    let cancellable = import();
    let _ = std::fs::remove_file(&aiff_path);
    assert_eq!(cancellable, aiff_imported);
    assert!(aiff_imported.is_ok(), "{aiff_imported:?}");
    assert!(aiff_imported.unwrap().source.contains("a4"));
    signal.cancel();
    assert_eq!(import().unwrap_err(), "Audio import cancelled");

    let bad_path = tmp_dir.join("unsupported.xyz");
    let err = import_audio_file(&bad_path, None, None).unwrap_err();
    assert!(err.contains("Unsupported audio format"), "{err}");
}
