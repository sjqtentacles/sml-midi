# sml-midi

[![CI](https://github.com/sjqtentacles/sml-midi/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-midi/actions/workflows/ci.yml)

Standard MIDI File (SMF) reading and writing in pure Standard ML, for
**format 0** and **format 1** files, with a full channel-voice / meta event
model and the canonical SMF **variable-length quantity** codec.

No dependencies, no FFI, no threads, no clock, no randomness: the same inputs
always produce the same outputs (byte-for-byte) under **MLton** and
**Poly/ML**.

Bytes are plain `string`s (one character per byte, `0..255`); multi-byte
integers are big-endian, as in the SMF spec. A track is a list of
`(delta-time, event)` pairs, where the delta-time is the number of ticks since
the previous event in the same track and the file's `division` is the number
of ticks per quarter note. Parsing transparently expands **running status**;
`write` always emits an explicit status byte, so a parse/write round-trip is
structurally stable.

## API

```sml
structure Midi : sig
  exception Malformed of string

  val writeVLQ : int -> string                 (* canonical big-endian 7-bit *)
  val readVLQ  : string -> int -> (int * int) option   (* value, next index *)

  datatype meta =
      SequenceNumber of int | Text of string | Copyright of string
    | TrackName of string | InstrumentName of string | Lyric of string
    | Marker of string | CuePoint of string | ChannelPrefix of int
    | EndOfTrack | SetTempo of int                (* microsec / quarter note *)
    | SMPTEOffset of string
    | TimeSignature of { num : int, den : int, clocks : int, notes32 : int }
    | KeySignature of { sf : int, minor : bool }
    | SequencerSpecific of string | UnknownMeta of int * string

  datatype event =
      NoteOff of { chan : int, note : int, vel : int }
    | NoteOn  of { chan : int, note : int, vel : int }
    | KeyPressure of { chan : int, note : int, pressure : int }
    | ControlChange of { chan : int, ctrl : int, value : int }
    | ProgramChange of { chan : int, program : int }
    | ChannelPressure of { chan : int, pressure : int }
    | PitchBend of { chan : int, value : int }    (* 0..16383, center 8192 *)
    | SysEx of string                              (* status F0 *)
    | SysExEscape of string                        (* status F7: continuation or escape *)
    | Meta of meta

  type track = (int * event) list                (* (delta ticks, event) *)
  type smf = { format : int, division : int, tracks : track list }

  val parse   : string -> smf                    (* MThd + MTrk chunks *)
  val write   : smf -> string
  val toHex   : string -> string                 (* space-separated hex bytes *)
  val ntracks : smf -> int

  (* parsing without exceptions, with byte offsets; lenient parsing *)
  datatype error = Truncated of int | BadHeader of string | BadEvent of int * string
  datatype parsed = Ok of smf | Err of error
  val parseResult   : string -> parsed           (* never raises *)
  val errorToString : error -> string
  val parseLenient  : string -> smf * string list   (* repairs, one warning each *)
  val validate      : smf -> string list         (* [] means well-formed *)

  val parseBytes : Word8Vector.vector -> smf
  val writeBytes : smf -> Word8Vector.vector
  val eventToString : event -> string
  val metaToString  : meta -> string
  val writeCompact  : smf -> string              (* as write, with running status *)

  (* typed views of the division field and the SMPTE offset payload *)
  datatype division = PPQ of int | SMPTE of { fps : int, ticksPerFrame : int }
  val divisionOf    : int -> division option
  val divisionToInt : division -> int
  val smpteOffset      : string -> { hr : int, mn : int, se : int, fr : int, ff : int } option
  val smpteOffsetBytes : { hr : int, mn : int, se : int, fr : int, ff : int } -> string option

  (* absolute ticks, tempo map, exact time conversion *)
  val toAbsolute   : track -> (int * event) list
  val fromAbsolute : (int * event) list -> track   (* stable sort by tick *)
  val tempoMap     : smf -> (int * int) list       (* (tick, microsec / quarter) *)
  val tickToMicros : smf -> int -> IntInf.int
  val microsToTick : smf -> IntInf.int -> int
  val durationTicks  : smf -> int
  val durationMicros : smf -> IntInf.int

  (* track operations *)
  val merge          : track list -> track
  val toFormat0      : smf -> smf
  val splitByChannel : track -> track list
  val toFormat1      : smf -> smf
  val filterChannel  : int -> track -> track
  val concat         : track -> track -> track

  (* notes *)
  type note = { start : int, duration : int, chan : int, note : int, vel : int }
  val notes     : track -> note list
  val fromNotes : note list -> track
end
```

The comments in [`midi.sig`](lib/github.com/sjqtentacles/sml-midi/midi.sig)
give the exact rules for each function. In short:

- **Exceptions.** `parse` raises only `Malformed`, on any byte string.
  `write`, `writeCompact` and `writeVLQ` raise `Malformed` for a value the
  file cannot store. `readVLQ` returns `NONE` for bad bytes; a negative start
  index raises `Subscript`. `parseResult` never raises. The time, track and
  note functions raise `Malformed` for a negative delta-time and for a tick
  above 2^31-1, the same limit under both compilers; `filterChannel` and
  `concat` check only the delta-times they read and add up. The time
  conversions also raise it for a negative tempo.
- **Long gaps.** A file stores a delta-time of at most `0x0FFFFFFF`. Track
  operations and `fromNotes` can produce a longer one (a gap of 2^28 ticks
  or more); `validate` reports it and `write` raises `Malformed`.
- **What `parse` tolerates.** Chunks other than `MTrk` are skipped, bytes
  after a track's `EndOfTrack` and after the last declared track are ignored, a
  header longer than 6 bytes is honoured, and a track without `EndOfTrack` is
  returned as it is. `parseLenient` reports these (apart from unknown chunks
  and long headers, which the format allows) and also reads files that
  `parse` rejects: a damaged or cut-off event ends its track, a chunk length
  past the end of the input is cut, and fewer tracks than declared are
  accepted. Each repair gives one warning.
- **`format`** is not interpreted by `parse` and `write`, so format 2 files
  pass through both ways. `tempoMap`, the time conversions, `merge`,
  `toFormat0` and `toFormat1` put all tracks on one timeline; for a format 2
  file, whose tracks are independent sequences, apply them to one track at a
  time.
- **`division`** is the signed 16-bit header field: `1..32767` is ticks per
  quarter note; a negative value is SMPTE time, where the high byte of
  `division + 65536` is `256 - fps` and the low byte is ticks per frame
  (bytes `E2 50` read as `-7600`, which `divisionOf` gives as
  `SMPTE {fps = 30, ticksPerFrame = 80}`).
- **`TimeSignature.den`** must be a power of two from 1 to 2^30.
- **Time** is exact integer arithmetic in `IntInf`, rounded down to whole
  microseconds. `val f = tickToMicros smf` builds the tempo table once; each
  `f tick` is then a binary search.
- **`notes`** pairs each `NoteOn` with the next `NoteOff` (or `NoteOn` of
  velocity 0) on the same channel and key, first started first ended, and
  closes notes still sounding at the end of the track.

## Variable-length quantities

`writeVLQ` / `readVLQ` implement the canonical SMF VLQ encoding (big-endian
groups of 7 bits, every byte but the last has its high bit set). The
specification's reference vectors all hold byte-exactly:

| value        | bytes          |
|--------------|----------------|
| `0x00000000` | `00`           |
| `0x00000040` | `40`           |
| `0x0000007F` | `7F`           |
| `0x00000080` | `81 00`        |
| `0x00002000` | `C0 00`        |
| `0x00003FFF` | `FF 7F`        |
| `0x00100000` | `C0 80 00`     |
| `0x001FFFFF` | `FF FF 7F`     |
| `0x08000000` | `C0 80 80 00`  |
| `0x0FFFFFFF` | `FF FF FF 7F`  |

## Example

```sml
val track =
  [ (0,  Midi.Meta (Midi.TrackName "demo"))
  , (0,  Midi.Meta (Midi.SetTempo 500000))
  , (0,  Midi.NoteOn  { chan = 0, note = 60, vel = 96 })
  , (96, Midi.NoteOff { chan = 0, note = 60, vel = 0 })
  , (0,  Midi.Meta Midi.EndOfTrack) ]
val smf   = { format = 0, division = 96, tracks = [track] }
val bytes = Midi.write smf
val smf'  = Midi.parse bytes        (* smf' = smf, structurally *)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints
the bytes of a tiny format-0 file and parses them back:

```
Tiny format-0 file: 65 bytes, 1 track
Hex dump:
  4D 54 68 64 00 00 00 06 00 00 00 01 00 60 4D 54
  72 6B 00 00 00 2B 00 FF 03 04 64 65 6D 6F 00 FF
  51 03 07 A1 20 00 FF 58 04 04 02 18 08 00 90 3C
  60 60 80 3C 00 00 90 40 60 60 80 40 00 00 FF 2F
  00

Parsed back:
  format=0 division=96
  +0  TrackName "demo"
  +0  SetTempo 500000
  +0  TimeSignature 4/4
  +0  NoteOn ch0 n60 v96
  +96  NoteOff ch0 n60
  +0  NoteOn ch0 n64 v96
  +96  NoteOff ch0 n64
  +0  EndOfTrack

round-trip stable: yes
```

In that dump, `4D 54 68 64` is `MThd`, `00 00 00 06` its length, then format
`00 00`, one track `00 01`, and division `00 60` (96). `4D 54 72 6B` is the
`MTrk` chunk whose length is `00 00 00 2B` (43) bytes, ending with the
end-of-track meta `FF 2F 00`.

The same command then runs [`examples/tour.sml`](examples/tour.sml), which
takes a two-track file through the later additions:

```
--- tour of the later additions ---
validate: 0 problems
write: 99 bytes, writeCompact: 95 bytes, same parse: true

Tempo map (tick: microseconds per quarter note):
  0: 600000
  960: 300000
  tick 0 is at 0 us
  tick 480 is at 600000 us
  tick 960 is at 1200000 us
  tick 1440 is at 1500000 us
  tick 1920 is at 1800000 us
  1500000 us is tick 1440
  length: 1920 ticks, 1800000 us

Merged into one track (format 0), with absolute ticks:
      0  Meta (TrackName "tempo")
      0  Meta (SetTempo 600000)
      0  NoteOn {chan=0, note=36, vel=100}
    480  NoteOn {chan=0, note=36, vel=0}
    480  NoteOn {chan=0, note=43, vel=90}
    720  NoteOn {chan=9, note=81, vel=60}
    960  Meta (SetTempo 300000)
    960  NoteOn {chan=0, note=43, vel=0}
    960  NoteOn {chan=0, note=36, vel=100}
   1920  NoteOn {chan=0, note=36, vel=0}
   1920  NoteOff {chan=9, note=81, vel=0}
   1920  Meta (EndOfTrack)

Notes (start, length, channel, key, velocity):
  0 480 0 36 100
  480 480 0 43 90
  720 1200 9 81 60
  960 960 0 36 100

Split again by channel:
  track of 4 events, first: Meta (TrackName "tempo")
  track of 7 events, first: NoteOn {chan=0, note=36, vel=100}
  track of 3 events, first: NoteOn {chan=9, note=81, vel=60}

A file with mistakes:
  format 0 file has 2 tracks, expected 1
  division is 0
  track 0, event 0: channel 16 outside 0..15
  track 0, event 0: velocity 200 outside 0..127
  track 0: does not end with EndOfTrack
  track 1, event 0: tempo 0

The last five bytes are missing:
  parseResult: truncated at byte 94
  parseLenient: chunk at byte 51: length runs past the end of the input, cut to 35 bytes
  parseLenient: track 1: truncated at byte 94; events from byte 91 dropped, EndOfTrack added
  tracks read: 2, events in the second: 8

Division field:
  480 is 480 ticks per quarter note
  ~7600 is 30 frames per second, 80 ticks per frame
  0 is not a division
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-midi
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-midi/midi.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                     smlpkg manifest
Makefile                                    MLton + Poly/ML targets
.github/workflows/ci.yml                    CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-midi/
  midi.sig     MIDI signature
  midi.sml     SMF reader/writer + VLQ codec
  sources.mlb  ordered source list
  midi.mlb     public basis
examples/
  demo.sml     build/write/dump/parse a tiny file
  tour.sml     tempo map, notes, merge/split, validate, lenient parsing
test/
  harness.sml  shared assertion harness
  test.sml     VLQ vectors + round-trip suite (141 checks)
  test_r3.sml  the later additions (359 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

141 deterministic checks in `test/test.sml`: the canonical SMF VLQ encode vectors byte-for-byte
(`0x80 -> 81 00`, `0x0FFFFFFF -> FF FF FF 7F`, …), VLQ decode and round-trip
(value and consumed-index) over many magnitudes plus truncation handling; a
tiny format-0 file built, written, and parsed back for a structural
round-trip (with `MThd`/`MTrk` byte assertions); a format-1 multi-track
round-trip; running-status expansion on parse; and per-event round-trips for
pitch bend, channel pressure, program change, sysex (F0 and F7), key signature, and text
meta events.

A further 359 checks in `test/test_r3.sml` cover the later additions: every
event and meta constructor through `write`, `writeCompact` and all three
parsers; every prefix of a valid file; the byte offset of each kind of parse
error; each `parseLenient` repair; every `validate` message; exact bytes of a
running-status track; all 65535 division values; tempo-map times worked out
by hand across two and across nine tempo changes and for SMPTE time bases; merge, split,
filter and concatenate; note pairing. Properties are checked on generated
inputs (a fixed linear congruential generator, so runs are repeatable):
`parseResult` against `parse` on 5000 damaged or random inputs,
`validate` against `write` on 2000 files and on 3000 `UnknownMeta` events of
every type, `writeCompact` against `write` on
1000, the time conversions on 300 files, `notes (fromNotes ns)` on 400 note
lists. A last group runs every new function on inputs of 100000 events or
more.

Run `make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
