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
end
```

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
test/
  harness.sml  shared assertion harness
  test.sml     VLQ vectors + round-trip suite (111 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

141 deterministic checks: the canonical SMF VLQ encode vectors byte-for-byte
(`0x80 -> 81 00`, `0x0FFFFFFF -> FF FF FF 7F`, …), VLQ decode and round-trip
(value and consumed-index) over many magnitudes plus truncation handling; a
tiny format-0 file built, written, and parsed back for a structural
round-trip (with `MThd`/`MTrk` byte assertions); a format-1 multi-track
round-trip; running-status expansion on parse; and per-event round-trips for
pitch bend, channel pressure, program change, sysex (F0 and F7), key signature, and text
meta events. Run `make all-tests` to verify identical output under both
compilers.

## License

MIT. See [LICENSE](LICENSE).
