(* Tests for the functions added to Midi after the first release: the
   exception-free and lenient parsers, validate, writeCompact, the typed
   views of division and SMPTE offset, absolute time and tempo maps, track
   operations and notes. All test data here was written for this file. *)

structure TestsR3 =
struct
  open Harness
  structure MI = Midi

  fun bytes ns = String.implode (List.map Char.chr ns)
  fun u16 n = bytes [n div 256, n mod 256]
  fun u32 n = bytes [0, n div 65536 mod 256, n div 256 mod 256, n mod 256]
  fun hdr (fmt, nt, dv) = "MThd" ^ u32 6 ^ u16 fmt ^ u16 nt ^ u16 dv
  fun trk body = "MTrk" ^ u32 (String.size body) ^ body
  val eot = (0, MI.Meta MI.EndOfTrack)
  val eotBytes = bytes [0x00, 0xFF, 0x2F, 0x00]

  (* ---- deterministic pseudo-random numbers (a 32-bit linear
     congruential generator; only the top 24 bits are used) ---- *)
  val seed = ref (0w20261231 : Word32.word)
  fun next () =
    (seed := !seed * 0w1664525 + 0w1013904223;
     Word32.toInt (Word32.>> (!seed, 0w8)))
  fun rnd n = next () mod n
  fun rndStr maxLen =
    String.implode (List.tabulate (rnd (maxLen + 1), fn _ => Char.chr (rnd 256)))
  fun pow2 0 = 1 | pow2 n = 2 * pow2 (n - 1)

  (* events that `validate` accepts and that survive write then parse *)
  fun rndMeta () =
    case rnd 15 of
        0 => MI.SequenceNumber (rnd 65536)
      | 1 => MI.Text (rndStr 6)
      | 2 => MI.Copyright (rndStr 6)
      | 3 => MI.TrackName (rndStr 6)
      | 4 => MI.InstrumentName (rndStr 6)
      | 5 => MI.Lyric (rndStr 6)
      | 6 => MI.Marker (rndStr 6)
      | 7 => MI.CuePoint (rndStr 6)
      | 8 => MI.ChannelPrefix (rnd 16)
      | 9 => MI.SetTempo (1 + rnd 16777215)
      | 10 => MI.SMPTEOffset (bytes [rnd 24, rnd 60, rnd 60, rnd 30, rnd 100])
      | 11 => MI.TimeSignature { num = rnd 256, den = pow2 (rnd 31),
                                 clocks = rnd 256, notes32 = rnd 256 }
      | 12 => MI.KeySignature { sf = rnd 15 - 7, minor = rnd 2 = 1 }
      | 13 => MI.SequencerSpecific (rndStr 6)
      | _ => MI.UnknownMeta (0x60 + rnd 0x1F, rndStr 6)

  fun rndEvent () =
    let val chan = if rnd 4 = 0 then rnd 16 else rnd 2
    in
      case rnd 14 of
          0 => MI.NoteOff { chan = chan, note = rnd 128, vel = rnd 128 }
        | 1 => MI.KeyPressure { chan = chan, note = rnd 128, pressure = rnd 128 }
        | 2 => MI.ControlChange { chan = chan, ctrl = rnd 128, value = rnd 128 }
        | 3 => MI.ProgramChange { chan = chan, program = rnd 128 }
        | 4 => MI.ChannelPressure { chan = chan, pressure = rnd 128 }
        | 5 => MI.PitchBend { chan = chan, value = rnd 16384 }
        | 6 => MI.SysEx (rndStr 5)
        | 7 => MI.SysExEscape (rndStr 5)
        | 8 => MI.Meta (rndMeta ())
        | 9 => MI.NoteOff { chan = chan, note = rnd 128, vel = 0 }
        | _ => MI.NoteOn { chan = chan, note = rnd 128, vel = rnd 128 }
    end

  fun rndDelta maxDelta = if rnd 3 = 0 then 0 else rnd (maxDelta + 1)
  fun rndTrack (n, maxDelta) : MI.track =
    List.tabulate (n, fn _ => (rndDelta maxDelta, rndEvent ()))
    @ [(rndDelta maxDelta, MI.Meta MI.EndOfTrack)]
  fun rndDivision () =
    if rnd 4 = 0
    then MI.divisionToInt
           (MI.SMPTE { fps = List.nth ([24, 25, 29, 30], rnd 4),
                       ticksPerFrame = 1 + rnd 255 })
    else 1 + rnd 32767
  fun rndSmf (maxEvents, maxDelta) : MI.smf =
    { format = 1 + rnd 2, division = rndDivision (),
      tracks = List.tabulate (rnd 4, fn _ => rndTrack (rnd (maxEvents + 1), maxDelta)) }

  fun isMalformed f = (ignore (f ()); false) handle MI.Malformed _ => true | _ => false
  fun malformed name f = check name (isMalformed f)
  fun malformedMsg name msg f =
    checkString name
      (msg, (ignore (f ()); "no exception") handle MI.Malformed m => m
                                                 | _ => "another exception")

  fun errStr s =
    case MI.parseResult s of
        MI.Ok _ => "Ok"
      | MI.Err e => MI.errorToString e

  fun tryParse s = SOME (MI.parse s) handle MI.Malformed _ => NONE
  fun endsInEot (tr : MI.track) =
    case List.rev tr of
        (_, MI.Meta MI.EndOfTrack) :: _ => true
      | _ => false
  fun count p xs = List.length (List.filter p xs)
  fun all p xs = List.all p xs

  fun evStrings (tr : (int * MI.event) list) =
    List.map (fn (t, ev) => Int.toString t ^ " " ^ MI.eventToString ev) tr
  fun noteStr ({ start, duration, chan, note, vel } : MI.note) =
    String.concatWith "/" (List.map Int.toString [start, duration, chan, note, vel])

  fun chanOf ev =
    case ev of
        MI.NoteOff { chan, ... } => SOME chan
      | MI.NoteOn { chan, ... } => SOME chan
      | MI.KeyPressure { chan, ... } => SOME chan
      | MI.ControlChange { chan, ... } => SOME chan
      | MI.ProgramChange { chan, ... } => SOME chan
      | MI.ChannelPressure { chan, ... } => SOME chan
      | MI.PitchBend { chan, ... } => SOME chan
      | _ => NONE
  fun isEot (MI.Meta MI.EndOfTrack) = true
    | isEot _ = false

  (* a small file used by several sections *)
  val tune : MI.smf =
    { format = 1, division = 480,
      tracks =
        [ [ (0, MI.Meta (MI.TrackName "conductor"))
          , (0, MI.Meta (MI.SetTempo 500000))
          , (960, MI.Meta (MI.SetTempo 250000))
          , (1440, MI.Meta MI.EndOfTrack) ]
        , [ (0, MI.NoteOn { chan = 0, note = 60, vel = 90 })
          , (480, MI.NoteOn { chan = 0, note = 64, vel = 90 })
          , (0, MI.NoteOff { chan = 0, note = 60, vel = 0 })
          , (480, MI.NoteOff { chan = 0, note = 64, vel = 0 })
          , (960, MI.Meta (MI.SetTempo 1000000))
          , (0, MI.NoteOn { chan = 1, note = 40, vel = 70 })
          , (480, MI.NoteOff { chan = 1, note = 40, vel = 0 })
          , (0, MI.Meta MI.EndOfTrack) ] ] }

  (* ------------------------------------------------------------------ *)
  fun coverage () =
    let
      val () = section "every constructor survives write, writeCompact and both parsers"
      val each =
        [ ("NoteOff", MI.NoteOff { chan = 3, note = 61, vel = 12 })
        , ("NoteOn", MI.NoteOn { chan = 3, note = 61, vel = 99 })
        , ("KeyPressure", MI.KeyPressure { chan = 15, note = 0, pressure = 127 })
        , ("ControlChange", MI.ControlChange { chan = 1, ctrl = 7, value = 100 })
        , ("ProgramChange", MI.ProgramChange { chan = 9, program = 33 })
        , ("ChannelPressure", MI.ChannelPressure { chan = 2, pressure = 5 })
        , ("PitchBend", MI.PitchBend { chan = 4, value = 8192 })
        , ("SysEx", MI.SysEx (bytes [0x7D, 0x01, 0xF7]))
        , ("SysExEscape", MI.SysExEscape (bytes [0xFA]))
        , ("SequenceNumber", MI.Meta (MI.SequenceNumber 513))
        , ("Text", MI.Meta (MI.Text "plain words"))
        , ("Copyright", MI.Meta (MI.Copyright "nobody"))
        , ("TrackName", MI.Meta (MI.TrackName "left hand"))
        , ("InstrumentName", MI.Meta (MI.InstrumentName "spinet"))
        , ("Lyric", MI.Meta (MI.Lyric "la"))
        , ("Marker", MI.Meta (MI.Marker "verse"))
        , ("CuePoint", MI.Meta (MI.CuePoint "door slams"))
        , ("ChannelPrefix", MI.Meta (MI.ChannelPrefix 11))
        , ("SetTempo", MI.Meta (MI.SetTempo 654321))
        , ("SMPTEOffset", MI.Meta (MI.SMPTEOffset (bytes [1, 2, 3, 4, 5])))
        , ("TimeSignature", MI.Meta (MI.TimeSignature { num = 7, den = 8, clocks = 12, notes32 = 8 }))
        , ("KeySignature", MI.Meta (MI.KeySignature { sf = ~3, minor = true }))
        , ("SequencerSpecific", MI.Meta (MI.SequencerSpecific (bytes [0, 0, 65])))
        , ("UnknownMeta", MI.Meta (MI.UnknownMeta (0x21, bytes [2]))) ]
      val () =
        List.app
          (fn (name, ev) =>
             let val x = { format = 0, division = 96, tracks = [[(5, ev), eot]] }
             in
               check name
                 (MI.parse (MI.write x) = x
                  andalso MI.parse (MI.writeCompact x) = x
                  andalso MI.parseResult (MI.write x) = MI.Ok x
                  andalso MI.parseLenient (MI.write x) = (x, [])
                  andalso MI.validate x = [])
             end)
          each

      val () = section "file-level behaviour that was untested"
      val one = trk (bytes [0x00, 0x90, 0x3C, 0x40] ^ eotBytes)
      val oneTrack = [[(0, MI.NoteOn { chan = 0, note = 60, vel = 64 }), eot]]
      val () = checkInt "SMPTE division bytes E2 50 read as -7600"
                 (~7600, #division (MI.parse (hdr (0, 1, 0xE250) ^ one)))
      val () = check "format 2 passes through"
                 (let val x = { format = 2, division = 96,
                                tracks = [[eot], [(3, MI.Meta (MI.Marker "b")), eot]] }
                  in MI.parse (MI.write x) = x end)
      val longHdr = "MThd" ^ u32 8 ^ u16 0 ^ u16 1 ^ u16 96 ^ bytes [0xAA, 0xBB] ^ one
      val () = check "header length 8: extra bytes skipped"
                 (MI.parse longHdr = { format = 0, division = 96, tracks = oneTrack }
                  andalso MI.parseResult longHdr = MI.Ok (MI.parse longHdr)
                  andalso #2 (MI.parseLenient longHdr) = [])
      val alien = hdr (0, 1, 96) ^ "XFIH" ^ u32 3 ^ "abc" ^ one
      val () = check "unknown chunk skipped"
                 (#tracks (MI.parse alien) = oneTrack
                  andalso MI.parseResult alien = MI.Ok (MI.parse alien)
                  andalso #2 (MI.parseLenient alien) = [])
      val padded = hdr (0, 1, 96) ^ trk (eotBytes ^ bytes [0x00, 0x90, 0x3C])
      val () = check "bytes after EndOfTrack ignored by parse"
                 (#tracks (MI.parse padded) = [[eot]])
      val cancelled = hdr (0, 1, 96)
                      ^ trk (bytes [0x00, 0x90, 0x3C, 0x40, 0x00, 0xFF, 0x06, 0x00,
                                    0x00, 0x3E, 0x40] ^ eotBytes)
      val () = malformedMsg "running status cancelled by a meta event"
                 "running status with no prior status" (fn () => MI.parse cancelled)
      val () = check "readVLQ 80 00 is 0 in two bytes"
                 (MI.readVLQ (bytes [0x80, 0x00]) 0 = SOME (0, 2))
      val () = check "readVLQ FF FF FF 7F is the maximum"
                 (MI.readVLQ (bytes [0xFF, 0xFF, 0xFF, 0x7F]) 0 = SOME (268435455, 4))
      val () = check "readVLQ with five bytes is NONE"
                 (MI.readVLQ (bytes [0x81, 0x80, 0x80, 0x80, 0x00]) 0 = NONE)
      val () = check "readVLQ from the middle"
                 (MI.readVLQ (bytes [0x05, 0x81, 0x00, 0x09]) 1 = SOME (128, 3))
      val () = check "readVLQ at the end of the string is NONE"
                 (MI.readVLQ "a" 1 = NONE)
      val () = malformed "writeVLQ ~1" (fn () => MI.writeVLQ (~1))

      val () = section "every prefix of a valid file"
      val whole = MI.write tune
      val prefixes = List.tabulate (String.size whole, fn n => String.substring (whole, 0, n))
      val () = checkInt "prefixes on which parse raises Malformed (nothing else)"
                 (String.size whole, count (fn p => isMalformed (fn () => MI.parse p)) prefixes)
      val () = checkInt "prefixes on which parseResult returns Err"
                 (String.size whole,
                  count (fn p => case MI.parseResult p of MI.Err _ => true | _ => false) prefixes)
      val () = check "the whole file parses" (MI.parse whole = tune)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun results () =
    let
      val () = section "parseResult: errors with byte offsets"
      val h1 = hdr (0, 1, 96)
      fun body ns = h1 ^ trk (bytes ns)
      val () = checkString "empty input" ("truncated at byte 0", errStr "")
      val () = checkString "13 bytes" ("truncated at byte 13", errStr (String.substring (h1, 0, 13)))
      val () = checkString "no MThd" ("bad header: missing MThd", errStr "RIFFxxxxyyyyzz")
      val () = checkString "header length 5"
                 ("bad header: header too short", errStr ("MThd" ^ u32 5 ^ "123456"))
      val () = checkString "header length past the end"
                 ("truncated at byte 14", errStr ("MThd" ^ u32 7 ^ "123456"))
      val () = checkString "header length with the top bit set"
                 ("truncated at byte 14",
                  errStr ("MThd" ^ bytes [0x80, 0, 0, 6] ^ "123456"))
      val () = checkString "two tracks declared, none present"
                 ("bad header: fewer tracks than declared", errStr (hdr (1, 2, 96)))
      val () = checkString "chunk length past the end"
                 ("truncated at byte 26", errStr (h1 ^ "MTrk" ^ u32 9 ^ eotBytes))
      val () = checkString "track body of one byte" ("truncated at byte 23", errStr (body [0x00]))
      val () = checkString "note cut off by its chunk"
                 ("truncated at byte 25", errStr (body [0x00, 0x90, 0x3C]))
      val () = checkString "sysex longer than its chunk"
                 ("truncated at byte 26", errStr (body [0x00, 0xF0, 0x05, 0x01]))
      val () = checkString "status byte where data belongs"
                 ("bad event at byte 24: data byte >= 0x80",
                  errStr (body [0x00, 0x90, 0xFF, 0x2F, 0x00, 0xFF, 0x2F, 0x00]))
      val () = checkString "data byte with no status before it"
                 ("bad event at byte 23: running status with no prior status",
                  errStr (body [0x00, 0x3C, 0x40]))
      val () = checkString "status F1"
                 ("bad event at byte 23: unexpected status byte 241",
                  errStr (body [0x00, 0xF1, 0x00]))
      val () = checkString "a meta event cancels running status"
                 ("bad event at byte 31: running status with no prior status",
                  errStr (body [0x00, 0x90, 0x3C, 0x40, 0x00, 0xFF, 0x06, 0x00,
                                0x00, 0x3E, 0x40, 0x00, 0xFF, 0x2F, 0x00]))
      val () = checkString "a sysex event cancels running status"
                 ("bad event at byte 30: running status with no prior status",
                  errStr (body [0x00, 0x90, 0x3C, 0x40, 0x00, 0xF7, 0x00,
                                0x00, 0x3E, 0x40, 0x00, 0xFF, 0x2F, 0x00]))
      val () = check "running status carries across channel events"
                 (MI.parseResult (body [0x00, 0x90, 0x3C, 0x40, 0x05, 0x3E, 0x41,
                                        0x00, 0xFF, 0x2F, 0x00])
                  = MI.Ok { format = 0, division = 96,
                            tracks = [[ (0, MI.NoteOn { chan = 0, note = 60, vel = 64 })
                                      , (5, MI.NoteOn { chan = 0, note = 62, vel = 65 })
                                      , eot ]] })
      val () = checkString "five-byte delta-time"
                 ("bad event at byte 22: variable-length quantity over four bytes",
                  errStr (body [0x81, 0x81, 0x81, 0x81, 0x00, 0xFF, 0x2F, 0x00]))
      val () = checkString "meta type 0x80"
                 ("bad event at byte 24: meta type >= 0x80",
                  errStr (body [0x00, 0xFF, 0x80, 0x00]))
      val () = checkString "event cut off by the chunk, not the file"
                 ("truncated at byte 24",
                  errStr (hdr (1, 2, 96) ^ trk (bytes [0x00, 0x90]) ^ trk eotBytes))
      val () = check "a good file is Ok"
                 (MI.parseResult (MI.write tune) = MI.Ok tune)
      val () = checkString "errorToString Truncated" ("truncated at byte 7", MI.errorToString (MI.Truncated 7))
      val () = checkString "errorToString BadHeader" ("bad header: x", MI.errorToString (MI.BadHeader "x"))
      val () = checkString "errorToString BadEvent"
                 ("bad event at byte 9: y", MI.errorToString (MI.BadEvent (9, "y")))

      val () = section "parseLenient: each repair"
      val note = [0x00, 0x90, 0x3C, 0x40]
      val noteEv = (0, MI.NoteOn { chan = 0, note = 60, vel = 64 })
      fun lenient s = MI.parseLenient s
      val () = check "missing EndOfTrack"
                 (lenient (body note)
                  = ({ format = 0, division = 96, tracks = [[noteEv, eot]] },
                     ["track 0: no EndOfTrack, one was added"]))
      val () = check "empty track chunk"
                 (lenient (body [])
                  = ({ format = 0, division = 96, tracks = [[eot]] },
                     ["track 0: no EndOfTrack, one was added"]))
      val () = check "fewer tracks than declared"
                 (lenient (hdr (1, 3, 96) ^ trk eotBytes)
                  = ({ format = 1, division = 96, tracks = [[eot]] },
                     ["header declares 3 tracks, found 1"]))
      val () = check "fewer tracks than declared, with stray bytes"
                 (#2 (lenient (hdr (1, 2, 96) ^ trk eotBytes ^ "MTr"))
                  = ["header declares 2 tracks, found 1",
                     "3 bytes after the last track ignored"])
      val () = check "chunk length past the end of the input"
                 (lenient (h1 ^ "MTrk" ^ u32 100 ^ bytes note ^ eotBytes)
                  = ({ format = 0, division = 96, tracks = [[noteEv, eot]] },
                     ["chunk at byte 14: length runs past the end of the input, cut to 8 bytes"]))
      val () = check "chunk length past the end and a cut-off event"
                 (lenient (h1 ^ "MTrk" ^ u32 100 ^ bytes (note @ [0x10, 0x80, 0x3C]))
                  = ({ format = 0, division = 96, tracks = [[noteEv, eot]] },
                     ["chunk at byte 14: length runs past the end of the input, cut to 7 bytes",
                      "track 0: truncated at byte 29; events from byte 26 dropped, EndOfTrack added"]))
      val () = check "bytes after the last track"
                 (lenient (h1 ^ trk eotBytes ^ "junk")
                  = ({ format = 0, division = 96, tracks = [[eot]] },
                     ["4 bytes after the last track ignored"]))
      val () = check "bytes after EndOfTrack inside the chunk"
                 (lenient (h1 ^ trk (eotBytes ^ bytes [0x00, 0x90, 0x3C]))
                  = ({ format = 0, division = 96, tracks = [[eot]] },
                     ["track 0: 3 bytes after EndOfTrack ignored"]))
      val () = check "damaged event in the middle of a track"
                 (lenient (body (note @ [0x00, 0xF1, 0x00, 0xFF, 0x2F, 0x00]))
                  = ({ format = 0, division = 96, tracks = [[noteEv, eot]] },
                     ["track 0: bad event at byte 27: unexpected status byte 241; events from byte 26 dropped, EndOfTrack added"]))
      val () = check "the second track is still read after a damaged first one"
                 (lenient (hdr (1, 2, 96) ^ trk (bytes [0x00, 0x3C]) ^ trk (bytes note ^ eotBytes))
                  = ({ format = 1, division = 96, tracks = [[eot], [noteEv, eot]] },
                     ["track 0: bad event at byte 23: running status with no prior status; events from byte 22 dropped, EndOfTrack added"]))
      val () = check "a good file has no warnings"
                 (lenient (MI.write tune) = (tune, []))
      val () = malformedMsg "no header: Malformed" "bad header: missing MThd"
                 (fn () => lenient "not a midi file at all")
      val () = malformedMsg "short input: Malformed" "truncated at byte 3"
                 (fn () => lenient "MTh")

      val () = section "parsers agree on damaged files"
      (* 3000 inputs: a valid file with bytes changed, cut or inserted *)
      fun damage s =
        let
          val n = String.size s
          fun flip s = let val i = rnd (String.size s)
                       in String.substring (s, 0, i) ^ String.str (Char.chr (rnd 256))
                          ^ String.extract (s, i + 1, NONE) end
        in
          case rnd 6 of
              0 => String.substring (s, 0, rnd (n + 1))
            | 1 => let val i = rnd (n + 1)
                   in String.substring (s, 0, i) ^ rndStr 3 ^ String.extract (s, i, NONE) end
            | 2 => s ^ rndStr 4
            | 3 => flip (flip s)
            | _ => flip s
        end
      val inputs =
        List.tabulate (3000, fn k =>
          let val x = rndSmf (12, 300)
              val s = if k mod 2 = 0 then MI.write x else MI.writeCompact x
          in if k mod 10 = 0 then s else damage s end)
      fun agree s =
        (case (tryParse s, MI.parseResult s) of
             (SOME a, MI.Ok b) => a = b
           | (NONE, MI.Err _) => true
           | _ => false) handle _ => false
      val () = checkInt "parseResult = parse on 3000 inputs" (3000, count agree inputs)
      val accepted = count (fn s => tryParse s <> NONE) inputs
      val () = check "the inputs include accepted and rejected files"
                 (accepted > 300 andalso accepted < 2700)
      (* parseLenient: only Malformed may escape; tracks end in EndOfTrack;
         no warnings means the same as parse; where parse succeeds the
         tracks are the same apart from an added EndOfTrack *)
      fun withEot tr = if endsInEot tr then tr else tr @ [eot]
      fun lenientOk s =
        (case (SOME (MI.parseLenient s) handle MI.Malformed _ => NONE) of
             NONE => tryParse s = NONE
           | SOME (x, ws) =>
               all endsInEot (#tracks x)
               andalso (case tryParse s of
                            SOME p => #tracks x = List.map withEot (#tracks p)
                                      andalso #format x = #format p
                                      andalso #division x = #division p
                          | NONE => ws <> [])
               andalso (ws <> [] orelse tryParse s = SOME x)) handle _ => false
      val () = checkInt "parseLenient properties on 3000 inputs" (3000, count lenientOk inputs)
      val repaired =
        count (fn s => (tryParse s = NONE andalso (ignore (MI.parseLenient s); true))
                       handle _ => false) inputs
      val () = check "parseLenient reads files that parse rejects" (repaired > 300)
      (* arbitrary bytes *)
      val noise = List.tabulate (2000, fn k =>
                    (if k mod 2 = 0 then "MThd" ^ u32 6 else "") ^ rndStr 40)
      val () = checkInt "parseResult = parse on 2000 random strings" (2000, count agree noise)
      val () = checkInt "parseLenient on 2000 random strings" (2000, count lenientOk noise)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun validation () =
    let
      val () = section "validate: messages"
      fun v (fmt, dv, trs) = MI.validate { format = fmt, division = dv, tracks = trs }
      fun one ev = v (1, 96, [[(0, ev), eot]])
      val () = checkStringList "a good file" ([], MI.validate tune)
      val () = checkStringList "format 0 with two tracks"
                 (["format 0 file has 2 tracks, expected 1"], v (0, 96, [[eot], [eot]]))
      val () = checkStringList "format 0 with no track"
                 (["format 0 file has 0 tracks, expected 1"], v (0, 96, []))
      val () = checkStringList "format 3" (["format 3 is not 0, 1 or 2"], v (3, 96, []))
      val () = checkStringList "format -1" (["format ~1 outside 0..65535"], v (~1, 96, []))
      val () = checkStringList "division 0" (["division is 0"], v (1, 0, []))
      val () = checkStringList "division 40000"
                 (["division 40000 reads back as ~25536"], v (1, 40000, []))
      val () = checkStringList "division 70000"
                 (["division 70000 outside ~32768..65535"], v (1, 70000, []))
      val () = checkStringList "SMPTE division with 26 frames and 0 ticks"
                 (["SMPTE division with 26 frames per second, expected 24, 25, 29 or 30",
                   "SMPTE division with 0 ticks per frame"],
                  v (1, MI.divisionToInt (MI.SMPTE { fps = 26, ticksPerFrame = 0 }), []))
      val () = checkStringList "SMPTE division 25 x 40" ([], v (1, ~6360, []))
      val () = checkStringList "empty track"
                 (["track 0: does not end with EndOfTrack"], v (1, 96, [[]]))
      val () = checkStringList "no EndOfTrack, second track"
                 (["track 1: does not end with EndOfTrack"],
                  v (1, 96, [[eot], [(0, MI.Meta (MI.Text "a"))]]))
      val () = checkStringList "event after EndOfTrack"
                 (["track 0, event 0: EndOfTrack before the end of the track"],
                  v (1, 96, [[eot, (0, MI.Meta (MI.Text "a")), eot]]))
      val () = checkStringList "tempo 0" (["track 0, event 0: tempo 0"], one (MI.Meta (MI.SetTempo 0)))
      val () = checkStringList "tempo too large"
                 (["track 0, event 0: tempo 16777216 outside 0..16777215"],
                  one (MI.Meta (MI.SetTempo 16777216)))
      val () = checkStringList "channel, note and velocity"
                 (["track 0, event 0: channel 16 outside 0..15",
                   "track 0, event 0: note 128 outside 0..127",
                   "track 0, event 0: velocity ~1 outside 0..127"],
                  one (MI.NoteOn { chan = 16, note = 128, vel = ~1 }))
      val () = checkStringList "NoteOff velocity"
                 (["track 0, event 0: velocity 200 outside 0..127"],
                  one (MI.NoteOff { chan = 0, note = 1, vel = 200 }))
      val () = checkStringList "key pressure"
                 (["track 0, event 0: pressure 128 outside 0..127"],
                  one (MI.KeyPressure { chan = 0, note = 1, pressure = 128 }))
      val () = checkStringList "controller and value"
                 (["track 0, event 0: controller 128 outside 0..127",
                   "track 0, event 0: value 128 outside 0..127"],
                  one (MI.ControlChange { chan = 0, ctrl = 128, value = 128 }))
      val () = checkStringList "program"
                 (["track 0, event 0: program ~5 outside 0..127"],
                  one (MI.ProgramChange { chan = 0, program = ~5 }))
      val () = checkStringList "channel pressure"
                 (["track 0, event 0: channel ~1 outside 0..15",
                   "track 0, event 0: pressure 300 outside 0..127"],
                  one (MI.ChannelPressure { chan = ~1, pressure = 300 }))
      val () = checkStringList "pitch bend"
                 (["track 0, event 0: pitch bend 16384 outside 0..16383"],
                  one (MI.PitchBend { chan = 0, value = 16384 }))
      val () = checkStringList "sequence number"
                 (["track 0, event 0: sequence number 65536 outside 0..65535"],
                  one (MI.Meta (MI.SequenceNumber 65536)))
      val () = checkStringList "channel prefix"
                 (["track 0, event 0: channel prefix 16 outside 0..15"],
                  one (MI.Meta (MI.ChannelPrefix 16)))
      val () = checkStringList "SMPTE offset length"
                 (["track 0, event 0: SMPTE offset payload of 2 bytes, expected 5"],
                  one (MI.Meta (MI.SMPTEOffset "ab")))
      val () = checkStringList "time signature"
                 (["track 0, event 0: time signature numerator 256 outside 0..255",
                   "track 0, event 0: time signature denominator 6 is not a power of two in 1..2^30",
                   "track 0, event 0: time signature clocks ~1 outside 0..255",
                   "track 0, event 0: time signature notes32 999 outside 0..255"],
                  one (MI.Meta (MI.TimeSignature { num = 256, den = 6, clocks = ~1, notes32 = 999 })))
      val () = checkStringList "time signature denominator 0"
                 (["track 0, event 0: time signature denominator 0 is not a power of two in 1..2^30"],
                  one (MI.Meta (MI.TimeSignature { num = 4, den = 0, clocks = 24, notes32 = 8 })))
      val () = checkStringList "time signature denominator 2^30 is fine"
                 ([], one (MI.Meta (MI.TimeSignature { num = 4, den = 1073741824, clocks = 24, notes32 = 8 })))
      val () = checkStringList "key signature"
                 (["track 0, event 0: key signature 8 outside ~7..7"],
                  one (MI.Meta (MI.KeySignature { sf = 8, minor = false })))
      val () = checkStringList "key signature -8"
                 (["track 0, event 0: key signature ~8 outside ~7..7"],
                  one (MI.Meta (MI.KeySignature { sf = ~8, minor = true })))
      val () = checkStringList "key signatures -7 and 7"
                 ([], v (1, 96, [[(0, MI.Meta (MI.KeySignature { sf = ~7, minor = true })),
                                  (0, MI.Meta (MI.KeySignature { sf = 7, minor = false })), eot]]))
      val () = checkStringList "meta type"
                 (["track 0, event 0: meta type 128 outside 0..127"],
                  one (MI.Meta (MI.UnknownMeta (128, ""))))
      val () = checkStringList "delta-time, third event of second track"
                 (["track 1, event 2: delta-time ~1 outside 0..268435455",
                   "track 1, event 3: delta-time 268435456 outside 0..268435455"],
                  v (1, 96, [[eot], [(0, MI.Meta (MI.Text "")), (0, MI.Meta (MI.Text "")),
                                     (~1, MI.Meta (MI.Text "")), (268435456, MI.Meta MI.EndOfTrack)]]))

      val () = section "validate against write on 2000 files"
      val badEvents =
        [ MI.NoteOn { chan = 16, note = 1, vel = 1 }
        , MI.NoteOff { chan = 0, note = 128, vel = 1 }
        , MI.KeyPressure { chan = 0, note = 1, pressure = ~1 }
        , MI.ControlChange { chan = ~1, ctrl = 1, value = 1 }
        , MI.ProgramChange { chan = 0, program = 128 }
        , MI.ChannelPressure { chan = 0, pressure = 128 }
        , MI.PitchBend { chan = 0, value = 16384 }
        , MI.Meta (MI.SequenceNumber ~1)
        , MI.Meta (MI.ChannelPrefix 256)
        , MI.Meta (MI.SetTempo 16777216)
        , MI.Meta (MI.TimeSignature { num = 4, den = 12, clocks = 24, notes32 = 8 })
        , MI.Meta (MI.TimeSignature { num = 4, den = 4, clocks = 256, notes32 = 8 })
        , MI.Meta (MI.KeySignature { sf = 200, minor = false })
        , MI.Meta (MI.UnknownMeta (~1, "")) ]
      fun spoil (x as { format, division, tracks } : MI.smf) : MI.smf =
        case rnd 5 of
            0 => { format = 65536 + rnd 5, division = division, tracks = tracks }
          | 1 => { format = format, division = 65536 + rnd 5, tracks = tracks }
          | 2 => { format = format, division = division,
                   tracks = [(0x10000000, MI.Meta (MI.Text "late")), eot] :: tracks }
          | _ => { format = format, division = division,
                   tracks = tracks @ [[(rnd 9, List.nth (badEvents, rnd (List.length badEvents))), eot]] }
      val files = List.tabulate (2000, fn k =>
                    let val x = rndSmf (10, 500) in if k mod 2 = 0 then x else spoil x end)
      fun writes x = (ignore (MI.write x); true) handle MI.Malformed _ => false
      fun consistent x =
        (if List.null (MI.validate x)
         then writes x andalso MI.parse (MI.write x) = x
         else true) andalso (writes x orelse not (List.null (MI.validate x)))
      val () = checkInt "validate = [] implies write and parse give the file back"
                 (2000, count consistent files)
      val () = checkInt "files that validate accepts" (1000, count (List.null o MI.validate) files)
      val () = checkInt "files that write rejects" (1000, count (not o writes) files)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun compact () =
    let
      val () = section "writeCompact"
      val tr = [ (0, MI.NoteOn { chan = 0, note = 60, vel = 64 })
               , (10, MI.NoteOn { chan = 0, note = 62, vel = 64 })
               , (10, MI.NoteOn { chan = 1, note = 62, vel = 64 })
               , (10, MI.NoteOn { chan = 1, note = 60, vel = 0 })
               , (0, MI.Meta (MI.Marker ""))
               , (0, MI.NoteOn { chan = 1, note = 61, vel = 1 })
               , (0, MI.SysEx "")
               , (0, MI.NoteOn { chan = 1, note = 61, vel = 0 })
               , (0, MI.NoteOn { chan = 1, note = 63, vel = 0 })
               , eot ]
      val x = { format = 0, division = 96, tracks = [tr] }
      val () = checkString "bytes of a track that repeats its status"
                 ("4D 54 68 64 00 00 00 06 00 00 00 01 00 60 4D 54 72 6B 00 00 00 24 "
                  ^ "00 90 3C 40 0A 3E 40 0A 91 3E 40 0A 3C 00 00 FF 06 00 00 91 3D 01 "
                  ^ "00 F0 00 00 91 3D 00 00 3F 00 00 FF 2F 00",
                  MI.toHex (MI.writeCompact x))
      val () = check "parses to the same value" (MI.parse (MI.writeCompact x) = x)
      val () = checkInt "three status bytes shorter than write"
                 (String.size (MI.write x) - 3, String.size (MI.writeCompact x))
      val () = check "running status does not carry into the next track"
                 (let val y = { format = 1, division = 96,
                                tracks = [[(0, MI.ProgramChange { chan = 2, program = 1 })],
                                          [(0, MI.ProgramChange { chan = 2, program = 1 }), eot]] }
                  in MI.writeCompact y = MI.write y end)
      val () = check "no tracks" (MI.writeCompact { format = 1, division = 96, tracks = [] }
                                  = hdr (1, 0, 96))
      val () = malformedMsg "rejects what write rejects" "write: channel out of range"
                 (fn () => MI.writeCompact { format = 0, division = 96,
                                             tracks = [[(0, MI.NoteOn { chan = 16, note = 0, vel = 0 })]] })
      val () = malformedMsg "rejects a bad header field" "write: format out of range"
                 (fn () => MI.writeCompact { format = ~1, division = 96, tracks = [] })
      val files = List.tabulate (1000, fn _ => rndSmf (30, 400))
      val () = checkInt "1000 files: same parse as write, never longer"
                 (1000, count (fn f =>
                                 let val a = MI.write f val b = MI.writeCompact f
                                 in MI.parse b = f andalso MI.parse a = f
                                    andalso String.size b <= String.size a end) files)
      val () = check "many of them are shorter"
                 (count (fn f => String.size (MI.writeCompact f) < String.size (MI.write f)) files > 300)

      val () = section "parseBytes and writeBytes"
      val v = MI.writeBytes tune
      val () = checkInt "writeBytes length" (String.size (MI.write tune), Word8Vector.length v)
      val () = check "writeBytes holds the bytes of write" (Byte.bytesToString v = MI.write tune)
      val () = check "parseBytes reads them back" (MI.parseBytes v = tune)
      val () = check "parseBytes of the bytes of writeCompact"
                 (MI.parseBytes (Byte.stringToBytes (MI.writeCompact tune)) = tune)
      val cutFile = String.concat [hdr (0, 1, 96), "MTrk", u32 4, bytes [0x00, 0x90, 0x3C]]
      val () = malformed "parseBytes of a file cut by one byte"
                 (fn () => MI.parseBytes (Byte.stringToBytes cutFile))
      val () = malformed "parseBytes of an empty vector"
                 (fn () => MI.parseBytes (Word8Vector.fromList []))

      val () = section "eventToString and metaToString"
      fun es (want, ev) = checkString want (want, MI.eventToString ev)
      val () = es ("NoteOff {chan=1, note=2, vel=3}", MI.NoteOff { chan = 1, note = 2, vel = 3 })
      val () = es ("NoteOn {chan=0, note=60, vel=96}", MI.NoteOn { chan = 0, note = 60, vel = 96 })
      val () = es ("KeyPressure {chan=4, note=5, pressure=6}",
                   MI.KeyPressure { chan = 4, note = 5, pressure = 6 })
      val () = es ("ControlChange {chan=7, ctrl=8, value=9}",
                   MI.ControlChange { chan = 7, ctrl = 8, value = 9 })
      val () = es ("ProgramChange {chan=10, program=11}", MI.ProgramChange { chan = 10, program = 11 })
      val () = es ("ChannelPressure {chan=12, pressure=13}",
                   MI.ChannelPressure { chan = 12, pressure = 13 })
      val () = es ("PitchBend {chan=14, value=8192}", MI.PitchBend { chan = 14, value = 8192 })
      val () = es ("SysEx [7E 00 F7]", MI.SysEx (bytes [0x7E, 0, 0xF7]))
      val () = es ("SysEx []", MI.SysEx "")
      val () = es ("SysExEscape [FA]", MI.SysExEscape (bytes [0xFA]))
      val () = es ("Meta (SequenceNumber 7)", MI.Meta (MI.SequenceNumber 7))
      val () = es ("Meta (Text \"a \\\"b\\\" \\\\ c\")", MI.Meta (MI.Text "a \"b\" \\ c"))
      val () = es ("Meta (Copyright \"\\x00\\x1F ~\\x7F\\xFF\")",
                   MI.Meta (MI.Copyright (bytes [0, 31, 32, 126, 127, 255])))
      val () = es ("Meta (TrackName \"t\")", MI.Meta (MI.TrackName "t"))
      val () = es ("Meta (InstrumentName \"i\")", MI.Meta (MI.InstrumentName "i"))
      val () = es ("Meta (Lyric \"l\")", MI.Meta (MI.Lyric "l"))
      val () = es ("Meta (Marker \"m\")", MI.Meta (MI.Marker "m"))
      val () = es ("Meta (CuePoint \"c\")", MI.Meta (MI.CuePoint "c"))
      val () = es ("Meta (ChannelPrefix 3)", MI.Meta (MI.ChannelPrefix 3))
      val () = es ("Meta (EndOfTrack)", MI.Meta MI.EndOfTrack)
      val () = es ("Meta (SetTempo 500000)", MI.Meta (MI.SetTempo 500000))
      val () = es ("Meta (SMPTEOffset [01 02 03 04 05])", MI.Meta (MI.SMPTEOffset (bytes [1, 2, 3, 4, 5])))
      val () = es ("Meta (TimeSignature {num=6, den=8, clocks=36, notes32=8})",
                   MI.Meta (MI.TimeSignature { num = 6, den = 8, clocks = 36, notes32 = 8 }))
      val () = es ("Meta (KeySignature {sf=~2, minor=true})",
                   MI.Meta (MI.KeySignature { sf = ~2, minor = true }))
      val () = es ("Meta (SequencerSpecific [00 41])", MI.Meta (MI.SequencerSpecific (bytes [0, 65])))
      val () = es ("Meta (UnknownMeta (33, [02]))", MI.Meta (MI.UnknownMeta (33, bytes [2])))
      val () = checkString "metaToString" ("SetTempo 1", MI.metaToString (MI.SetTempo 1))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun divisions () =
    let
      val () = section "division"
      val () = check "96 is PPQ 96" (MI.divisionOf 96 = SOME (MI.PPQ 96))
      val () = check "1 and 32767 are PPQ"
                 (MI.divisionOf 1 = SOME (MI.PPQ 1) andalso MI.divisionOf 32767 = SOME (MI.PPQ 32767))
      val () = check "-7600 is 30 frames of 80 ticks"
                 (MI.divisionOf (~7600) = SOME (MI.SMPTE { fps = 30, ticksPerFrame = 80 }))
      val () = check "-6360 is 25 frames of 40 ticks"
                 (MI.divisionOf (~6360) = SOME (MI.SMPTE { fps = 25, ticksPerFrame = 40 }))
      val () = check "-32768 is 128 frames of 0 ticks"
                 (MI.divisionOf (~32768) = SOME (MI.SMPTE { fps = 128, ticksPerFrame = 0 }))
      val () = check "-1 is 1 frame of 255 ticks"
                 (MI.divisionOf (~1) = SOME (MI.SMPTE { fps = 1, ticksPerFrame = 255 }))
      val () = check "0, 32768 and -32769 are NONE"
                 (MI.divisionOf 0 = NONE andalso MI.divisionOf 32768 = NONE
                  andalso MI.divisionOf (~32769) = NONE)
      val () = checkInt "divisionToInt of 24 x 100" (~6044, MI.divisionToInt (MI.SMPTE { fps = 24, ticksPerFrame = 100 }))
      val () = checkInt "divisionToInt PPQ" (480, MI.divisionToInt (MI.PPQ 480))
      val () = checkInt "divisionToInt (divisionOf d) = d for all 65535 values"
                 (65535,
                  let fun go (d, n) =
                        if d > 32767 then n
                        else if d = 0 then go (1, n)
                        else go (d + 1,
                                 case MI.divisionOf d of
                                     SOME v => if MI.divisionToInt v = d then n + 1 else n
                                   | NONE => n)
                  in go (~32768, 0) end)
      val () = check "the file bytes agree with divisionToInt"
                 (String.substring (MI.write { format = 1, tracks = [],
                                               division = MI.divisionToInt (MI.SMPTE { fps = 29, ticksPerFrame = 4 }) },
                                    12, 2) = bytes [0xE3, 0x04])
      val () = malformed "PPQ 0" (fn () => MI.divisionToInt (MI.PPQ 0))
      val () = malformed "PPQ 32768" (fn () => MI.divisionToInt (MI.PPQ 32768))
      val () = malformed "0 frames" (fn () => MI.divisionToInt (MI.SMPTE { fps = 0, ticksPerFrame = 1 }))
      val () = malformed "129 frames" (fn () => MI.divisionToInt (MI.SMPTE { fps = 129, ticksPerFrame = 1 }))
      val () = malformed "256 ticks per frame"
                 (fn () => MI.divisionToInt (MI.SMPTE { fps = 25, ticksPerFrame = 256 }))
      val () = malformed "-1 ticks per frame"
                 (fn () => MI.divisionToInt (MI.SMPTE { fps = 25, ticksPerFrame = ~1 }))

      val () = section "SMPTE offset"
      val () = check "five bytes"
                 (MI.smpteOffset (bytes [1, 59, 58, 29, 99])
                  = SOME { hr = 1, mn = 59, se = 58, fr = 29, ff = 99 })
      val () = check "four or six bytes are NONE"
                 (MI.smpteOffset "abcd" = NONE andalso MI.smpteOffset "abcdef" = NONE
                  andalso MI.smpteOffset "" = NONE)
      val () = check "smpteOffsetBytes"
                 (MI.smpteOffsetBytes { hr = 255, mn = 0, se = 7, fr = 8, ff = 9 }
                  = SOME (bytes [255, 0, 7, 8, 9]))
      val () = check "a field of 256 or -1 is NONE"
                 (MI.smpteOffsetBytes { hr = 256, mn = 0, se = 0, fr = 0, ff = 0 } = NONE
                  andalso MI.smpteOffsetBytes { hr = 0, mn = 0, se = 0, fr = 0, ff = ~1 } = NONE
                  andalso MI.smpteOffsetBytes { hr = 0, mn = 0, se = 256, fr = 0, ff = 0 } = NONE)
      val () = checkInt "round trip of 500 payloads"
                 (500, count (fn _ =>
                                let val s = bytes [rnd 256, rnd 256, rnd 256, rnd 256, rnd 256]
                                in case MI.smpteOffset s of
                                       SOME r => MI.smpteOffsetBytes r = SOME s
                                     | NONE => false
                                end) (List.tabulate (500, fn k => k)))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun timing () =
    let
      val () = section "absolute time"
      val t1 = List.nth (#tracks tune, 1)
      val () = checkStringList "toAbsolute"
                 ([ "0 NoteOn {chan=0, note=60, vel=90}"
                  , "480 NoteOn {chan=0, note=64, vel=90}"
                  , "480 NoteOff {chan=0, note=60, vel=0}"
                  , "960 NoteOff {chan=0, note=64, vel=0}"
                  , "1920 Meta (SetTempo 1000000)"
                  , "1920 NoteOn {chan=1, note=40, vel=70}"
                  , "2400 NoteOff {chan=1, note=40, vel=0}"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute t1))
      val () = check "toAbsolute []" (MI.toAbsolute [] = [])
      val () = check "fromAbsolute (toAbsolute t) = t" (MI.fromAbsolute (MI.toAbsolute t1) = t1)
      val a = MI.Meta (MI.Text "a") and b = MI.Meta (MI.Text "b")
      val c = MI.Meta (MI.Text "c") and d = MI.Meta (MI.Text "d")
      val () = check "fromAbsolute sorts and keeps the order of equal ticks"
                 (MI.fromAbsolute [(30, a), (10, b), (30, c), (0, d), (10, a), (30, b)]
                  = [(0, d), (10, b), (0, a), (20, a), (0, c), (0, b)])
      val () = check "fromAbsolute []" (MI.fromAbsolute [] = [])
      val () = malformedMsg "fromAbsolute with a negative tick" "negative tick"
                 (fn () => MI.fromAbsolute [(5, a), (~1, b)])
      val () = malformedMsg "toAbsolute with a negative delta" "negative delta-time"
                 (fn () => MI.toAbsolute [(5, a), (~1, b)])
      val big = 0x0FFFFFFF
      val eight = List.tabulate (8, fn _ => (big, a))
      val () = checkInt "eight largest deltas still fit" (2147483640, #1 (List.last (MI.toAbsolute eight)))
      val () = malformedMsg "nine do not" "tick above 2^31-1"
                 (fn () => MI.toAbsolute (eight @ [(big, a)]))
      val () = checkInt "a tick of exactly 2^31-1"
                 (2147483647, #1 (List.last (MI.toAbsolute (eight @ [(7, a)]))))
      val () = malformed "one more tick" (fn () => MI.toAbsolute (eight @ [(8, a)]))
      val tracks500 = List.tabulate (500, fn _ => rndTrack (rnd 40, 1000))
      val () = checkInt "round trip of 500 tracks"
                 (500, count (fn t => MI.fromAbsolute (MI.toAbsolute t) = t) tracks500)
      val () = checkInt "fromAbsolute of reversed input is a stable sort (500 tracks)"
                 (500, count (fn t =>
                                let val abs = MI.toAbsolute t
                                    val back = MI.toAbsolute (MI.fromAbsolute (List.rev abs))
                                    fun ticks xs = List.map #1 xs
                                    (* equal ticks come out in reversed-input order *)
                                    fun groups ([], cur, acc) = List.concat (List.rev (cur :: acc))
                                      | groups ((x as (tk, _)) :: r, cur, acc) =
                                          (case cur of
                                               (t0, _) :: _ => if t0 = tk then groups (r, x :: cur, acc)
                                                               else groups (r, [x], cur :: acc)
                                             | [] => groups (r, [x], acc))
                                in ticks back = ticks abs
                                   andalso List.rev back = groups (List.rev abs, [], [])
                                end) tracks500)

      val () = section "tempo map"
      fun mapStr m = String.concatWith " " (List.map (fn (t, us) => Int.toString t ^ ":" ^ Int.toString us) m)
      val () = checkString "two tracks, three tempi"
                 ("0:500000 960:250000 1920:1000000", mapStr (MI.tempoMap tune))
      val () = checkString "no tempo event: the default"
                 ("0:500000", mapStr (MI.tempoMap { format = 1, division = 96, tracks = [[eot]] }))
      val () = checkString "no tracks" ("0:500000", mapStr (MI.tempoMap { format = 1, division = 96, tracks = [] }))
      val () = checkString "first tempo after tick 0: the default comes first"
                 ("0:500000 10:400000",
                  mapStr (MI.tempoMap { format = 0, division = 96,
                                        tracks = [[(10, MI.Meta (MI.SetTempo 400000)), eot]] }))
      val () = checkString "same tick: the later track and the later event win"
                 ("0:3 5:6",
                  mapStr (MI.tempoMap { format = 1, division = 96,
                                        tracks = [ [(0, MI.Meta (MI.SetTempo 1)), (0, MI.Meta (MI.SetTempo 2)),
                                                    (5, MI.Meta (MI.SetTempo 4))]
                                                 , [(0, MI.Meta (MI.SetTempo 3)), (5, MI.Meta (MI.SetTempo 5)),
                                                    (0, MI.Meta (MI.SetTempo 6))] ] }))
      val () = malformed "negative delta" (fn () => MI.tempoMap { format = 0, division = 96, tracks = [[(~1, a)]] })

      val () = section "ticks and microseconds"
      (* tune: 480 ticks a quarter; 500000 us until tick 960, 250000 us
         until tick 1920, then 1000000 us *)
      val toUs = MI.tickToMicros tune
      val toTick = MI.microsToTick tune
      fun us (name, want, tick) = checkString name (want, IntInf.toString (toUs tick))
      val () = us ("tick 0", "0", 0)
      val () = us ("tick 1 is 1041 and two thirds, rounded down", "1041", 1)
      val () = us ("tick 480 is one quarter note", "500000", 480)
      val () = us ("tick 960, first tempo change", "1000000", 960)
      val () = us ("tick 961", "1000520", 961)
      val () = us ("tick 1920, second tempo change", "1500000", 1920)
      val () = us ("tick 2400", "2500000", 2400)
      val () = us ("tick 1000000, far past the end", "2080833333", 1000000)
      fun tk (name, want, micros) = checkInt name (want, toTick (IntInf.fromInt micros))
      val () = tk ("0 us", 0, 0)
      val () = tk ("1040 us is still tick 0", 0, 1040)
      val () = tk ("1041 us is tick 1", 1, 1041)
      val () = tk ("999999 us is tick 959", 959, 999999)
      val () = tk ("1000000 us is tick 960", 960, 1000000)
      val () = tk ("1499999 us is tick 1919", 1919, 1499999)
      val () = tk ("1500000 us is tick 1920", 1920, 1500000)
      val () = tk ("2500000 us is tick 2400", 2400, 2500000)
      val () = checkInt "durationTicks" (2400, MI.durationTicks tune)
      val () = checkString "durationMicros" ("2500000", IntInf.toString (MI.durationMicros tune))
      val () = checkInt "durationTicks without tracks" (0, MI.durationTicks { format = 1, division = 96, tracks = [] })
      val () = checkString "past 2^31 microseconds"
                 ("36028794854703105",
                  IntInf.toString
                    (MI.tickToMicros { format = 0, division = 1,
                                       tracks = [[(0, MI.Meta (MI.SetTempo 16777215))]] } 2147483647))
      val slow = { format = 0, division = 1, tracks = [[(0, MI.Meta (MI.SetTempo 16777215))]] }
      val () = checkInt "the inverse of that" (2147483647, MI.microsToTick slow (valOf (IntInf.fromString "36028794854703105")))
      val () = checkInt "microsToTick stops at 2^31-1"
                 (2147483647, MI.microsToTick tune (valOf (IntInf.fromString "99999999999999999999")))
      val () = checkInt "tempo 0 at the end: every later tick is at the same time"
                 (2147483647,
                  MI.microsToTick { format = 0, division = 96,
                                    tracks = [[(96, MI.Meta (MI.SetTempo 0))]] } 500000)
      val () = checkInt "tempo 0 at the end: just before it"
                 (95, MI.microsToTick { format = 0, division = 96,
                                        tracks = [[(96, MI.Meta (MI.SetTempo 0))]] } 499999)
      val () = malformedMsg "negative tick" "negative tick" (fn () => toUs (~1))
      val () = malformedMsg "negative time" "negative time" (fn () => toTick (IntInf.fromInt (~1)))
      val () = malformedMsg "division 0" "division is not a valid time base"
                 (fn () => MI.tickToMicros { format = 0, division = 0, tracks = [] } 5)
      val () = malformedMsg "division 0, microsToTick" "division is not a valid time base"
                 (fn () => MI.microsToTick { format = 0, division = 0, tracks = [] } 5)
      val () = malformedMsg "division 40000" "division is not a valid time base"
                 (fn () => MI.durationMicros { format = 0, division = 40000, tracks = [] })
      val () = check "a bad division raises only when a tick is given"
                 ((ignore (MI.tickToMicros { format = 0, division = 0, tracks = [] }); true)
                  handle _ => false)
      val () = malformedMsg "negative delta in a track" "negative delta-time"
                 (fn () => MI.tickToMicros { format = 0, division = 96, tracks = [[(~1, a)]] } 5)
      (* SMPTE time bases ignore tempo events *)
      fun smpte (fps, tpf) =
        { format = 0, division = MI.divisionToInt (MI.SMPTE { fps = fps, ticksPerFrame = tpf }),
          tracks = [[(0, MI.Meta (MI.SetTempo 123456)), (5000, MI.Meta MI.EndOfTrack)]] }
      val () = checkString "30 x 80: 2400 ticks a second" ("1000000", IntInf.toString (MI.tickToMicros (smpte (30, 80)) 2400))
      val () = checkString "25 x 40: tick 1 is one millisecond" ("1000", IntInf.toString (MI.tickToMicros (smpte (25, 40)) 1))
      val () = checkString "24 x 100: tick 7" ("2916", IntInf.toString (MI.tickToMicros (smpte (24, 100)) 7))
      val () = checkString "29 x 100 is 30000/1001 frames: tick 2997" ("999999", IntInf.toString (MI.tickToMicros (smpte (29, 100)) 2997))
      val () = checkString "29 x 100: tick 3000" ("1001000", IntInf.toString (MI.tickToMicros (smpte (29, 100)) 3000))
      val () = checkInt "25 x 40: 1999 us is tick 1" (1, MI.microsToTick (smpte (25, 40)) 1999)
      val () = checkString "SMPTE durationMicros" ("5000000", IntInf.toString (MI.durationMicros (smpte (25, 40))))
      val () = malformedMsg "SMPTE with 0 ticks per frame" "SMPTE division with 0 ticks per frame"
                 (fn () => MI.tickToMicros (smpte (25, 0)) 1)
      (* inverse laws on random files *)
      fun laws () =
        let
          val x = { format = 1, division = if rnd 5 = 0 then rndDivision () else 1 + rnd 960,
                    tracks = List.tabulate (1 + rnd 3, fn _ => rndTrack (rnd 30, 2000)) }
          val f = MI.tickToMicros x and g = MI.microsToTick x
          fun one _ =
            let
              val t = rnd 100000
              val m = f t
              val back = g m
              val m2 = IntInf.fromInt (rnd 16000000) * IntInf.fromInt (1 + rnd 100)
              val t2 = g m2
            in
              back >= t andalso f back = m
              andalso f t2 <= m2 andalso (t2 = 2147483647 orelse f (t2 + 1) > m2)
              andalso (t = 0 orelse f (t - 1) <= m)
            end
        in
          all one (List.tabulate (20, fn k => k))
        end
      val () = checkInt "inverse laws on 300 files, 20 points each"
                 (300, count (fn _ => laws ()) (List.tabulate (300, fn k => k)))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun trackOps () =
    let
      val () = section "merge"
      val a = MI.Meta (MI.Text "a") and b = MI.Meta (MI.Text "b")
      val c = MI.Meta (MI.Text "c") and d = MI.Meta (MI.Text "d")
      val () = check "merge [] is a lone EndOfTrack" (MI.merge [] = [eot])
      val () = check "merge of empty tracks" (MI.merge [[], []] = [eot])
      val () = checkStringList "two tracks; equal ticks keep track order"
                 ([ "0 Meta (Text \"a\")", "0 Meta (Text \"c\")", "10 Meta (Text \"d\")"
                  , "10 Meta (Text \"b\")", "0 Meta (Text \"d\")", "0 Meta (Text \"a\")"
                  , "5 Meta (EndOfTrack)" ],
                  evStrings (MI.merge [ [(0, a), (20, b), (5, MI.Meta MI.EndOfTrack)]
                                      , [(0, c), (10, d), (10, d), (0, a), (5, MI.Meta MI.EndOfTrack)] ]))
      val () = check "the end is where the longest track ended"
                 (MI.merge [[(7, MI.Meta MI.EndOfTrack)], [(3, a)]] = [(3, a), (4, MI.Meta MI.EndOfTrack)])
      val () = check "merge [t] = t for a well-formed track"
                 (all (fn _ => let val t = rndTrack (rnd 30, 500) in MI.merge [t] = t end)
                      (List.tabulate (200, fn k => k)))
      val () = malformed "negative delta" (fn () => MI.merge [[(~1, a)]])
      val () = check "toFormat0"
                 (MI.toFormat0 tune
                  = { format = 0, division = 480, tracks = [MI.merge (#tracks tune)] })
      val () = checkStringList "toFormat0 of the tune, in ticks"
                 ([ "0 Meta (TrackName \"conductor\")"
                  , "0 Meta (SetTempo 500000)"
                  , "0 NoteOn {chan=0, note=60, vel=90}"
                  , "480 NoteOn {chan=0, note=64, vel=90}"
                  , "480 NoteOff {chan=0, note=60, vel=0}"
                  , "960 Meta (SetTempo 250000)"
                  , "960 NoteOff {chan=0, note=64, vel=0}"
                  , "1920 Meta (SetTempo 1000000)"
                  , "1920 NoteOn {chan=1, note=40, vel=70}"
                  , "2400 NoteOff {chan=1, note=40, vel=0}"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute (hd (#tracks (MI.toFormat0 tune)))))
      val () = check "toFormat0 without tracks"
                 (MI.toFormat0 { format = 1, division = 9, tracks = [] }
                  = { format = 0, division = 9, tracks = [[eot]] })

      val () = section "splitByChannel and toFormat1"
      val mixed = hd (#tracks (MI.toFormat0 tune))
      val parts = MI.splitByChannel mixed
      val () = checkInt "conductor track and two channels" (3, List.length parts)
      val () = checkStringList "first track: meta events"
                 ([ "0 Meta (TrackName \"conductor\")", "0 Meta (SetTempo 500000)"
                  , "960 Meta (SetTempo 250000)", "1920 Meta (SetTempo 1000000)"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute (List.nth (parts, 0))))
      val () = checkStringList "channel 0"
                 ([ "0 NoteOn {chan=0, note=60, vel=90}", "480 NoteOn {chan=0, note=64, vel=90}"
                  , "480 NoteOff {chan=0, note=60, vel=0}", "960 NoteOff {chan=0, note=64, vel=0}"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute (List.nth (parts, 1))))
      val () = checkStringList "channel 1"
                 ([ "1920 NoteOn {chan=1, note=40, vel=70}", "2400 NoteOff {chan=1, note=40, vel=0}"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute (List.nth (parts, 2))))
      val () = check "an empty track splits into one track" (MI.splitByChannel [] = [[eot]])
      val () = check "a channel outside 0..15 stays in the first track"
                 (MI.splitByChannel [(1, MI.NoteOn { chan = 16, note = 1, vel = 1 }),
                                     (1, MI.NoteOn { chan = 15, note = 1, vel = 1 })]
                  = [ [(1, MI.NoteOn { chan = 16, note = 1, vel = 1 }), (1, MI.Meta MI.EndOfTrack)]
                    , [(2, MI.NoteOn { chan = 15, note = 1, vel = 1 }), (0, MI.Meta MI.EndOfTrack)] ])
      val () = check "toFormat1 leaves a format 1 file alone" (MI.toFormat1 tune = tune)
      val () = check "toFormat1 of a format 0 file"
                 (MI.toFormat1 (MI.toFormat0 tune) = { format = 1, division = 480, tracks = parts })
      (* toFormat0 (toFormat1 x): same events, same tick each, and the same
         order within every channel and among the other events *)
      fun sameOrder _ =
        let
          val x = { format = 0, division = 96, tracks = [rndTrack (rnd 60, 50)] }
          val pre = MI.toAbsolute (hd (#tracks x))
          val y = MI.toFormat0 (MI.toFormat1 x)
          val post = MI.toAbsolute (hd (#tracks y))
          fun only p xs = List.filter (fn (_, ev) => p ev) xs
          fun chan k ev = chanOf ev = SOME k
          fun other ev = chanOf ev = NONE
        in
          List.length pre = List.length post
          andalso only other pre = only other post
          andalso all (fn k => only (chan k) pre = only (chan k) post)
                      (List.tabulate (16, fn k => k))
          andalso MI.durationTicks x = MI.durationTicks y
          andalso all endsInEot (#tracks (MI.toFormat1 x))
          andalso MI.validate (MI.toFormat1 x) = []
        end
      val () = checkInt "toFormat0 (toFormat1 x) keeps order per channel (300 files)"
                 (300, count sameOrder (List.tabulate (300, fn k => k)))

      val () = section "filterChannel and concat"
      val () = checkStringList "filterChannel 1"
                 ([ "0 Meta (TrackName \"conductor\")", "0 Meta (SetTempo 500000)"
                  , "960 Meta (SetTempo 250000)", "1920 Meta (SetTempo 1000000)"
                  , "1920 NoteOn {chan=1, note=40, vel=70}", "2400 NoteOff {chan=1, note=40, vel=0}"
                  , "2400 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute (MI.filterChannel 1 mixed)))
      val () = check "filterChannel keeps ticks (300 tracks)"
                 (all (fn _ =>
                         let val t = rndTrack (rnd 40, 100)
                             val k = rnd 3
                         in MI.toAbsolute (MI.filterChannel k t)
                            = List.filter (fn (_, ev) => case chanOf ev of NONE => true | SOME c => c = k)
                                          (MI.toAbsolute t)
                         end) (List.tabulate (300, fn k => k)))
      val () = check "filterChannel []" (MI.filterChannel 0 [] = [])
      val () = malformed "filterChannel with a negative delta"
                 (fn () => MI.filterChannel 0 [(~1, a)])
      val () = check "concat"
                 (MI.concat [(1, a), (2, MI.Meta MI.EndOfTrack)] [(4, b), (8, MI.Meta MI.EndOfTrack)]
                  = [(1, a), (6, b), (8, MI.Meta MI.EndOfTrack)])
      val () = check "concat a [] = a"
                 (MI.concat [(1, a), (2, MI.Meta MI.EndOfTrack)] [] = [(1, a), (2, MI.Meta MI.EndOfTrack)])
      val () = check "concat [] b = b" (MI.concat [] [(4, b)] = [(4, b)])
      val () = check "concat shifts b by the length of a (300 pairs)"
                 (all (fn _ =>
                         let val x = rndTrack (rnd 30, 100) val y = rndTrack (rnd 30, 100)
                             val len = #1 (List.last (MI.toAbsolute x))
                         in MI.toAbsolute (MI.concat x y)
                            = List.filter (fn (_, ev) => not (isEot ev)) (MI.toAbsolute x)
                              @ List.map (fn (t, ev) => (t + len, ev)) (MI.toAbsolute y)
                         end) (List.tabulate (300, fn k => k)))
      val big = 0x0FFFFFFF
      val ends = List.tabulate (8, fn _ => (big, MI.Meta MI.EndOfTrack))
      val () = check "concat: the time of dropped EndOfTrack events adds up"
                 (MI.concat ends [(7, b)] = [(2147483647, b)])
      val () = malformedMsg "concat past tick 2^31-1 inside one delta" "tick above 2^31-1"
                 (fn () => MI.concat ends [(8, b)])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun noteTests () =
    let
      val () = section "notes"
      fun on (dt, c, n, v) = (dt, MI.NoteOn { chan = c, note = n, vel = v })
      fun off (dt, c, n) = (dt, MI.NoteOff { chan = c, note = n, vel = 64 })
      fun ns tr = List.map noteStr (MI.notes tr)
      val () = checkStringList "two notes in a row"
                 (["0/96/0/60/90", "96/48/0/64/80"],
                  ns [on (0, 0, 60, 90), off (96, 0, 60), on (0, 0, 64, 80), off (48, 0, 64), eot])
      val () = checkStringList "overlap on one key: first in, first out"
                 (["0/30/0/60/10", "10/40/0/60/20"],
                  ns [on (0, 0, 60, 10), on (10, 0, 60, 20), off (20, 0, 60), off (20, 0, 60)])
      val () = checkStringList "three deep on one key"
                 (["0/4/2/9/1", "1/4/2/9/2", "2/4/2/9/3"],
                  ns [on (0, 2, 9, 1), on (1, 2, 9, 2), on (1, 2, 9, 3),
                      off (2, 2, 9), off (1, 2, 9), off (1, 2, 9)])
      val () = checkStringList "NoteOn with velocity 0 ends a note"
                 (["5/7/3/1/100"], ns [on (5, 3, 1, 100), on (7, 3, 1, 0), (3, MI.Meta MI.EndOfTrack)])
      val () = checkStringList "a note never ended lasts to the end of the track"
                 (["10/90/0/60/1", "40/60/0/61/2"],
                  ns [on (10, 0, 60, 1), on (30, 0, 61, 2), (60, MI.Meta MI.EndOfTrack)])
      val () = checkStringList "the same key on two channels"
                 (["0/30/0/60/1", "10/10/1/60/2"],
                  ns [on (0, 0, 60, 1), on (10, 1, 60, 2), off (10, 1, 60), off (10, 0, 60)])
      val () = checkStringList "a NoteOff with nothing to end is ignored"
                 (["4/1/0/60/9"], ns [off (1, 0, 60), off (1, 0, 61), on (2, 0, 60, 9), off (1, 0, 60), off (1, 0, 60)])
      val () = checkStringList "channel or key out of range is ignored"
                 ([], ns [on (0, 16, 60, 9), on (0, ~1, 60, 9), on (0, 0, 128, 9), on (0, 0, ~1, 9),
                          off (1, 16, 60), off (1, 0, 128)])
      val () = checkStringList "other events only move the clock"
                 (["3/7/0/1/1"],
                  ns [(3, MI.Meta (MI.Text "")), on (0, 0, 1, 1), (4, MI.SysEx ""),
                      (3, MI.ControlChange { chan = 0, ctrl = 1, value = 1 }), off (0, 0, 1)])
      val () = checkStringList "no notes" ([], ns [eot])
      val () = checkStringList "the tune"
                 (["0/480/0/60/90", "480/480/0/64/90", "1920/480/1/40/70"],
                  ns (hd (#tracks (MI.toFormat0 tune))))
      val () = malformed "negative delta" (fn () => MI.notes [on (~1, 0, 1, 1)])

      val () = section "fromNotes"
      fun n (s, d, c, k, v) : MI.note = { start = s, duration = d, chan = c, note = k, vel = v }
      val () = check "no notes" (MI.fromNotes [] = [eot])
      val () = checkStringList "sorted, ends before starts on one tick"
                 ([ "0 NoteOn {chan=0, note=60, vel=90}"
                  , "0 NoteOn {chan=1, note=40, vel=70}"
                  , "96 NoteOff {chan=0, note=60, vel=0}"
                  , "96 NoteOn {chan=0, note=60, vel=91}"
                  , "192 NoteOff {chan=1, note=40, vel=0}"
                  , "192 NoteOff {chan=0, note=60, vel=0}"
                  , "192 Meta (EndOfTrack)" ],
                  evStrings (MI.toAbsolute
                               (MI.fromNotes [n (96, 96, 0, 60, 91), n (0, 192, 1, 40, 70), n (0, 96, 0, 60, 90)])))
      val () = checkStringList "a zero-length note starts before it ends"
                 ([ "5 NoteOff {chan=0, note=7, vel=0}"
                  , "5 NoteOn {chan=0, note=7, vel=2}"
                  , "5 NoteOff {chan=0, note=7, vel=0}"
                  , "5 Meta (EndOfTrack)" ],
                  List.drop (evStrings (MI.toAbsolute (MI.fromNotes [n (5, 0, 0, 7, 2), n (1, 4, 0, 7, 1)])), 1))
      val () = check "the result is a valid track"
                 (MI.validate { format = 0, division = 96,
                                tracks = [MI.fromNotes [n (96, 96, 0, 60, 91), n (0, 192, 1, 40, 70)]] } = [])
      val () = malformedMsg "channel 16" "fromNotes: channel outside 0..15" (fn () => MI.fromNotes [n (0, 1, 16, 1, 1)])
      val () = malformedMsg "note 128" "fromNotes: note outside 0..127" (fn () => MI.fromNotes [n (0, 1, 0, 128, 1)])
      val () = malformedMsg "velocity 0" "fromNotes: velocity outside 1..127" (fn () => MI.fromNotes [n (0, 1, 0, 1, 0)])
      val () = malformedMsg "velocity 128" "fromNotes: velocity outside 1..127" (fn () => MI.fromNotes [n (0, 1, 0, 1, 128)])
      val () = malformedMsg "negative start" "fromNotes: negative start" (fn () => MI.fromNotes [n (~1, 1, 0, 1, 1)])
      val () = malformedMsg "negative duration" "fromNotes: negative duration" (fn () => MI.fromNotes [n (0, ~1, 0, 1, 1)])
      val () = malformedMsg "end past 2^31-1" "fromNotes: end above 2^31-1"
                 (fn () => MI.fromNotes [n (2147483647, 1, 0, 1, 1)])
      val () = checkStringList "end at exactly 2^31-1"
                 (["2147483646/1/0/1/1"], List.map noteStr (MI.notes (MI.fromNotes [n (2147483646, 1, 0, 1, 1)])))
      (* notes (fromNotes ns) = ns in (start, duration, chan, note, vel)
         order, for notes that do not nest on one channel and key *)
      fun le (a : MI.note, b : MI.note) =
        if #start a <> #start b then #start a < #start b
        else if #duration a <> #duration b then #duration a < #duration b
        else if #chan a <> #chan b then #chan a < #chan b
        else if #note a <> #note b then #note a < #note b
        else #vel a <= #vel b
      fun insert (x, []) = [x]
        | insert (x, y :: ys) = if le (x, y) then x :: y :: ys else y :: insert (x, ys)
      fun sort xs = List.foldl insert [] xs
      fun rndNotes () =
        let
          (* per key a chain of notes, each starting at or after the end
             of the one before; zero lengths and zero gaps included *)
          fun chain (c, k, cursor, left, acc) =
            if left = 0 then acc
            else
              let
                val start = cursor + (if rnd 3 = 0 then 0 else rnd 20)
                val dur = if rnd 4 = 0 then 0 else rnd 30
              in
                chain (c, k, start + dur, left - 1, n (start, dur, c, k, 1 + rnd 127) :: acc)
              end
          fun keys (0, acc) = acc
            | keys (m, acc) = keys (m - 1, chain (rnd 3, 60 + m, rnd 10, rnd 12, acc))
        in
          keys (1 + rnd 5, [])
        end
      val () = checkInt "notes (fromNotes ns) = sorted ns (400 note lists)"
                 (400, count (fn _ => let val xs = rndNotes ()
                                      in MI.notes (MI.fromNotes xs) = sort xs end)
                             (List.tabulate (400, fn k => k)))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun scale () =
    let
      val () = section "inputs of 100000 and more"
      val n = 100000
      val bigTrack : MI.track =
        List.tabulate (n, fn k =>
          case k mod 5 of
              0 => (k mod 3, MI.NoteOn { chan = k div 5 mod 4, note = k mod 128, vel = 1 + k mod 127 })
            | 1 => (1, MI.NoteOn { chan = k div 5 mod 4, note = (k + 7) mod 128, vel = 1 + k mod 127 })
            | 2 => (2, MI.NoteOff { chan = k div 5 mod 4, note = (k - 2) mod 128, vel = 0 })
            | 3 => (0, MI.Meta (MI.SetTempo (400000 + k)))
            | _ => (1, MI.NoteOff { chan = k div 5 mod 4, note = (k + 4) mod 128, vel = 0 }))
        @ [eot]
      val bigFile = { format = 1, division = 480, tracks = [bigTrack, bigTrack] }
      val s = MI.write bigFile
      val sc = MI.writeCompact bigFile
      val () = checkInt "write: bytes" (920038, String.size s)
      val () = checkInt "writeCompact: bytes" (880038, String.size sc)
      val () = check "parseResult of both" (MI.parseResult s = MI.Ok bigFile andalso MI.parseResult sc = MI.Ok bigFile)
      val () = check "parseLenient" (MI.parseLenient sc = (bigFile, []))
      val () = check "parseLenient of a cut file"
                 (List.length (#2 (MI.parseLenient (String.substring (s, 0, String.size s - 3)))) = 2)
      val () = checkStringList "validate" ([], MI.validate bigFile)
      val () = checkInt "validate with a fault in every event"
                 (2 * n + 2,
                  List.length (MI.validate { format = 1, division = 480,
                                             tracks = [List.map (fn (d, ev) => (~1 - d, ev)) bigTrack,
                                                       List.map (fn (d, ev) => (~1 - d, ev)) bigTrack] }))
      val abs = MI.toAbsolute bigTrack
      val () = checkInt "toAbsolute: last tick" (100000, #1 (List.last abs))
      val () = check "fromAbsolute of the reversed list sorts it back"
                 (List.map #1 (MI.toAbsolute (MI.fromAbsolute (List.rev abs))) = List.map #1 abs)
      val () = check "fromAbsolute (toAbsolute t) = t" (MI.fromAbsolute abs = bigTrack)
      val tm = MI.tempoMap bigFile
      val () = checkInt "tempoMap: entries" (20001, List.length tm)
      val f = MI.tickToMicros bigFile and g = MI.microsToTick bigFile
      (* the same sum done the slow way: every segment of the tempo map *)
      fun slow (t, m) =
        let
          fun go ((tk, us) :: (rest as ((nx, _) :: _)), acc : IntInf.int) =
                if tk >= t then acc
                else go (rest, acc + IntInf.fromInt (Int.min (t, nx) - tk) * IntInf.fromInt us)
            | go ([(tk, us)], acc) =
                if tk >= t then acc else acc + IntInf.fromInt (t - tk) * IntInf.fromInt us
            | go ([], acc) = acc
        in
          IntInf.div (go (m, 0), 480)
        end
      val () = checkString "tickToMicros at the end, against a plain sum"
                 (IntInf.toString (slow (100000, tm)), IntInf.toString (f 100000))
      val () = checkString "tickToMicros in the middle, against a plain sum"
                 (IntInf.toString (slow (54321, tm)), IntInf.toString (f 54321))
      val () = checkInt "100000 conversions each way"
                 (n, let fun go (k, ok) =
                           if k >= n then ok
                           else let val t = (k * 7) mod 100001
                                in go (k + 1, if g (f t) >= t then ok + 1 else ok) end
                     in go (0, 0) end)
      val () = checkInt "durationTicks" (100000, MI.durationTicks bigFile)
      val m = MI.merge [bigTrack, bigTrack, bigTrack]
      val () = checkInt "merge of three: events" (3 * n + 1, List.length m)
      val () = checkInt "merge of three: last tick" (100000, #1 (List.last (MI.toAbsolute m)))
      val parts = MI.splitByChannel m
      val () = checkInt "splitByChannel: tracks" (5, List.length parts)
      val () = checkInt "splitByChannel: events"
                 (3 * n + 5, List.foldl (fn (t, k) => k + List.length t) 0 parts)
      val () = checkInt "toFormat1 then toFormat0: events"
                 (3 * n + 1,
                  List.length (hd (#tracks (MI.toFormat0 { format = 1, division = 480, tracks = parts }))))
      val () = checkInt "filterChannel: events" (40001, List.length (MI.filterChannel 2 bigTrack))
      val () = checkInt "concat: last tick"
                 (200000, #1 (List.last (MI.toAbsolute (MI.concat bigTrack bigTrack))))
      val ns = MI.notes bigTrack
      val () = checkInt "notes" (40000, List.length ns)
      val () = checkInt "notes: total duration"
                 (List.foldl (fn (x : MI.note, k) => k + #duration x) 0 ns,
                  List.foldl (fn (x : MI.note, k) => k + #duration x) 0
                             (MI.notes (MI.fromNotes ns)))
      (* 100000 notes sounding on one key, ended in order *)
      val pile = List.tabulate (n, fn k => (1, MI.NoteOn { chan = 0, note = 5, vel = 1 + k mod 127 }))
                 @ List.tabulate (n, fn _ => (1, MI.NoteOff { chan = 0, note = 5, vel = 0 }))
      val piled = MI.notes pile
      val () = check "100000 notes open on one key"
                 (List.length piled = n andalso all (fn (x : MI.note) => #duration x = n) piled)
      val many = List.tabulate (n, fn k => { start = (n - k) * 3, duration = k mod 50,
                                             chan = k mod 16, note = k mod 128, vel = 1 + k mod 127 })
      val tr = MI.fromNotes many
      val () = checkInt "fromNotes: events" (2 * n + 1, List.length tr)
      val () = checkInt "notes of that" (n, List.length (MI.notes tr))
      val long = String.implode (List.tabulate (n, fn k => Char.chr (k mod 256)))
      val () = checkInt "eventToString of a 100000-byte payload"
                 (3 * n + 7, String.size (MI.eventToString (MI.SysEx long)))
      val () = check "a 100000-byte text event"
                 (String.size (MI.metaToString (MI.Text long)) > n)
      val () = checkInt "parseBytes of 1.6 MB"
                 (2, MI.ntracks (MI.parseBytes (MI.writeBytes bigFile)))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun afterReview () =
    let
      fun v tracks = MI.validate { format = 1, division = 96, tracks = tracks }
      fun unk (t, s) = MI.Meta (MI.UnknownMeta (t, s))
      val on0 = MI.NoteOn { chan = 0, note = 60, vel = 100 }
      val on1 = MI.NoteOn { chan = 1, note = 1, vel = 1 }

      val () = section "validate: UnknownMeta that reads back as another event"
      val hidden = { format = 1, division = 480, tracks = [[(0, unk (0x2F, "")), (0, on0), eot]] }
      val () = checkStringList "type 2F before the end of a track"
                 (["track 0, event 0: UnknownMeta of type 47 reads back as a different event",
                   "track 0, event 0: EndOfTrack before the end of the track"],
                  MI.validate hidden)
      val () = check "the events after it are lost in the file"
                 (#tracks (MI.parse (MI.write hidden)) = [[eot]])
      val () = checkStringList "type 2F at the end of a track"
                 (["track 0, event 1: UnknownMeta of type 47 reads back as a different event"],
                  v [[(0, on0), (0, unk (0x2F, ""))]])
      fun flagged (t, s) = not (List.null (v [[(0, unk (t, s)), eot]]))
      val () = check "every type that parse decodes, with a full payload"
                 (all (fn t => flagged (t, "\001\001\001\001\001"))
                      [0, 1, 2, 3, 4, 5, 6, 7, 0x20, 0x2F, 0x51, 0x54, 0x58, 0x59, 0x7F])
      val () = check "payloads too short to decode stay UnknownMeta"
                 (not (List.exists flagged
                         [(0, "a"), (0x20, ""), (0x51, "ab"), (0x58, "abc"), (0x59, "a"),
                          (0x58, "\004\031\024\008"), (0x60, "abcde")]))
      fun roundTrips _ =
        let
          val t = rnd 128
          val x = { format = 1, division = 96,
                    tracks = [[(0, unk (t, rndStr 6)), (1, on0), eot]] }
        in
          List.null (MI.validate x) = (MI.parse (MI.write x) = x)
        end
      val () = checkInt "validate = [] exactly when the file reads back equal (3000 UnknownMeta)"
                 (3000, count roundTrips (List.tabulate (3000, fn k => k)))

      val () = section "ten tempi"
      (* 100 ticks a quarter; from tick 100k on a tick lasts 1000(k+1) us *)
      val ten = { format = 1, division = 100,
                  tracks = [List.tabulate (10, fn k =>
                              (if k = 0 then 0 else 100, MI.Meta (MI.SetTempo (100000 * (k + 1)))))] }
      val toUs = MI.tickToMicros ten
      val toTick = MI.microsToTick ten
      fun table (name, want, ticks) =
        checkStringList name (List.map Int.toString want, List.map (IntInf.toString o toUs) ticks)
      fun back (name, want, times) =
        checkStringList name (List.map Int.toString want,
                              List.map (Int.toString o toTick o IntInf.fromInt) times)
      val changes = [0, 100, 200, 300, 400, 500, 600, 700, 800, 900]
      val prior = [99, 199, 299, 399, 499, 599, 699, 799, 899]
      val after = [1, 101, 201, 301, 401, 501, 601, 701, 801, 901]
      val atChange = [0, 100000, 300000, 600000, 1000000, 1500000, 2100000, 2800000, 3600000, 4500000]
      val atBefore = [99000, 298000, 597000, 996000, 1495000, 2094000, 2793000, 3592000, 4491000]
      val atAfter = [1000, 102000, 303000, 604000, 1005000, 1506000, 2107000, 2808000, 3609000, 4510000]
      val () = table ("time of each tempo change", atChange, changes)
      val () = table ("time one tick before each", atBefore, prior)
      val () = table ("time one tick after each", atAfter, after)
      val () = back ("tick at the time of each change", changes, atChange)
      val () = back ("tick 1 us before each change", prior, List.map (fn t => t - 1) (tl atChange))
      val () = back ("tick at the time before each", prior, atBefore)
      val () = back ("tick at the time after each", after, atAfter)
      val () = back ("tick 1 us before that", changes, List.map (fn t => t - 1) atAfter)

      val () = section "format 2"
      val two = { format = 2, division = 96,
                  tracks = [ [(0, MI.Meta (MI.SetTempo 400000)), (10, on0), eot]
                           , [(5, on1), (0, MI.Meta (MI.SetTempo 300000)), (20, MI.Meta MI.EndOfTrack)] ] }
      val () = check "toFormat1 puts the sequences on one timeline"
                 (MI.toFormat1 two
                  = { format = 1, division = 96,
                      tracks = [ [(0, MI.Meta (MI.SetTempo 400000)), (5, MI.Meta (MI.SetTempo 300000)),
                                  (20, MI.Meta MI.EndOfTrack)]
                               , [(10, on0), (15, MI.Meta MI.EndOfTrack)]
                               , [(5, on1), (20, MI.Meta MI.EndOfTrack)] ] })
      val () = check "tempoMap of the whole file mixes them"
                 (MI.tempoMap two = [(0, 400000), (5, 300000)])
      val () = check "tempoMap of one sequence at a time"
                 (List.map (fn t => MI.tempoMap { format = 0, division = 96, tracks = [t] }) (#tracks two)
                  = [[(0, 400000)], [(0, 500000), (5, 300000)]])

      val () = section "negative tempo"
      fun tempi (dv, ts) = { format = 1, division = dv,
                             tracks = [List.map (fn (d, us) => (d, MI.Meta (MI.SetTempo us))) ts] }
      val neg = tempi (480, [(0, 500000), (10, ~500000), (10, 250000)])
      val () = malformedMsg "tickToMicros" "negative tempo" (fn () => MI.tickToMicros neg 5)
      val () = malformedMsg "microsToTick" "negative tempo" (fn () => MI.microsToTick neg (IntInf.fromInt 5))
      val () = malformedMsg "durationMicros" "negative tempo" (fn () => MI.durationMicros neg)
      val () = check "tempoMap returns it as it is"
                 (MI.tempoMap neg = [(0, 500000), (10, ~500000), (20, 250000)])
      val () = checkString "replaced on the same tick: not used"
                 ("1000", IntInf.toString (MI.tickToMicros (tempi (100, [(0, ~1), (0, 100000)])) 1))
      val () = checkString "an SMPTE time base ignores it"
                 ("1000", IntInf.toString (MI.tickToMicros (tempi (~25 * 256 + 40, [(0, ~1)])) 1))

      val () = section "tick and delta-time limits of the track operations"
      val big = 0x0FFFFFFF
      val long = List.tabulate (9, fn _ => (big, on0))      (* ends past tick 2^31-1 *)
      val () = malformedMsg "toAbsolute checks ticks" "tick above 2^31-1" (fn () => MI.toAbsolute long)
      val () = check "filterChannel checks only the sums it forms" (MI.filterChannel 0 long = long)
      val () = check "concat too" (MI.concat long [(1, #2 eot)] = long @ [(1, #2 eot)])
      val () = malformedMsg "filterChannel, a sum past the limit" "tick above 2^31-1"
                 (fn () => MI.filterChannel 1 long)
      fun tooLong (name, tracks) =
        let val x = { format = 1, division = 480, tracks = tracks }
        in
          check (name ^ ": validate reports the delta-time") (not (List.null (MI.validate x)));
          malformed (name ^ ": write rejects it") (fn () => MI.write x)
        end
      val gap = [(big, on1), (big, on0), eot]
      val () = check "filterChannel can return a delta-time over 0x0FFFFFFF"
                 (MI.filterChannel 0 gap = [(2 * big, on0), eot])
      val () = tooLong ("filterChannel", [MI.filterChannel 0 gap])
      val () = tooLong ("splitByChannel", MI.splitByChannel gap)
      val () = tooLong ("fromNotes", [MI.fromNotes [{ start = 2147483647, duration = 0,
                                                      chan = 0, note = 1, vel = 1 }]])

      val () = section "parseLenient: running status after a meta event"
      val () = checkStringList "counts as damage"
                 (["track 0: bad event at byte 31: running status with no prior status; "
                   ^ "events from byte 30 dropped, EndOfTrack added"],
                  #2 (MI.parseLenient
                        (hdr (1, 1, 96)
                         ^ trk (bytes [0, 0x90, 60, 100, 0, 0xFF, 1, 0, 0, 60, 0, 0, 0xFF, 0x2F, 0]))))
    in
      ()
    end

  fun runAll () =
    ( coverage (); results (); validation (); compact (); divisions ()
    ; timing (); trackOps (); noteTests (); scale (); afterReview () )
end
