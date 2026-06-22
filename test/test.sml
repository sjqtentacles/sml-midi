(* Tests for sml-midi. The variable-length-quantity vectors are THE canonical
   examples from the Standard MIDI File specification and must match
   byte-for-byte. The file-level tests build a tiny format-0 file (and a
   format-1 file), write it, parse it back, and assert a structural
   round-trip. *)

structure Tests =
struct
  open Harness
  structure MI = Midi

  (* raw byte literal *)
  fun bb n = String.str (Char.chr n)

  fun substringContains (hay, needle) =
    let
      val nh = String.size hay and nn = String.size needle
      fun at i =
        i + nn <= nh andalso String.substring (hay, i, nn) = needle
      fun go i = i + nn <= nh andalso (at i orelse go (i + 1))
    in
      go 0
    end

  (* the canonical SMF VLQ examples: value, expected hex bytes *)
  val vlqVectors =
    [ (0x00,       "00")
    , (0x40,       "40")
    , (0x7F,       "7F")
    , (0x80,       "81 00")
    , (0x2000,     "C0 00")
    , (0x3FFF,     "FF 7F")
    , (0x100000,   "C0 80 00")
    , (0x1FFFFF,   "FF FF 7F")
    , (0x08000000, "C0 80 80 00")
    , (0x0FFFFFFF, "FF FF FF 7F") ]

  fun runAll () =
    let
      val () = section "VLQ: canonical SMF encode vectors (byte-exact)"
      val () =
        List.app
          (fn (v, hex) =>
             checkString (Int.toString v ^ " -> " ^ hex)
                         (hex, MI.toHex (MI.writeVLQ v)))
          vlqVectors

      val () = section "VLQ: decode of canonical vectors"
      val () =
        List.app
          (fn (v, _) =>
             case MI.readVLQ (MI.writeVLQ v) 0 of
                 SOME (v', _) => checkInt ("decode " ^ Int.toString v) (v, v')
               | NONE => check ("decode " ^ Int.toString v) false)
          vlqVectors

      val () = section "VLQ: round-trip + index advance"
      val rtVals = [0,1,2,127,128,129,255,256,300,16383,16384,2097151,2097152,
                    1234567,268435455]
      val () =
        List.app
          (fn v =>
             let val enc = MI.writeVLQ v
             in case MI.readVLQ enc 0 of
                    SOME (v', i) =>
                      check ("round-trip " ^ Int.toString v)
                            (v' = v andalso i = String.size enc)
                  | NONE => check ("round-trip " ^ Int.toString v) false
             end)
          rtVals
      (* readVLQ should report the index just past the quantity *)
      val () =
        (case MI.readVLQ ((MI.writeVLQ 0x80) ^ "ZZ") 0 of
             SOME (v, i) => check "readVLQ stops at boundary" (v = 0x80 andalso i = 2)
           | NONE => check "readVLQ stops at boundary" false)
      val () =
        (case MI.readVLQ (bb 0x81) 0 of
             NONE => check "readVLQ truncated -> NONE" true
           | SOME _ => check "readVLQ truncated -> NONE" false)

      (* ---------------- a tiny format-0 file ---------------- *)
      val () = section "format-0: build / write / parse round-trip"
      val track0 =
        [ (0,  MI.Meta (MI.TrackName "tune"))
        , (0,  MI.Meta (MI.SetTempo 500000))
        , (0,  MI.Meta (MI.TimeSignature { num = 4, den = 4, clocks = 24, notes32 = 8 }))
        , (0,  MI.NoteOn  { chan = 0, note = 60, vel = 64 })
        , (96, MI.NoteOff { chan = 0, note = 60, vel = 0 })
        , (0,  MI.NoteOn  { chan = 0, note = 67, vel = 100 })
        , (96, MI.NoteOff { chan = 0, note = 67, vel = 0 })
        , (0,  MI.Meta MI.EndOfTrack) ]
      val smf0 = { format = 0, division = 96, tracks = [track0] }
      val bytes0 = MI.write smf0
      val smf0' = MI.parse bytes0

      val () = check "starts with MThd" (String.isPrefix "MThd" bytes0)
      val () = check "contains MTrk" (substringContains (bytes0, "MTrk"))
      val () = checkInt "format preserved" (0, #format smf0')
      val () = checkInt "division preserved" (96, #division smf0')
      val () = checkInt "ntracks = 1" (1, MI.ntracks smf0')
      val () = check "structural round-trip (smf0)" (smf0 = smf0')
      val () = checkInt "header length field = 6"
                 (6, (Char.ord (String.sub (bytes0, 4)) * 16777216
                      + Char.ord (String.sub (bytes0, 5)) * 65536
                      + Char.ord (String.sub (bytes0, 6)) * 256
                      + Char.ord (String.sub (bytes0, 7))))
      val () = checkInt "MThd format byte = 0" (0, Char.ord (String.sub (bytes0, 9)))
      val () = checkInt "MThd ntracks byte = 1" (1, Char.ord (String.sub (bytes0, 11)))

      (* ---------------- a format-1 file ---------------- *)
      val () = section "format-1: multi-track round-trip"
      val conductor =
        [ (0, MI.Meta (MI.TrackName "conductor"))
        , (0, MI.Meta (MI.SetTempo 600000))
        , (0, MI.Meta (MI.KeySignature { sf = ~3, minor = false }))
        , (0, MI.Meta MI.EndOfTrack) ]
      val melody =
        [ (0,  MI.ProgramChange { chan = 0, program = 24 })
        , (0,  MI.ControlChange { chan = 0, ctrl = 7, value = 100 })
        , (0,  MI.NoteOn  { chan = 0, note = 64, vel = 80 })
        , (48, MI.PitchBend { chan = 0, value = 8192 })
        , (48, MI.NoteOff { chan = 0, note = 64, vel = 0 })
        , (0,  MI.Meta MI.EndOfTrack) ]
      val smf1 = { format = 1, division = 480, tracks = [conductor, melody] }
      val bytes1 = MI.write smf1
      val smf1' = MI.parse bytes1
      val () = checkInt "format = 1" (1, #format smf1')
      val () = checkInt "division = 480" (480, #division smf1')
      val () = checkInt "ntracks = 2" (2, MI.ntracks smf1')
      val () = check "structural round-trip (smf1)" (smf1 = smf1')
      val () = check "two MTrk chunks"
                 (let
                    fun count (hay, i, acc) =
                      if i + 4 > String.size hay then acc
                      else if String.substring (hay, i, 4) = "MTrk"
                           then count (hay, i + 4, acc + 1)
                           else count (hay, i + 1, acc)
                  in count (bytes1, 0, 0) = 2 end)

      (* ---------------- running status on parse ---------------- *)
      val () = section "running status (parse)"
      val rsBody =
        bb 0 ^ bb 0x90 ^ bb 60 ^ bb 64    (* NoteOn ch0 60 64 *)
        ^ bb 0 ^ bb 62 ^ bb 100           (* running status: NoteOn ch0 62 100 *)
        ^ bb 10 ^ bb 64 ^ bb 0            (* running status: NoteOn ch0 64 0 *)
        ^ bb 0 ^ bb 0xFF ^ bb 0x2F ^ bb 0 (* EndOfTrack *)
      val rsFile =
        "MThd" ^ bb 0 ^ bb 0 ^ bb 0 ^ bb 6
        ^ bb 0 ^ bb 0 ^ bb 0 ^ bb 1 ^ bb 0 ^ bb 96
        ^ "MTrk" ^ bb 0 ^ bb 0 ^ bb 0 ^ bb (String.size rsBody) ^ rsBody
      val rsParsed = MI.parse rsFile
      val rsExpected =
        { format = 0, division = 96,
          tracks = [[ (0,  MI.NoteOn { chan = 0, note = 60, vel = 64 })
                    , (0,  MI.NoteOn { chan = 0, note = 62, vel = 100 })
                    , (10, MI.NoteOn { chan = 0, note = 64, vel = 0 })
                    , (0,  MI.Meta MI.EndOfTrack) ]] }
      val () = check "running status expands to explicit events" (rsParsed = rsExpected)
      val () = checkInt "running status track length"
                 (4, List.length (List.hd (#tracks rsParsed)))

      (* ---------------- event-level details ---------------- *)
      val () = section "event details"
      val () = check "pitch bend value preserved"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.PitchBend { chan = 3, value = 12345 })
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)
      val () = check "channel pressure + program change round-trip"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.ChannelPressure { chan = 5, pressure = 77 })
                                        , (0, MI.ProgramChange { chan = 5, program = 42 })
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)
      val () = check "sysex round-trip"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.SysEx (bb 0x7E ^ bb 0x7F ^ bb 0x09 ^ bb 0x01 ^ bb 0xF7))
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)
      val () = check "key signature (flats, minor) round-trip"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.Meta (MI.KeySignature { sf = ~2, minor = true }))
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)
      val () = check "lyric + marker meta round-trip"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.Meta (MI.Lyric "la"))
                                        , (0, MI.Meta (MI.Marker "verse"))
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)

      val () = section "toHex"
      val () = checkString "toHex MThd-ish"
                 ("4D 54 68 64", MI.toHex "MThd")
      val () = checkString "toHex all-zero pair" ("00 00", MI.toHex (bb 0 ^ bb 0))
    in
      Harness.run ()
    end

  val run = runAll
end
