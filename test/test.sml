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

      (* ---------------- malformed input ---------------- *)
      fun raisesMalformed name f =
        check name ((ignore (f ()); false) handle MI.Malformed _ => true | _ => false)
      fun raw ns = String.implode (List.map Char.chr ns)
      fun header n = "MThd" ^ raw [0, 0, 0, 6, 0, 1, 0, n, 0, 96]
      fun chunk ns = "MTrk" ^ raw [0, 0, 0, List.length ns] ^ raw ns
      val eot = [0, 0xFF, 0x2F, 0]
      fun badTrack name ns =
        raisesMalformed name (fn () => MI.parse (header 1 ^ chunk ns))

      val () = section "truncated events raise Malformed"
      val () = badTrack "no status byte" [0]
      val () = badTrack "one data byte of two" [0, 0x90, 0x3C]
      val () = badTrack "no program number" [0, 0xC0]
      val () = badTrack "sysex shorter than its length" [0, 0xF0, 5, 1]
      val () = badTrack "no meta type" [0, 0xFF]
      val () = badTrack "no meta length" [0, 0xFF, 1]
      val () = badTrack "meta shorter than its length" [0, 0xFF, 1, 3, 65, 65]
      val () = raisesMalformed "event does not read into the next chunk"
                 (fn () => MI.parse (header 2 ^ chunk [0, 0x90] ^ chunk eot))
      val () = raisesMalformed "delta-time does not read into the next chunk"
                 (fn () => MI.parse (header 2 ^ chunk [0x81] ^ chunk eot))
      val () = badTrack "status byte in a data position"
                 ([0, 0x90, 0xFF, 0x2F, 0] @ eot)
      val () = badTrack "second data byte 0x80" ([0, 0x90, 60, 0x80] @ eot)

      val () = badTrack "meta type 0x80" ([0, 0xFF, 0x80, 0] @ eot)
      val () = badTrack "meta type 0xFF" ([0, 0xFF, 0xFF, 0] @ eot)
      val () = check "meta type 0x7F is rewritten unchanged"
                 (let val s = header 1 ^ chunk ([0, 0xFF, 0x7F, 0] @ eot)
                  in MI.write (MI.parse s) = s end)

      val () = section "F7 events and short metas survive a rewrite"
      fun firstEvent ns =
        case #tracks (MI.parse (header 1 ^ chunk (ns @ eot))) of
            [(_, ev) :: _] => SOME ev
          | _ => NONE
      fun reads (name, ns, ev) =
        ( check (name ^ " parses") (firstEvent ns = SOME ev)
        ; check (name ^ " is rewritten unchanged")
            (let val s = header 1 ^ chunk (ns @ eot) in MI.write (MI.parse s) = s end) )
      fun unknown (t, ns) = MI.Meta (MI.UnknownMeta (t, raw ns))
      val () = List.app reads
        [ ("F7 escape", [0, 0xF7, 1, 0xFA], MI.SysExEscape (raw [0xFA]))
        , ("empty F7 escape", [0, 0xF7, 0], MI.SysExEscape "")
        , ("F0 sysex", [0, 0xF0, 2, 0x7E, 0xF7], MI.SysEx (raw [0x7E, 0xF7]))
        , ("tempo of 2 bytes", [0, 0xFF, 0x51, 2, 7, 0xA1], unknown (0x51, [7, 0xA1]))
        , ("tempo of 3 bytes", [0, 0xFF, 0x51, 3, 7, 0xA1, 0x20], MI.Meta (MI.SetTempo 500000))
        , ("empty sequence number", [0, 0xFF, 0, 0], unknown (0, []))
        , ("sequence number of 1 byte", [0, 0xFF, 0, 1, 9], unknown (0, [9]))
        , ("sequence number of 2 bytes", [0, 0xFF, 0, 2, 1, 2], MI.Meta (MI.SequenceNumber 258))
        , ("empty channel prefix", [0, 0xFF, 0x20, 0], unknown (0x20, []))
        , ("channel prefix of 1 byte", [0, 0xFF, 0x20, 1, 5], MI.Meta (MI.ChannelPrefix 5))
        , ("time signature of 3 bytes", [0, 0xFF, 0x58, 3, 4, 2, 24], unknown (0x58, [4, 2, 24]))
        , ("key signature of 1 byte", [0, 0xFF, 0x59, 1, 0], unknown (0x59, [0])) ]
      (* SMF 1.0: a known meta may be longer than expected; ignore the rest *)
      val () = List.app (fn (name, ns, m) => check name (firstEvent ns = SOME (MI.Meta m)))
        [ ("tempo of 4 bytes", [0, 0xFF, 0x51, 4, 7, 0xA1, 0x20, 9], MI.SetTempo 500000)
        , ("sequence number of 3 bytes", [0, 0xFF, 0, 3, 1, 2, 3], MI.SequenceNumber 258)
        , ("channel prefix of 2 bytes", [0, 0xFF, 0x20, 2, 1, 2], MI.ChannelPrefix 1)
        , ("time signature of 5 bytes", [0, 0xFF, 0x58, 5, 4, 2, 24, 8, 9],
           MI.TimeSignature { num = 4, den = 4, clocks = 24, notes32 = 8 })
        , ("key signature of 3 bytes", [0, 0xFF, 0x59, 3, 0, 1, 1],
           MI.KeySignature { sf = 0, minor = true }) ]
      val () = check "a sysex split into F0 and F7 packets"
                 (let
                    val s = { format = 0, division = 1,
                              tracks = [[ (0, MI.SysEx (raw [0x43, 0x12]))
                                        , (5, MI.SysExEscape (raw [0x43, 0xF7]))
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)

      val () = section "lengths and header"
      val () = check "readVLQ: fifth byte -> NONE"
                 (MI.readVLQ (raw [255, 255, 255, 255, 127]) 0 = NONE
                  handle Overflow => false)
      val () = check "readVLQ: 80 80 80 80 00 -> NONE"
                 (MI.readVLQ (raw [128, 128, 128, 128, 0]) 0 = NONE)
      fun withHeaderLen b =
        "MThd" ^ raw (b @ [0, 1, 0, 1, 0, 96]) ^ chunk eot
      fun withTrackLen b = header 1 ^ "MTrk" ^ raw b ^ raw eot
      val () = raisesMalformed "header length 80 00 00 06"
                 (fn () => MI.parse (withHeaderLen [0x80, 0, 0, 6]))
      val () = raisesMalformed "header length 7F FF FF FF"
                 (fn () => MI.parse (withHeaderLen [0x7F, 255, 255, 255]))
      val () = raisesMalformed "header length 5"
                 (fn () => MI.parse (withHeaderLen [0, 0, 0, 5]))
      val () = check "header length 6"
                 (MI.ntracks (MI.parse (withHeaderLen [0, 0, 0, 6])) = 1)
      val () = check "header length 8 skips two bytes"
                 (MI.ntracks (MI.parse ("MThd" ^ raw [0, 0, 0, 8, 0, 1, 0, 1, 0, 96, 9, 9]
                                        ^ chunk eot)) = 1)
      val () = raisesMalformed "track length 80 00 00 04"
                 (fn () => MI.parse (withTrackLen [0x80, 0, 0, 4]))
      val () = raisesMalformed "track length 7F FF FF FF"
                 (fn () => MI.parse (withTrackLen [0x7F, 255, 255, 255]))
      val () = raisesMalformed "track length one past the end"
                 (fn () => MI.parse (withTrackLen [0, 0, 0, 5]))
      val () = check "track length exact"
                 (MI.ntracks (MI.parse (withTrackLen [0, 0, 0, 4])) = 1)
      val () = raisesMalformed "two tracks declared, none present"
                 (fn () => MI.parse (header 2))
      val () = raisesMalformed "two tracks declared, one present"
                 (fn () => MI.parse (header 2 ^ chunk eot))
      val () = check "no tracks declared" (MI.ntracks (MI.parse (header 0)) = 0)

      val () = section "time signature denominator"
      fun timeSig e = header 1 ^ chunk ([0, 0xFF, 0x58, 4, 4, e, 0x18, 8] @ eot)
      val () = check "exponent 30 -> 2^30"
                 (case #tracks (MI.parse (timeSig 30)) of
                      [(_, MI.Meta (MI.TimeSignature { den, ... })) :: _] =>
                        den = 1073741824
                    | _ => false)
      val () = check "exponent 31 is kept raw"
                 ((case #tracks (MI.parse (timeSig 31)) of
                       [(_, MI.Meta (MI.UnknownMeta (0x58, _))) :: _] => true
                     | _ => false)
                  handle Overflow => false)
      val () = check "exponent 31 is rewritten unchanged"
                 (MI.write (MI.parse (timeSig 31)) = timeSig 31
                  handle Overflow => false)

      (* ---------------- write range checks ---------------- *)
      val () = section "write rejects what the file cannot store"
      fun put ev = MI.write { format = 0, division = 96, tracks = [[(0, ev)]] }
      fun badEvent (name, ev) = raisesMalformed name (fn () => put ev)
      fun ts (num, den) =
        MI.Meta (MI.TimeSignature { num = num, den = den, clocks = 24, notes32 = 8 })
      val () = List.app badEvent
        [ ("channel 16", MI.NoteOff { chan = 16, note = 60, vel = 0 })
        , ("channel -1", MI.NoteOn { chan = ~1, note = 60, vel = 0 })
        , ("note 128", MI.NoteOn { chan = 0, note = 128, vel = 0 })
        , ("velocity 128", MI.NoteOn { chan = 0, note = 0, vel = 128 })
        , ("pressure 128", MI.KeyPressure { chan = 0, note = 0, pressure = 128 })
        , ("controller 128", MI.ControlChange { chan = 0, ctrl = 128, value = 0 })
        , ("program -1", MI.ProgramChange { chan = 0, program = ~1 })
        , ("channel pressure 128", MI.ChannelPressure { chan = 0, pressure = 128 })
        , ("pitch bend 16384", MI.PitchBend { chan = 0, value = 16384 })
        , ("tempo 2^24", MI.Meta (MI.SetTempo 16777216))
        , ("sequence number 65536", MI.Meta (MI.SequenceNumber 65536))
        , ("denominator 6", ts (6, 6))
        , ("denominator 0", ts (4, 0))
        , ("numerator 256", ts (256, 4))
        , ("key signature 128", MI.Meta (MI.KeySignature { sf = 128, minor = false }))
        , ("meta type 128", MI.Meta (MI.UnknownMeta (128, ""))) ]
      val () = raisesMalformed "format 65536"
                 (fn () => MI.write { format = 65536, division = 96, tracks = [] })
      val () = raisesMalformed "division 65536"
                 (fn () => MI.write { format = 0, division = 65536, tracks = [] })
      val () = raisesMalformed "writeVLQ 0x10000000"
                 (fn () => MI.writeVLQ 0x10000000)
      val () = check "largest values round-trip"
                 (let
                    val s = { format = 65535, division = ~32768,
                              tracks = [[ (0x0FFFFFFF, MI.NoteOn { chan = 15, note = 127, vel = 127 })
                                        , (0, MI.PitchBend { chan = 15, value = 16383 })
                                        , (0, MI.Meta (MI.SetTempo 16777215))
                                        , (0, ts (255, 1))
                                        , (0, MI.Meta (MI.UnknownMeta (0x7E, "x")))
                                        , (0, MI.Meta MI.EndOfTrack) ]] }
                  in MI.parse (MI.write s) = s end)

      val () = section "toHex"
      val () = checkString "toHex MThd-ish"
                 ("4D 54 68 64", MI.toHex "MThd")
      val () = checkString "toHex all-zero pair" ("00 00", MI.toHex (bb 0 ^ bb 0))

      (* the functions added later are tested in test_r3.sml *)
      val () = TestsR3.runAll ()
    in
      Harness.run ()
    end

  val run = runAll
end
