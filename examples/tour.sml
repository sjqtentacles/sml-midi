(* tour.sml - the functions added after the first release, on one small
   two-track file: printing, compact writing, tempo map and time
   conversion, notes, merging and splitting tracks, validation, and the
   parsers that report or repair damage. Deterministic: the same output on
   every run and on both compilers. *)

structure Tour =
struct
  structure MI = Midi

  val eot = (0, MI.Meta MI.EndOfTrack)

  (* 480 ticks per quarter note. Track 0 holds the tempo changes, track 1
     a bass line on channel 0 and a bell on channel 9. The bass ends its
     notes with a NoteOn of velocity 0, which lets writeCompact leave out
     repeated status bytes. *)
  val song : MI.smf =
    { format = 1, division = 480,
      tracks =
        [ [ (0, MI.Meta (MI.TrackName "tempo"))
          , (0, MI.Meta (MI.SetTempo 600000))        (* 100 quarters a minute *)
          , (960, MI.Meta (MI.SetTempo 300000))      (* 200 from the third beat *)
          , (960, MI.Meta MI.EndOfTrack) ]
        , [ (0, MI.NoteOn { chan = 0, note = 36, vel = 100 })
          , (480, MI.NoteOn { chan = 0, note = 36, vel = 0 })
          , (0, MI.NoteOn { chan = 0, note = 43, vel = 90 })
          , (240, MI.NoteOn { chan = 9, note = 81, vel = 60 })
          , (240, MI.NoteOn { chan = 0, note = 43, vel = 0 })
          , (0, MI.NoteOn { chan = 0, note = 36, vel = 100 })
          , (960, MI.NoteOn { chan = 0, note = 36, vel = 0 })
          , (0, MI.NoteOff { chan = 9, note = 81, vel = 0 })
          , eot ] ] }

  fun line s = print (s ^ "\n")
  val i = Int.toString

  fun showTrack (tr : MI.track) =
    List.app (fn (tick, ev) => line ("  " ^ StringCvt.padLeft #" " 5 (i tick)
                                     ^ "  " ^ MI.eventToString ev))
             (MI.toAbsolute tr)

  fun run () =
    let
      val () = line "\n--- tour of the later additions ---"
      val () = line ("validate: " ^ i (List.length (MI.validate song)) ^ " problems")
      val () = line ("write: " ^ i (String.size (MI.write song)) ^ " bytes, writeCompact: "
                     ^ i (String.size (MI.writeCompact song)) ^ " bytes, same parse: "
                     ^ Bool.toString (MI.parse (MI.writeCompact song) = MI.parse (MI.write song)))

      val () = line "\nTempo map (tick: microseconds per quarter note):"
      val () = List.app (fn (t, us) => line ("  " ^ i t ^ ": " ^ i us)) (MI.tempoMap song)
      val toMicros = MI.tickToMicros song
      val () = List.app (fn t => line ("  tick " ^ i t ^ " is at "
                                       ^ IntInf.toString (toMicros t) ^ " us"))
                        [0, 480, 960, 1440, 1920]
      val () = line ("  1500000 us is tick " ^ i (MI.microsToTick song 1500000))
      val () = line ("  length: " ^ i (MI.durationTicks song) ^ " ticks, "
                     ^ IntInf.toString (MI.durationMicros song) ^ " us")

      val () = line "\nMerged into one track (format 0), with absolute ticks:"
      val flat = MI.toFormat0 song
      val () = showTrack (hd (#tracks flat))

      val () = line "\nNotes (start, length, channel, key, velocity):"
      val () =
        List.app (fn { start, duration, chan, note, vel } =>
                    line ("  " ^ String.concatWith " " (List.map i [start, duration, chan, note, vel])))
                 (MI.notes (hd (#tracks flat)))

      val () = line "\nSplit again by channel:"
      val () =
        List.app (fn tr => line ("  track of " ^ i (List.length tr) ^ " events, first: "
                                 ^ MI.eventToString (#2 (hd tr))))
                 (#tracks (MI.toFormat1 flat))

      val () = line "\nA file with mistakes:"
      val () =
        List.app (fn m => line ("  " ^ m))
          (MI.validate { format = 0, division = 0,
                         tracks = [ [ (0, MI.NoteOn { chan = 16, note = 60, vel = 200 }) ]
                                  , [ (0, MI.Meta (MI.SetTempo 0)), eot ] ] })

      val () = line "\nThe last five bytes are missing:"
      val bytes = MI.write song
      val cut = String.substring (bytes, 0, String.size bytes - 5)
      val () = line ("  parseResult: "
                     ^ (case MI.parseResult cut of
                            MI.Ok _ => "ok"
                          | MI.Err e => MI.errorToString e))
      val (repaired, warnings) = MI.parseLenient cut
      val () = List.app (fn w => line ("  parseLenient: " ^ w)) warnings
      val () = line ("  tracks read: " ^ i (MI.ntracks repaired) ^ ", events in the second: "
                     ^ i (List.length (List.nth (#tracks repaired, 1))))

      val () = line "\nDivision field:"
      fun showDiv d =
        line ("  " ^ i d ^ " is "
              ^ (case MI.divisionOf d of
                     SOME (MI.PPQ n) => i n ^ " ticks per quarter note"
                   | SOME (MI.SMPTE { fps, ticksPerFrame }) =>
                       i fps ^ " frames per second, " ^ i ticksPerFrame ^ " ticks per frame"
                   | NONE => "not a division"))
      val () = List.app showDiv [480, ~7600, 0]
    in
      ()
    end
end

val () = Tour.run ()
