(* demo.sml - build a tiny one-track format-0 MIDI file in memory, write it to
   bytes, dump those bytes as hex, then parse them back and describe the
   events. Deterministic: identical output on every run and on both compilers. *)

structure MI = Midi

(* a minimal tune: name + tempo + 4/4 + two notes + end-of-track *)
val track =
  [ (0,  MI.Meta (MI.TrackName "demo"))
  , (0,  MI.Meta (MI.SetTempo 500000))   (* 120 bpm *)
  , (0,  MI.Meta (MI.TimeSignature { num = 4, den = 4, clocks = 24, notes32 = 8 }))
  , (0,  MI.NoteOn  { chan = 0, note = 60, vel = 96 })   (* C4 *)
  , (96, MI.NoteOff { chan = 0, note = 60, vel = 0 })
  , (0,  MI.NoteOn  { chan = 0, note = 64, vel = 96 })   (* E4 *)
  , (96, MI.NoteOff { chan = 0, note = 64, vel = 0 })
  , (0,  MI.Meta MI.EndOfTrack) ]

val smf = { format = 0, division = 96, tracks = [track] }
val bytes = MI.write smf

(* print the bytes 16 per row, like a classic hex dump *)
fun rows (s, i) =
  if i >= String.size s then ()
  else
    let
      val n = Int.min (16, String.size s - i)
      val chunk = String.substring (s, i, n)
    in
      print ("  " ^ MI.toHex chunk ^ "\n");
      rows (s, i + 16)
    end

val () = print ("Tiny format-0 file: " ^ Int.toString (String.size bytes)
                ^ " bytes, " ^ Int.toString (MI.ntracks smf) ^ " track\n")
val () = print "Hex dump:\n"
val () = rows (bytes, 0)

val smf' = MI.parse bytes
fun descMeta m =
  case m of
      MI.TrackName s => "TrackName \"" ^ s ^ "\""
    | MI.SetTempo t => "SetTempo " ^ Int.toString t
    | MI.TimeSignature { num, den, ... } =>
        "TimeSignature " ^ Int.toString num ^ "/" ^ Int.toString den
    | MI.EndOfTrack => "EndOfTrack"
    | _ => "Meta(other)"
fun descEvent ev =
  case ev of
      MI.NoteOn { chan, note, vel } =>
        "NoteOn ch" ^ Int.toString chan ^ " n" ^ Int.toString note
        ^ " v" ^ Int.toString vel
    | MI.NoteOff { chan, note, ... } =>
        "NoteOff ch" ^ Int.toString chan ^ " n" ^ Int.toString note
    | MI.Meta m => descMeta m
    | _ => "event(other)"

val () = print "\nParsed back:\n"
val () = print ("  format=" ^ Int.toString (#format smf')
                ^ " division=" ^ Int.toString (#division smf') ^ "\n")
val () =
  List.app
    (fn (dt, ev) =>
       print ("  +" ^ Int.toString dt ^ "  " ^ descEvent ev ^ "\n"))
    (List.hd (#tracks smf'))

val () = print ("\nround-trip stable: "
                ^ (if MI.parse bytes = smf then "yes" else "no") ^ "\n")
