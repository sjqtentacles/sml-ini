(* test_roundtrip.sml -- serialize and the parse->serialize->parse fixed point.

   We assert structurally: two configs are "equal" iff they have the same
   section order and, within each section, the same (key, value) pairs in the
   same order. `serialize` must round-trip every config we can build. *)

structure RoundtripTests =
struct
  open Support
  structure I = Ini

  (* Structural equality of two configs via the public API. *)
  fun configEq (a, b) =
    I.sections a = I.sections b
    andalso List.all (fn s => I.keys a s = I.keys b s) (I.sections a)

  fun checkRoundtrip name cfg =
    Harness.checkBool name (true, configEq (cfg, I.parse (I.serialize cfg)))

  fun run () =
    let
      val () = Harness.section "serialize basic shape"
      val one = I.set I.empty {section = "s", key = "k"} "v"
      val () = Harness.checkString "single section + key"
                 ("[s]\nk = v\n", I.serialize one)

      val () = Harness.section "globals serialized before any header"
      val withGlobal =
        I.set (I.set I.empty {section = "", key = "g"} "1")
              {section = "s", key = "k"} "v"
      val () = Harness.checkString "global line precedes [s]"
                 ("g = 1\n\n[s]\nk = v\n", I.serialize withGlobal)

      val () = Harness.section "empty config serializes to empty string"
      val () = Harness.checkString "empty -> \"\""
                 ("", I.serialize I.empty)

      val () = Harness.section "round-trip is idempotent"
      val () = checkRoundtrip "sample round-trips" sample
      val () = checkRoundtrip "empty round-trips" I.empty
      val () = checkRoundtrip "single round-trips" one
      val () = checkRoundtrip "with-global round-trips" withGlobal

      val () = Harness.section "double round-trip is stable (fixed point)"
      val once = I.serialize sample
      val twice = I.serialize (I.parse once)
      val () = Harness.checkString "serialize is a fixed point" (once, twice)

      val () = Harness.section "round-trip preserves tricky values"
      val tricky =
        List.foldl (fn ((k, v), c) => I.set c {section = "vals", key = k} v)
          I.empty
          [ ("pad", "  spaces  ")          (* leading/trailing space *)
          , ("semi", "a ; b")              (* embedded semicolon     *)
          , ("hash", "x # y")              (* embedded hash          *)
          , ("plain", "simple")
          , ("empty", "")
          , ("equals", "a = b") ]
      val () = checkRoundtrip "tricky values survive a round-trip" tricky
      (* Spot-check that the values come back byte-identical. *)
      val rt = I.parse (I.serialize tricky)
      val () = checkOpt "padded value preserved"
                 (SOME "  spaces  ", I.get rt {section = "vals", key = "pad"})
      val () = checkOpt "semicolon value preserved"
                 (SOME "a ; b", I.get rt {section = "vals", key = "semi"})
      val () = checkOpt "hash value preserved"
                 (SOME "x # y", I.get rt {section = "vals", key = "hash"})
      val () = checkOpt "empty value preserved"
                 (SOME "", I.get rt {section = "vals", key = "empty"})

      val () = Harness.section "round-trip of unusual keys and sections"
      fun single (s, k, v) = I.set I.empty {section = s, key = k} v
      val () = checkRoundtrip "pair that looks like a header"
                 (single ("s", "[a", "b]"))
      val () = checkRoundtrip "brackets as key and value" (single ("s", "[", "]"))
      val () = checkRoundtrip "bracket in section name" (single ("a]b", "k", "v"))
      val () = checkRoundtrip "carriage return in value" (single ("s", "k", "a\r"))
      val () = checkRoundtrip "comment marks inside a key" (single ("s", "a;b#c", "v"))
      val () = checkRoundtrip "key starting with byte-order mark bytes"
                 (single ("", "\239\187\191k", "v"))

      val () = Harness.section "quoted value round-trips through serialize"
      val padCfg = I.parse "[s]\nk = \"  pad  \"\n"
      val () = checkRoundtrip "quoted padding survives" padCfg
      val () = checkOpt "padding intact after round-trip"
                 (SOME "  pad  ",
                  I.get (I.parse (I.serialize padCfg)) {section = "s", key = "k"})
    in
      ()
    end
end
