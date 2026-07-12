(* test_properties.sml -- sml-check property-based tests for sml-ini.

   sml-check is a TEST-only dependency (see ../sml.pkg's require{} block and
   test/sources.mlb's comment); the library itself stays dependency-free. *)

structure PropertyTests =
struct
  open Support
  structure I = Ini

  (* Content equality of two configs: same set of sections (order-
     insensitive -- see below), each holding the same key/value pairs in the
     same order. Order-sensitive on keys *within* a section (that order is
     always preserved), but deliberately order-insensitive on the section
     list itself: `serialize` always emits the global section ("") first
     regardless of where it sits in the internal representation (so that a
     global key `set` *after* a named section still parses back into the
     global section instead of being silently re-attributed to that named
     section -- see ini.sml's `serialize`). A config built by `set`ting a
     named section before the global one therefore legitimately comes back
     from `parse (serialize cfg)` with the global section moved to the
     front; that reordering preserves every key/value pair, which is the
     actual property under test, so this helper does not fail on it. *)
  fun sameElts (xs, ys) =
    List.all (fn x => List.exists (fn y => y = x) ys) xs
    andalso List.all (fn y => List.exists (fn x => x = y) xs) ys
  fun configEq (a, b) =
    sameElts (I.sections a, I.sections b)
    andalso List.all (fn s => I.keys a s = I.keys b s) (I.sections a)

  (* Safe identifiers (lowercase ASCII) for section names and keys: neither
     may contain "]" (section) or "=" (key), and this generator simply never
     produces either. The global section "" is included via a dedicated
     oneof branch. Keys must be non-empty: `parse` deliberately treats a
     line with an empty key ("= v") as unparseable and skips it (ini.sml's
     `applyLine`), even though the abstract `set`/`get` API happily accepts
     an empty key -- so `Ini.set` can build a config `parse` can never
     reproduce from `serialize`d text. That's a genuine asymmetry in the
     documented grammar, not a library bug; the generator avoids it. *)
  val genIdent = Check.stringOf (Check.charRange (#"a", #"z"))
  val genSection = Check.oneof [Check.pure "", genIdent]
  val genKey = Check.map String.implode (Check.nonEmptyListOf (Check.charRange (#"a", #"z")))

  (* Values exercise the full printable-ASCII range (32..126), which
     includes the characters `serialize` must quote/escape: '"', ';', '#',
     and leading/trailing space. Embedded newlines are excluded -- INI is
     line-oriented and the grammar has no multi-line-value escape. *)
  val genValue = Check.stringOf (Check.charRange (Char.chr 32, Char.chr 126))

  fun showTriple (sec, key, v) =
    "{section=\"" ^ sec ^ "\", key=\"" ^ key ^ "\", value=\"" ^ v ^ "\"}"

  fun buildFrom entries =
    List.foldl (fn ((sec, key, v), cfg) => I.set cfg {section = sec, key = key} v)
      I.empty entries

  fun run () =
    let
      val () = Harness.section "sml-check properties"

      (* prop: parse (serialize cfg) preserves every section and every
         key/value pair, for a config built from a generated list of
         (section, key, value) `set` operations (later `set`s legitimately
         overwrite earlier ones for the same section+key -- `configEq`
         compares the resulting config, not the entry list). *)
      val genEntries = Check.listOf (Check.tuple3 (genSection, genKey, genValue))
      val () =
        Harness.check "prop: parse (serialize cfg) preserves sections/keys"
          (case Check.quickCheck
                  (Check.forAll genEntries
                     (fn es => "[" ^ String.concatWith ";" (List.map showTriple es) ^ "]")
                     (fn entries =>
                        let val cfg = buildFrom entries
                        in configEq (cfg, I.parse (I.serialize cfg)) end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: serialize is a fixed point after one round trip: serializing
         twice (with a reparse in between) yields identical text. *)
      val () =
        Harness.check "prop: serialize (parse (serialize cfg)) = serialize cfg"
          (case Check.quickCheck
                  (Check.forAll genEntries
                     (fn es => "[" ^ String.concatWith ";" (List.map showTriple es) ^ "]")
                     (fn entries =>
                        let
                          val cfg = buildFrom entries
                          val once = I.serialize cfg
                          val twice = I.serialize (I.parse once)
                        in once = twice end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: set-then-get returns exactly the value just set. *)
      val () =
        Harness.check "prop: get (set cfg {section,key} v) {section,key} = SOME v"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple3 (genSection, genKey, genValue))
                     showTriple
                     (fn (sec, key, v) =>
                        I.get (I.set I.empty {section = sec, key = key} v)
                              {section = sec, key = key}
                        = SOME v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: a value with special characters (quotes, ';', '#', leading and
         trailing whitespace) survives a full serialize/parse round trip
         byte-for-byte, exercising `serialize`'s auto-quoting decision. *)
      val () =
        Harness.check "prop: value with special chars survives serialize/parse"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple3 (genSection, genKey, genValue))
                     showTriple
                     (fn (sec, key, v) =>
                        let
                          val cfg = I.set I.empty {section = sec, key = key} v
                          val rt = I.parse (I.serialize cfg)
                        in I.get rt {section = sec, key = key} = SOME v end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in
      ()
    end
end
