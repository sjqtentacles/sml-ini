(* test_getset.sml -- get/set semantics, including overwriting, creating new
   keys/sections, and position preservation. *)

structure GetSetTests =
struct
  open Support
  structure I = Ini

  fun run () =
    let
      val () = Harness.section "set creates a new section and key"
      val a = I.set I.empty {section = "s", key = "k"} "v"
      val () = checkOpt "value readable after set"
                 (SOME "v", I.get a {section = "s", key = "k"})
      val () = Harness.checkStringList "new section appears"
                 (["s"], I.sections a)

      val () = Harness.section "set overwrites existing key (last write wins)"
      val o0 = I.set I.empty {section = "s", key = "k"} "first"
      val o1 = I.set o0 {section = "s", key = "k"} "second"
      val () = checkOpt "overwritten value"
                 (SOME "second", I.get o1 {section = "s", key = "k"})
      val () = checkPairs "no duplicate key after overwrite"
                 (["k=second"], I.keys o1 "s")

      val () = Harness.section "overwrite preserves key position"
      val p0 = I.set (I.set (I.set I.empty
                       {section = "s", key = "a"} "1")
                       {section = "s", key = "b"} "2")
                       {section = "s", key = "c"} "3"
      val p1 = I.set p0 {section = "s", key = "b"} "22"
      val () = checkPairs "b stays in the middle"
                 (["a=1", "b=22", "c=3"], I.keys p1 "s")

      val () = Harness.section "set appends a new key to an existing section"
      val ap = I.set p0 {section = "s", key = "d"} "4"
      val () = checkPairs "d appended at end"
                 (["a=1", "b=2", "c=3", "d=4"], I.keys ap "s")

      val () = Harness.section "set into the global section \"\""
      val g = I.set I.empty {section = "", key = "top"} "level"
      val () = checkOpt "global value set"
                 (SOME "level", I.get g {section = "", key = "top"})
      val () = Harness.checkStringList "global section appears"
                 (["" ], I.sections g)

      val () = Harness.section "set on parsed sample"
      val s1 = I.set sample {section = "server", key = "host"} "localhost"
      val () = checkOpt "host overwritten on sample"
                 (SOME "localhost", I.get s1 {section = "server", key = "host"})
      val () = checkOpt "sibling key untouched"
                 (SOME "8080", I.get s1 {section = "server", key = "port"})
      val () = Harness.checkStringList "section list unchanged by overwrite"
                 (["", "server", "client"], I.sections s1)

      val () = Harness.section "new section appended after existing ones"
      val s2 = I.set sample {section = "extra", key = "x"} "y"
      val () = Harness.checkStringList "extra appended last"
                 (["", "server", "client", "extra"], I.sections s2)

      val () = Harness.section "set rejects text that INI cannot carry"
      fun rejects name (s, k, v) =
        Harness.check name
          ((ignore (I.set I.empty {section = s, key = k} v); false)
           handle I.Invalid _ => true)
      val () = rejects "newline in value" ("s", "k", "a\nb")
      val () = rejects "value that would add a section"
                 ("s", "k", "x\n[admin]\nroot = yes")
      val () = rejects "empty key" ("s", "", "v")
      val () = rejects "= in key" ("s", "a=b", "v")
      val () = rejects "newline in key" ("s", "a\nb", "v")
      val () = rejects "key like a ; comment" ("s", ";k", "v")
      val () = rejects "key like a # comment" ("s", "#k", "v")
      val () = rejects "space before key" ("s", " k", "v")
      val () = rejects "tab after key" ("s", "k\t", "v")
      val () = rejects "newline in section" ("a\nb", "k", "v")
      val () = rejects "space around section" (" a ", "k", "v")
      val () = rejects "blank section" ("  ", "k", "v")
      val () = Harness.check "predicates agree"
                 (I.validSection "" andalso I.validSection "a]b"
                  andalso not (I.validSection "a ")
                  andalso I.validKey "a;b" andalso not (I.validKey "a=b")
                  andalso I.validValue "" andalso not (I.validValue "\n"))
    in
      ()
    end
end
