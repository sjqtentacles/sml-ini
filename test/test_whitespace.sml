(* test_whitespace.sml -- surrounding whitespace is trimmed on keys, values,
   and section names. *)

structure WhitespaceTests =
struct
  open Support
  structure I = Ini

  fun run () =
    let
      val () = Harness.section "key and value trimmed"
      val w = I.parse "[s]\n   key   =   value   \n"
      val () = checkOpt "value trimmed"
                 (SOME "value", I.get w {section = "s", key = "key"})
      val () = checkPairs "key trimmed"
                 (["key=value"], I.keys w "s")

      val () = Harness.section "tabs trimmed too"
      val t = I.parse "[s]\n\tk\t=\tv\t\n"
      val () = checkOpt "tab-surrounded value trimmed"
                 (SOME "v", I.get t {section = "s", key = "k"})

      val () = Harness.section "section name trimmed"
      val sn = I.parse "[  spaced section  ]\nk = v\n"
      val () = Harness.checkStringList "section name trimmed"
                 (["spaced section"], I.sections sn)
      val () = checkOpt "lookup uses trimmed name"
                 (SOME "v", I.get sn {section = "spaced section", key = "k"})

      val () = Harness.section "empty value yields empty string"
      val e = I.parse "[s]\nk =\n"
      val () = checkOpt "empty value = SOME \"\""
                 (SOME "", I.get e {section = "s", key = "k"})

      val () = Harness.section "internal whitespace in unquoted value kept"
      val i = I.parse "[s]\nk =   a   b   \n"
      val () = checkOpt "interior spaces preserved, edges trimmed"
                 (SOME "a   b", I.get i {section = "s", key = "k"})
    in
      ()
    end
end
