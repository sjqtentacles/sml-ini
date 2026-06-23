(* test_quoted.sml -- double-quoted values preserve inner whitespace and let a
   value carry leading/trailing spaces or comment markers verbatim. *)

structure QuotedTests =
struct
  open Support
  structure I = Ini

  fun run () =
    let
      val () = Harness.section "quotes preserve leading/trailing spaces"
      val q = I.parse "[s]\nk = \"  padded  \"\n"
      val () = checkOpt "inner padding kept, quotes removed"
                 (SOME "  padded  ", I.get q {section = "s", key = "k"})

      val () = Harness.section "quotes around an otherwise-empty value"
      val emptyQ = I.parse "[s]\nk = \"\"\n"
      val () = checkOpt "\"\" -> empty string"
                 (SOME "", I.get emptyQ {section = "s", key = "k"})

      val () = Harness.section "single space inside quotes"
      val sp = I.parse "[s]\nk = \" \"\n"
      val () = checkOpt "a lone space survives"
                 (SOME " ", I.get sp {section = "s", key = "k"})

      val () = Harness.section "quoted value may contain comment markers"
      val cm = I.parse "[s]\nk = \"a ; b # c\"\n"
      val () = checkOpt "markers inside quotes kept"
                 (SOME "a ; b # c", I.get cm {section = "s", key = "k"})

      val () = Harness.section "only matching surrounding quotes are stripped"
      (* A leading-but-not-trailing quote is just part of the value (trimmed). *)
      val lead = I.parse "[s]\nk = \"unterminated\n"
      val () = checkOpt "lone leading quote kept verbatim"
                 (SOME "\"unterminated", I.get lead {section = "s", key = "k"})
      (* An inner quote with no surrounding quotes is kept verbatim. *)
      val innerQ = I.parse "[s]\nk = a\"b\n"
      val () = checkOpt "inner quote kept"
                 (SOME "a\"b", I.get innerQ {section = "s", key = "k"})
    in
      ()
    end
end
