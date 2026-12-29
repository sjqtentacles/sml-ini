(* test_parse.sml -- section / global bucketing, ordering, and structure.

   sample (see Support):
     ; a leading comment
     global_key = global value
     # another comment
                            <- blank
     [server]
       host =   example.com
     port=8080
                            <- blank
     [client]
     name = ml client
     retries = 3 *)

structure ParseTests =
struct
  open Support
  structure I = Ini

  fun run () =
    let
      val () = Harness.section "empty configuration"
      val () = Harness.checkStringList "empty has no sections"
                 ([], I.sections I.empty)
      val () = checkOpt "empty get = NONE"
                 (NONE, I.get I.empty {section = "", key = "anything"})
      val () = Harness.checkStringList "parse \"\" has no sections"
                 ([], I.sections (I.parse ""))

      val () = Harness.section "section ordering (appearance order)"
      val () = Harness.checkStringList "sections = [\"\", server, client]"
                 (["", "server", "client"], I.sections sample)

      val () = Harness.section "global keys bucket into section \"\""
      val () = checkOpt "global_key in \"\""
                 (SOME "global value", I.get sample {section = "", key = "global_key"})
      val () = checkPairs "globals = [global_key]"
                 (["global_key=global value"], I.keys sample "")

      val () = Harness.section "named-section keys bucket correctly"
      val () = checkOpt "server.host"
                 (SOME "example.com", I.get sample {section = "server", key = "host"})
      val () = checkOpt "server.port"
                 (SOME "8080", I.get sample {section = "server", key = "port"})
      val () = checkOpt "client.name"
                 (SOME "ml client", I.get sample {section = "client", key = "name"})
      val () = checkOpt "client.retries"
                 (SOME "3", I.get sample {section = "client", key = "retries"})

      val () = Harness.section "key order within a section is preserved"
      val () = checkPairs "server keys in order"
                 (["host=example.com", "port=8080"], I.keys sample "server")
      val () = checkPairs "client keys in order"
                 (["name=ml client", "retries=3"], I.keys sample "client")

      val () = Harness.section "absent sections and keys"
      val () = Harness.checkStringList "keys of unknown section = []"
                 ([], pairsToFlat (I.keys sample "nope"))
      val () = checkOpt "unknown key in known section = NONE"
                 (NONE, I.get sample {section = "server", key = "missing"})
      val () = checkOpt "key in unknown section = NONE"
                 (NONE, I.get sample {section = "nope", key = "host"})

      val () = Harness.section "no global section when none present"
      val noGlobal = I.parse "[only]\na = 1\n"
      val () = Harness.checkStringList "sections = [only]"
                 (["only"], I.sections noGlobal)
      val () = Harness.checkStringList "no \"\" bucket"
                 ([], pairsToFlat (I.keys noGlobal ""))

      val () = Harness.section "value may contain '=' (split on first only)"
      val eq = I.parse "[s]\nexpr = a = b = c\n"
      val () = checkOpt "value keeps later '='"
                 (SOME "a = b = c", I.get eq {section = "s", key = "expr"})

      val () = Harness.section "CRLF line endings tolerated"
      val crlf = I.parse "[s]\r\nk = v\r\n"
      val () = checkOpt "trailing CR stripped from value"
                 (SOME "v", I.get crlf {section = "s", key = "k"})
      val () = Harness.checkStringList "CRLF section name clean"
                 (["s"], I.sections crlf)

      val () = Harness.section "malformed lines are skipped, not fatal"
      val garbage = I.parse "[s]\nthis line has no equals\nk = v\n"
      val () = checkOpt "good key still parsed"
                 (SOME "v", I.get garbage {section = "s", key = "k"})
      val () = checkPairs "only the valid pair survives"
                 (["k=v"], I.keys garbage "s")

      val () = Harness.section "byte-order mark at the start is ignored"
      val bom = "\239\187\191"
      val b1 = I.parse (bom ^ "[s]\nk = v\n")
      val () = Harness.checkStringList "header on the first line"
                 (["s"], I.sections b1)
      val () = checkOpt "key under it" (SOME "v", I.get b1 {section = "s", key = "k"})
      val () = checkOpt "key on the first line"
                 (SOME "v", I.get (I.parse (bom ^ "k = v")) {section = "", key = "k"})
      val () = Harness.checkStringList "nothing but the mark"
                 ([], I.sections (I.parse bom))
      val () = checkOpt "kept anywhere else"
                 (SOME "v", I.get (I.parse ("\n" ^ bom ^ "k = v"))
                              {section = "", key = bom ^ "k"})
    in
      ()
    end
end
