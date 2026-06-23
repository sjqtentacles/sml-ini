(* test_comments.sml -- ';' and '#' comments and blank lines are ignored. *)

structure CommentTests =
struct
  open Support
  structure I = Ini

  fun run () =
    let
      val () = Harness.section "whole-line comments ignored"
      val c = I.parse
                (String.concatWith "\n"
                   [ "; semicolon comment"
                   , "# hash comment"
                   , "[s]"
                   , "  ; indented semicolon comment"
                   , "  # indented hash comment"
                   , "k = v" ])
      val () = checkPairs "only real key survives"
                 (["k=v"], I.keys c "s")
      val () = Harness.checkStringList "comment lines add no sections"
                 (["s"], I.sections c)

      val () = Harness.section "blank / whitespace-only lines ignored"
      val b = I.parse "[s]\n\n   \n\t\nk = v\n\n"
      val () = checkPairs "blank lines do not break parsing"
                 (["k=v"], I.keys b "s")

      val () = Harness.section "comment markers inside values are kept"
      val inline = I.parse
                     (String.concatWith "\n"
                        [ "[s]"
                        , "url = http://x/y#frag"
                        , "note = a ; b"
                        , "hash = #notacomment" ])
      val () = checkOpt "'#' kept mid-value"
                 (SOME "http://x/y#frag", I.get inline {section = "s", key = "url"})
      val () = checkOpt "';' kept mid-value"
                 (SOME "a ; b", I.get inline {section = "s", key = "note"})
      (* A value that is only '#...': the line has an '=', so it is a key with a
         value beginning with '#', NOT a comment (comments are first-char). *)
      val () = checkOpt "value may start with '#'"
                 (SOME "#notacomment", I.get inline {section = "s", key = "hash"})

      val () = Harness.section "a line that is only a comment marker"
      val onlyMarker = I.parse "[s]\n;\n#\nk = v\n"
      val () = checkPairs "bare ; and # are comments"
                 (["k=v"], I.keys onlyMarker "s")
    in
      ()
    end
end
