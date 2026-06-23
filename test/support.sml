(* support.sml -- shared helpers for the sml-ini tests.

   Configuration answers are exact strings and string lists, so comparisons use
   the harness's structural `checkString`/`checkStringList` and a small
   `checkOpt` for `string option`: there is no floating point anywhere in this
   library. The helpers here build a couple of fixed config texts that several
   suites reuse, keeping the per-suite files focused on the assertions. *)

structure Support =
struct
  structure I = Ini

  (* Render a `string option` for assertions. *)
  fun optToString NONE = "NONE"
    | optToString (SOME s) = "SOME \"" ^ s ^ "\""

  fun checkOpt name (expected, actual) =
    Harness.checkString name (optToString expected, optToString actual)

  (* Render the (key, value) pairs of a section as a flat "k=v" string list so
     they can be compared with checkStringList. *)
  fun pairsToFlat ps = List.map (fn (k, v) => k ^ "=" ^ v) ps

  fun checkPairs name (expected, actual) =
    Harness.checkStringList name (expected, pairsToFlat actual)

  (* A representative config reused across suites. Globals before any section,
     two named sections, comments of both flavours, blank lines, and assorted
     whitespace. *)
  val sampleText =
    String.concatWith "\n"
      [ "; a leading comment"
      , "global_key = global value"
      , "# another comment"
      , ""
      , "[server]"
      , "  host =   example.com  "
      , "port=8080"
      , ""
      , "[client]"
      , "name = ml client"
      , "retries = 3" ]

  val sample = I.parse sampleText
end
