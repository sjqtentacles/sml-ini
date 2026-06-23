(* demo.sml

   A tour of `sml-ini`: parses a small INI document, inspects it through the
   query API (sections / keys / get), mutates it with `set`, and serializes it
   back out. The output is fully deterministic and byte-identical across MLton
   and Poly/ML -- no clocks, no randomness.

   Build and run with `make example`. *)

structure I = Ini

fun line s = print (s ^ "\n")
fun optStr NONE = "<none>"
  | optStr (SOME s) = "\"" ^ s ^ "\""

val text =
  String.concatWith "\n"
    [ "; sml-ini sample configuration"
    , "title = Demo Config"
    , ""
    , "[server]"
    , "  host = example.com"
    , "  port = 8080"
    , "  # the banner keeps its inner spacing because it is quoted"
    , "  banner = \"  Welcome!  \""
    , ""
    , "[client]"
    , "name = ml client"
    , "retries = 3" ]

val cfg = I.parse text

val () = line "=== sml-ini demo =============================================="
val () = line ""
val () = line "Parsed input"
val () = List.app line (List.map (fn l => "  " ^ l) (String.fields (fn c => c = #"\n") text))
val () = line ""

val () = line "Sections (\"\" is the global bucket)"
val () = line ("  " ^ String.concatWith ", "
                 (List.map (fn s => "\"" ^ s ^ "\"") (I.sections cfg)))
val () = line ""

val () = line "Lookups via get"
val () = line ("  global title   -> " ^ optStr (I.get cfg {section = "", key = "title"}))
val () = line ("  server.host     -> " ^ optStr (I.get cfg {section = "server", key = "host"}))
val () = line ("  server.port     -> " ^ optStr (I.get cfg {section = "server", key = "port"}))
val () = line ("  server.banner   -> " ^ optStr (I.get cfg {section = "server", key = "banner"})
               ^ "   (inner spaces preserved)")
val () = line ("  client.name     -> " ^ optStr (I.get cfg {section = "client", key = "name"}))
val () = line ("  server.missing  -> " ^ optStr (I.get cfg {section = "server", key = "missing"}))
val () = line ""

val () = line "Keys of [server] (in order)"
val () = List.app (fn (k, v) => line ("  " ^ k ^ " = " ^ v)) (I.keys cfg "server")
val () = line ""

val () = line "Mutation with set"
val cfg2 = I.set cfg {section = "server", key = "host"} "localhost"
val cfg3 = I.set cfg2 {section = "server", key = "tls"} "on"
val cfg4 = I.set cfg3 {section = "logging", key = "level"} "debug"
val () = line ("  overwrite host  -> " ^ optStr (I.get cfg4 {section = "server", key = "host"}))
val () = line ("  add server.tls  -> " ^ optStr (I.get cfg4 {section = "server", key = "tls"}))
val () = line ("  new section     -> " ^ String.concatWith ", "
                 (List.map (fn s => "\"" ^ s ^ "\"") (I.sections cfg4)))
val () = line ""

val () = line "Serialized back to INI text"
val () = List.app line (List.map (fn l => "  " ^ l)
                          (String.fields (fn c => c = #"\n") (I.serialize cfg4)))

val () = line "Round-trip is stable: parse (serialize cfg) = cfg"
val rt = I.parse (I.serialize cfg4)
val stable = I.sections rt = I.sections cfg4
             andalso List.all (fn s => I.keys rt s = I.keys cfg4 s) (I.sections cfg4)
val () = line ("  " ^ (if stable then "stable" else "NOT STABLE"))
val () = line "==============================================================="
