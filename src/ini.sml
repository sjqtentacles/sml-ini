(* ini.sml

   Implementation of `INI` as a pure, opaque `Ini` structure.

   The whole thing is Basis-library `string`/`char` values threaded through
   pure helpers, so results are deterministic and identical under MLton and
   Poly/ML. There is no FFI, no wall-clock, no randomness, and no mutable state.

   Representation
   --------------
   A configuration is an ordered list of sections; each section is a name plus
   an ordered list of (key, value) pairs:

     type t = (string * (string * string) list) list

   "Ordered" means first-appearance order, which is what `sections`, `keys`,
   and `serialize` all rely on. The global section is just an entry whose name
   is the empty string "". Lookups are linear in the number of sections/keys;
   for the modest configs this library targets that is plenty and keeps the
   code dependency-free and obviously pure. *)

structure Ini :> INI =
struct
  type section = string * (string * string) list
  type t = section list

  exception Invalid of string

  val empty : t = []

  (* ---- character / string helpers (ASCII, Basis-only) ---- *)

  fun isWs c = c = #" " orelse c = #"\t" orelse c = #"\r" orelse c = #"\n"

  (* Trim surrounding whitespace (space, tab, CR, LF) from both ends. *)
  fun trim s =
    let
      val n = size s
      fun firstNonWs i = if i < n andalso isWs (String.sub (s, i))
                         then firstNonWs (i + 1) else i
      fun lastNonWs i = if i >= 0 andalso isWs (String.sub (s, i))
                        then lastNonWs (i - 1) else i
      val lo = firstNonWs 0
      val hi = lastNonWs (n - 1)
    in
      if lo > hi then "" else String.substring (s, lo, hi - lo + 1)
    end

  (* Split a string into lines on '\n'. A trailing '\r' (CRLF) is dropped from
     each line by the trimming and the explicit strip in `parseLine`. *)
  fun splitLines s = String.fields (fn c => c = #"\n") s

  (* Index of the first '=' in s, or NONE. *)
  fun firstEq s =
    let
      val n = size s
      fun go i = if i >= n then NONE
                 else if String.sub (s, i) = #"=" then SOME i
                 else go (i + 1)
    in
      go 0
    end

  fun startsWith (s, c) = size s > 0 andalso String.sub (s, 0) = c
  fun endsWith (s, c) = size s > 0 andalso String.sub (s, size s - 1) = c

  (* If a (already trimmed) value is wrapped in matching double quotes, return
     its inner text with the quotes removed and inner whitespace preserved.
     Otherwise return it unchanged. A lone quote (length < 2, or only one end
     quoted) is left verbatim. *)
  fun unquote s =
    if size s >= 2 andalso startsWith (s, #"\"") andalso endsWith (s, #"\"")
    then String.substring (s, 1, size s - 2)
    else s

  (* ---- association-list helpers over sections / pairs ---- *)

  fun pairsOf (cfg : t, name) =
    case List.find (fn (s, _) => s = name) cfg of
      SOME (_, ps) => ps
    | NONE => []

  fun hasSection (cfg : t, name) =
    List.exists (fn (s, _) => s = name) cfg

  (* Set a key within a pair list, preserving the position of an existing key
     and appending a brand-new key at the end. *)
  fun setPair (ps, key, value) =
    let
      fun go [] = [(key, value)]            (* new key: append *)
        | go ((k, v) :: rest) =
            if k = key then (key, value) :: rest    (* overwrite in place *)
            else (k, v) :: go rest
    in
      go ps
    end

  (* Set a key within a section, creating the section (appended last) if absent
     and preserving the order of existing sections. *)
  fun setIn (cfg : t, name, key, value) =
    let
      fun go [] = [(name, [(key, value)])]   (* new section: append *)
        | go ((s, ps) :: rest) =
            if s = name then (s, setPair (ps, key, value)) :: rest
            else (s, ps) :: go rest
    in
      go cfg
    end

  (* ---- parse ---- *)

  (* Strip a single trailing '\r' so CRLF inputs behave like LF. *)
  fun stripCR s = if endsWith (s, #"\r") then String.substring (s, 0, size s - 1) else s

  (* Classify and apply one raw line to (cfg, current-section-name). *)
  fun applyLine (raw, (cfg, cur)) =
    let
      val line = stripCR raw
      val t = trim line
    in
      if t = "" then (cfg, cur)                       (* blank line *)
      else if startsWith (t, #";") orelse startsWith (t, #"#")
      then (cfg, cur)                                 (* whole-line comment *)
      else if startsWith (t, #"[") andalso endsWith (t, #"]")
      then
        let
          val name = trim (String.substring (t, 1, size t - 2))
          (* Opening a section makes it current; record it even if it ends up
             empty so its header still round-trips. Avoid duplicating an
             already-present section. *)
          val cfg' = if hasSection (cfg, name) then cfg else cfg @ [(name, [])]
        in
          (cfg', name)
        end
      else
        case firstEq t of
          NONE => (cfg, cur)                          (* malformed: skip *)
        | SOME i =>
            let
              val key = trim (String.substring (t, 0, i))
              val rawVal = trim (String.substring (t, i + 1, size t - i - 1))
              val value = unquote rawVal
            in
              if key = "" then (cfg, cur)             (* "= v" has no key *)
              else (setIn (cfg, cur, key, value), cur)
            end
    end

  (* UTF-8 byte-order mark, which some editors put at the start of a file. *)
  val bom = "\239\187\191"
  fun hasBom s = String.isPrefix bom s
  fun stripBom s = if hasBom s then String.extract (s, size bom, NONE) else s

  fun parse (input : string) : t =
    let
      val (cfg, _) =
        List.foldl applyLine (empty, "") (splitLines (stripBom input))
    in
      (* Drop a global section that never received a key (it only exists as the
         implicit starting bucket). Named empty sections are kept. *)
      List.filter (fn (s, ps) => s <> "" orelse not (List.null ps)) cfg
    end

  (* ---- get / set / sections / keys ---- *)

  fun get (cfg : t) {section, key} =
    case List.find (fn (s, _) => s = section) cfg of
      NONE => NONE
    | SOME (_, ps) =>
        (case List.find (fn (k, _) => k = key) ps of
           SOME (_, v) => SOME v
         | NONE => NONE)

  (* Text that `serialize` can write so that `parse` reads it back. *)
  fun oneLine s = not (Char.contains s #"\n")
  fun trimmed s = trim s = s

  val validValue = oneLine
  fun validSection s = oneLine s andalso trimmed s
  fun validKey k =
    k <> "" andalso oneLine k andalso trimmed k
    andalso not (Char.contains k #"=")
    andalso not (startsWith (k, #";")) andalso not (startsWith (k, #"#"))

  fun set (cfg : t) {section, key} value =
    if not (validSection section) then raise Invalid "section name"
    else if not (validKey key) then raise Invalid "key"
    else if not (validValue value) then raise Invalid "value"
    else setIn (cfg, section, key, value)

  fun sections (cfg : t) = List.map (fn (s, _) => s) cfg

  fun keys (cfg : t) name = pairsOf (cfg, name)

  (* ---- serialize ---- *)

  fun containsChar (s, pred) =
    let
      val n = size s
      fun go i = i < n andalso (pred (String.sub (s, i)) orelse go (i + 1))
    in
      go 0
    end

  (* A value must be quoted iff round-tripping it unquoted would change it:
     leading/trailing whitespace would be trimmed, and a leading ';'/'#' or an
     embedded carriage return/quote would alter parsing. (`set` keeps newlines
     out.) *)
  fun needsQuote v =
    v <> trim v
    orelse startsWith (v, #";")
    orelse startsWith (v, #"#")
    orelse containsChar (v, fn c => c = #"\r" orelse c = #"\"")

  (* A line that starts with '[' and ends with ']' is a section header, so such
     a key/value pair has its value quoted too. *)
  fun renderPair (k, v) =
    let val likeHeader = startsWith (k, #"[") andalso endsWith (v, #"]")
        val v' = if needsQuote v orelse likeHeader then "\"" ^ v ^ "\"" else v
    in k ^ " = " ^ v' ^ "\n" end

  fun renderSection (name, ps) =
    let
      val body = String.concat (List.map renderPair ps)
    in
      if name = "" then body                 (* globals: no header *)
      else "[" ^ name ^ "]\n" ^ body
    end

  fun serialize (cfg : t) =
    (* Blank line between sections keeps the output readable and parses back
       identically. The global section (name "") must come first regardless
       of where it sits in `cfg`'s internal list order: `parse` only ever
       attributes a key/value line to the global bucket when it precedes any
       "[section]" header, so a global entry that was `set` *after* a named
       section already exists would otherwise serialize after that
       section's "[name]" header and silently get re-attributed to that
       named section on reparse instead of round-tripping to "". `setIn`
       only ever creates at most one "" entry, so this partition is exact. *)
    let
      val (globals, named) = List.partition (fn (s, _) => s = "") cfg
      val text = String.concatWith "\n" (List.map renderSection (globals @ named))
    in
      (* `parse` drops one byte-order mark, so a first key that really starts
         with those bytes needs another in front. *)
      if hasBom text then bom ^ text else text
    end
end
