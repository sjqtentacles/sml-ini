(* ini.sig

   A small, pure INI configuration-file parser and serializer: text is parsed
   into an ordered collection of named sections, each holding an ordered list
   of key/value pairs, plus a *global* section (named "") that collects any
   keys appearing before the first [section] header.

   Everything is built on Basis-library `string`/`char` values threaded through
   pure helpers, so the structure is deterministic and behaves identically
   under MLton and Poly/ML. There is no FFI, no wall-clock, no ambient
   randomness, and no threads: the same input string always parses to the same
   configuration, and `serialize` always produces byte-identical output.

   Grammar (line-oriented; lines split on "\n", a trailing "\r" is stripped, and
   so is a UTF-8 byte-order mark at the start of the text):
     - A `[name]` line opens a section; subsequent keys land in it. Surrounding
       whitespace around `name` is trimmed.
     - A `key = value` line adds a pair to the current section. The key is the
       text left of the first `=`, the value the text to its right; both are
       trimmed of surrounding whitespace. Re-assigning a key in the same
       section overwrites it (last write wins) while keeping its original
       position.
     - Blank lines (whitespace only) are ignored.
     - A line whose first non-whitespace character is `;` or `#` is a comment
       and is ignored. (Comments are whole-line only; `;`/`#` inside a value
       are kept verbatim.)
     - Any other line (e.g. one with no `=`) is treated as malformed and simply
       skipped. Parsing therefore never fails: `parse` is total.

   Values:
     - An unquoted value is trimmed of surrounding whitespace.
     - A value wrapped in matching double quotes ("...") has the quotes removed
       and its *inner* whitespace preserved exactly; `serialize` re-quotes any
       value that needs it (leading/trailing whitespace, a leading `;` or `#`,
       or an embedded `"` or carriage return) so that
       parse->serialize->parse is stable. A value cannot hold a newline.

   Ordering:
     - `sections` lists section names in first-appearance order. The global
       section "" is included iff it holds at least one key.
     - `keys` lists a section's pairs in first-appearance order.
     - `serialize` emits the global section's keys first (no header), then each
       named section in appearance order, preserving key order throughout. *)

signature INI =
sig
  (* A parsed configuration. Abstract: build it with `parse` (or `empty`). *)
  type t

  (* Raised by `set` on text that INI syntax cannot carry; the argument says
     which part was at fault. *)
  exception Invalid of string

  (* The empty configuration: no sections, no keys. *)
  val empty : t

  (* Parse INI text. Total: malformed lines are skipped, never raised on. *)
  val parse : string -> t

  (* `get cfg {section, key}` is the value bound to `key` in `section`, or NONE
     if either the section or the key is absent. Use section = "" for globals. *)
  val get : t -> {section : string, key : string} -> string option

  (* `set cfg {section, key} v` returns `cfg` with `key` bound to `v` in
     `section`, creating the section (and/or key) if needed. Overwriting an
     existing key keeps its position; a new key is appended; a new section is
     appended after existing sections. Raises `Invalid` unless `section`,
     `key` and `v` satisfy the three predicates below, since `parse` could not
     read the result back from `serialize`. *)
  val set : t -> {section : string, key : string} -> string -> t

  (* A section name must have no newline and no surrounding whitespace ("" is
     the global section). A key must also be non-empty, contain no `=` and not
     start with `;` or `#`. A value must have no newline. *)
  val validSection : string -> bool
  val validKey     : string -> bool
  val validValue   : string -> bool

  (* Section names in first-appearance order. The global section "" appears
     iff it holds at least one key. *)
  val sections : t -> string list

  (* `keys cfg section` is that section's (key, value) pairs in
     first-appearance order, or [] if the section is absent. *)
  val keys : t -> string -> (string * string) list

  (* Render the configuration back to INI text (always ends with a newline if
     non-empty). `parse (serialize cfg)` is structurally equal to `cfg`. *)
  val serialize : t -> string
end
