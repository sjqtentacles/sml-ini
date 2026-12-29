# sml-ini

[![CI](https://github.com/sjqtentacles/sml-ini/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-ini/actions/workflows/ci.yml)

An INI configuration-file parser and serializer in pure Standard ML — text is
parsed into an ordered collection of named sections, each holding an ordered
list of key/value pairs, plus a **global** section (named `""`) that collects
keys appearing before the first `[section]` header. Values are trimmed,
`;`/`#` line comments and blank lines are ignored, double-quoted values
preserve inner whitespace, and `parse`/`serialize` round-trips are stable. No
FFI, no external dependencies, and **deterministic**, byte-identically under
both [MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Status

- 97 assertions, green on MLton and Poly/ML.
- Basis library only; no vendored dependencies, builds standalone.
- Pure and deterministic across compilers: no FFI, no wall-clock, no ambient
  randomness, no threads. The same input string always parses to the same
  configuration, and `serialize` always produces byte-identical output.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-ini
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-ini/... (via smlpkg)
in
  ...
end
```

This brings `structure Ini` into scope.

## Quick start

```sml
val cfg = Ini.parse
  (String.concatWith "\n"
     [ "; a comment"
     , "title = Demo"          (* a global key (before any [section]) *)
     , ""
     , "[server]"
     , "  host = example.com"  (* surrounding whitespace is trimmed   *)
     , "  port = 8080"
     , "  banner = \"  hi  \""  (* quotes preserve inner whitespace    *)
     ])

(* query *)
val secs  = Ini.sections cfg                                   (* ["", "server"]      *)
val host  = Ini.get cfg {section = "server", key = "host"}     (* SOME "example.com"  *)
val ban   = Ini.get cfg {section = "server", key = "banner"}   (* SOME "  hi  "       *)
val title = Ini.get cfg {section = "", key = "title"}          (* SOME "Demo"         *)
val pairs = Ini.keys cfg "server"  (* [("host","example.com"),("port","8080"),("banner","  hi  ")] *)

(* mutate (returns a new config; overwrite keeps position, new key appends) *)
val cfg' = Ini.set cfg {section = "server", key = "host"} "localhost"

(* serialize; parse (serialize cfg) is structurally equal to cfg *)
val text = Ini.serialize cfg'
```

## API (`signature INI`)

```sml
type t                                                       (* a configuration (abstract) *)

val empty     : t
val parse     : string -> t                                  (* total: malformed lines skipped *)
val get       : t -> {section : string, key : string} -> string option
val set       : t -> {section : string, key : string} -> string -> t
val validSection : string -> bool                            (* what set accepts *)
val validKey     : string -> bool
val validValue   : string -> bool
exception Invalid of string                                  (* raised by set otherwise *)
val sections  : t -> string list                             (* first-appearance order *)
val keys      : t -> string -> (string * string) list        (* first-appearance order *)
val serialize : t -> string
```

### Parsing rules

- **`[name]`** opens a section; subsequent keys land in it. The name is trimmed
  of surrounding whitespace.
- **`key = value`** adds a pair to the current section. The key is the text
  left of the **first** `=`, the value the text to its right; both are trimmed.
  A later `=` stays inside the value (`expr = a = b` ⇒ value `"a = b"`).
- Keys before the first header land in the **global section**, whose name is
  the empty string `""`. It appears in `sections`/`serialize` only if it holds
  at least one key.
- **Blank lines** (whitespace only) are ignored.
- A line whose first non-whitespace character is **`;` or `#`** is a whole-line
  **comment** and is ignored. `;`/`#` *inside* a value are kept verbatim.
- Re-assigning a key in the same section **overwrites** it (last write wins)
  while keeping its original position.
- A trailing `\r` is stripped, so **CRLF** input behaves like LF, and a UTF-8
  byte-order mark at the start of the text is ignored.
- Any other line (e.g. one with no `=`, or `= v` with an empty key) is
  **malformed and skipped**: `parse` is total and never raises.

### Values and quoting

- An unquoted value is **trimmed** of surrounding whitespace; interior
  whitespace is kept.
- A value wrapped in **matching double quotes** (`"..."`) has the quotes
  removed and its **inner whitespace preserved** exactly. A lone/unmatched
  quote is kept verbatim.
- `serialize` re-quotes a value only when needed to survive a round-trip
  (leading/trailing whitespace, a leading `;`/`#`, or an embedded `"` or
  carriage return), so `parse (serialize cfg)` is structurally equal to `cfg`.
- INI has no way to write some text, so `set` raises `Invalid` on a newline
  anywhere, surrounding whitespace in a key or section name, and a key that is
  empty, contains `=` or starts with `;` or `#`. Check untrusted input first
  with `validSection`, `validKey` and `validValue`.

### Ordering & serialization

- `sections` and `keys` report **first-appearance order**.
- `serialize` emits the global section's keys first (no header), then each
  named section in appearance order, with a blank line between sections, and a
  trailing newline on every pair. The empty config serializes to `""`.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite (97 assertions) over fixed config
texts with hand-derived expected results: section/global bucketing and ordering,
`;`/`#` comments and blank lines, whitespace trimming on keys/values/section
names, double-quoted values preserving inner whitespace, `get`/`set` semantics
(overwrite-in-place, append, new-section), and `parse`->`serialize`->`parse`
idempotence (including tricky values with spaces, comment markers, and `=`).

## Example

`make example` parses a small config, queries and mutates it, and serializes it
back (byte-identical under MLton and Poly/ML):

```
=== sml-ini demo ==============================================

Parsed input
  ; sml-ini sample configuration
  title = Demo Config

  [server]
    host = example.com
    port = 8080
    # the banner keeps its inner spacing because it is quoted
    banner = "  Welcome!  "

  [client]
  name = ml client
  retries = 3

Sections ("" is the global bucket)
  "", "server", "client"

Lookups via get
  global title   -> "Demo Config"
  server.host     -> "example.com"
  server.port     -> "8080"
  server.banner   -> "  Welcome!  "   (inner spaces preserved)
  client.name     -> "ml client"
  server.missing  -> <none>

Keys of [server] (in order)
  host = example.com
  port = 8080
  banner =   Welcome!

Mutation with set
  overwrite host  -> "localhost"
  add server.tls  -> "on"
  new section     -> "", "server", "client", "logging"

Serialized back to INI text
  title = Demo Config

  [server]
  host = localhost
  port = 8080
  banner = "  Welcome!  "
  tls = on

  [client]
  name = ml client
  retries = 3

  [logging]
  level = debug

Round-trip is stable: parse (serialize cfg) = cfg
  stable
===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator can crash on some inputs. See
`.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).
