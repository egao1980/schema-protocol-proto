# schema-protocol-proto

Protocol Buffers `.proto` parse and emit for [schema-protocol](https://github.com/egao1980/schema-protocol). `.proto` in, schema classes out, no `protoc`. Alpha.

```lisp
(asdf:load-system "schema-protocol-proto")

(schema-protocol:parse-schema #p"geo.proto" :format :proto
                              :import-paths '(#p"protos/") :message "Place")
;; => #<SCHEMA-CLASS SCHEMA-PROTOCOL-PROTO.MESSAGES::GEO.V1.PLACE>, all classes + enums

(schema-protocol:emit-schema 'schema-protocol-proto.messages::geo.v1.place :format :proto)
;; => "syntax = \"proto3\"; …" (with nested and used types, imports for others)
```

- **Reads** proto2, proto3 (edition files parse too): package, import (public/weak), options, messages, nested types, enums (`allow_alias`, negatives), `oneof`, `map<K,V>`, `optional`/`required`/`repeated`, proto2 groups and defaults, reserved, `extensions` ranges, `extend` blocks, services.
- **Names:** `geo.v1.LatLng` → class `GEO.V1.LAT-LNG`, field `lat_e7` → slot/accessor `LAT-E7`, enum value `COLOR_RED` → `:COLOR-RED` (the proto name is an alias). Symbols go to `*proto-package*` or `:package`. `proto-lisp-name` and `proto-json-name` give these names (and protoc's default json_name) for other code.
- **Protobuf facts** sit in `:proto` annotations (schema-protocol 0.3), so the shape stays plain:
  - slot: `(:name "deltas" :number 2 :label :repeated :scalar "sint32" :type :i32 :encoding :zigzag :packed t)`, plus `:message` / `:enum` / `:well-known` / `:map` / `:oneof` / `:group` / `:options`.
  - class: `(:full-name "geo.v1.Place" :package "geo.v1" :syntax "proto3" :file "geo.proto" :reserved … :options … :file-options …)`.
  - numeric `:type` uses [buffer-protocol](https://github.com/egao1980/buffer-protocol) names (`:i32 :u64 :f64 :u8`), so packed fixed-width fields can land in zero-copy buffers.
  - enums: `proto-enum-info`; lookup by proto name: `find-proto-class`.
- **Custom types** (like `register-yaml-tag` in yaml-protocol): `(register-proto-type "acme.Money" :lisp-type 'rational :file "acme/money.proto" :decode … :encode …)`. Well-known `google.protobuf.*` types come registered (shapes only; codecs live on the protobuf side). Their imports need no file on disk.
- **Names resolve as protoc resolves them** (`DescriptorBuilder::LookupSymbol`): innermost scope first, and a compound name commits to the first scope that has its head. Emit writes the shortest name that resolves back to the same type from the field's scope.
- **Option values:** numbers, strings, `:true` / `:false`, `:inf` / `:-inf` / `:nan`, `(:ident "CODE_SIZE")` for enum-style names, and text-format aggregates `(:message ("expr" . "x") ("codes" :list 1 2) ("nested" :message …))`. All are written back as read.
- **Files:** `(find-proto-file "geo.proto")` → `(:package :syntax :imports :options :messages :enums :types :extends :services)`; `:types` lists every message and enum, nested ones too. Extends nested in a message are in its class annotation `:extends`. Extension fields carry the slot facts plus `:full-name`; extendees not read (such as `google.protobuf.FieldOptions`) keep their written name. Group extensions are not supported.
- **Emit** from parsed classes keeps numbers, labels, options. `(emit-proto "geo.proto")` writes a whole parsed file back: imports as written (`public` / `weak`), options, types, extends, services. Plain `defschema` classes emit too: numbers by slot order, scalars from slot types.
- Errors: `proto-schema-error` (a `schema-error`) with file, line, column.
- **Untrusted input (0.5.0):**
  - Imports are relative paths of plain names under the import paths, as protoc wants: a leading `/`, `.` / `..`, `~`, wildcards, `\`, `:` or an empty part is a `proto-schema-error`, and no file is opened.
  - Messages, groups and option aggregates nest at most `:max-depth` deep (`parse-schema`, `compile-proto`, `parse-proto`; default `*proto-max-depth*`, 100, protobuf's own limit; NIL: none). Past it: `proto-limit-error` (a `proto-schema-error`; `proto-limit-error-limit` → `:max-depth`, `proto-limit-error-value`) with a `use-value` restart that skips the block and puts the value in its place (NIL drops a nested message).
  - A file that fails to compile changes nothing: names and field types are all resolved before any class, enum or `find-proto-file` record is touched.
  - The lexer does not use the Lisp reader and interns nothing: float literals are exact decimal → nearest double (`*read-base*` has no effect; frozen against Java's `Double.parseDouble`).
- `proto-default-value` gives the Lisp value of a field's `[default = …]` the way slot initforms get it (for backends building their own types).
- **Oneofs:** `parse` / `validate` allow at most one member of each oneof (a `schema-validation-error` at the extra member, naming the oneof). Classes made from a .proto share the plain mixin `proto-message`. A member counts as set when its slot is bound, whatever the value (`false`, `0`, `""`, its `[default]`): oneof member slots have no initform, so absent = unbound; unset one with `slot-makunbound`.

Tests compare parse, and emit → parse, against golden facts made from protoc's own descriptors (`tools/golden.py`, run with `uv run --with protobuf python tools/golden.py`), so CI needs no protoc. Extensions and services are in the golden facts too. With protoc installed, the tests also check that it accepts each emitted file.

Float defaults `inf` / `-inf` / `nan` become IEEE values (float-features); in option alists they stay `:inf` / `:-inf` / `:nan`.

## License

MIT — see [LICENSE](LICENSE).
