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

- **Reads** proto2, proto3 (edition files parse too): package, import (public/weak), options, messages, nested types, enums (`allow_alias`, negatives), `oneof`, `map<K,V>`, `optional`/`required`/`repeated`, proto2 groups and defaults, reserved. Services, `extend` and `extensions` are skipped.
- **Names:** `geo.v1.LatLng` → class `GEO.V1.LAT-LNG`, field `lat_e7` → slot/accessor `LAT-E7`, enum value `COLOR_RED` → `:COLOR-RED` (the proto name is an alias). Symbols go to `*proto-package*` or `:package`.
- **Protobuf facts** sit in `:proto` annotations (schema-protocol 0.3), so the shape stays plain:
  - slot: `(:name "deltas" :number 2 :label :repeated :scalar "sint32" :type :i32 :encoding :zigzag :packed t)`, plus `:message` / `:enum` / `:well-known` / `:map` / `:oneof` / `:group` / `:options`.
  - class: `(:full-name "geo.v1.Place" :package "geo.v1" :syntax "proto3" :file "geo.proto" :reserved … :options … :file-options …)`.
  - numeric `:type` uses [buffer-protocol](https://github.com/egao1980/buffer-protocol) names (`:i32 :u64 :f64 :u8`), so packed fixed-width fields can land in zero-copy buffers.
  - enums: `proto-enum-info`; lookup by proto name: `find-proto-class`.
- **Custom types** (like `register-yaml-tag` in yaml-protocol): `(register-proto-type "acme.Money" :lisp-type 'rational :file "acme/money.proto" :decode … :encode …)`. Well-known `google.protobuf.*` types come registered (shapes only; codecs live on the protobuf side). Their imports need no file on disk.
- **Emit** from parsed classes keeps numbers, labels, options (aggregate `{…}` option values are dropped). Plain `defschema` classes emit too: numbers by slot order, scalars from slot types.
- Errors: `proto-schema-error` (a `schema-error`) with file, line, column.

Tests check emit → parse round trips, and that `protoc` accepts the emitted files when it is installed.

## License

MIT — see [LICENSE](LICENSE).
