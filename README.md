# schema-protocol-proto

Protocol Buffers `.proto` (proto2 / proto3) parse and emit for [schema-protocol](https://github.com/egao1980/schema-protocol): `.proto` in, schema classes out, without `protoc`. Alpha, in progress.

Plan:
- `parse-schema … :format :proto` → schema classes: messages, enums, nested types, `oneof`, `map<K,V>`, imports, packages, options.
- protobuf facts beside the shape go in slot annotations under `:proto`: `(:number 3 :type :i32 :encoding :zigzag :packed t :oneof kind)`. Numeric types use the [buffer-protocol](https://github.com/egao1980/buffer-protocol) names (`:i32 :u64 :f64 …`), so packed fixed-width fields can land in zero-copy buffers.
- `emit-schema … :format :proto` writes `.proto` back.
- Custom types (well-known types such as `google.protobuf.Timestamp`) map to Lisp values through a handler registry in this backend, like `register-yaml-tag` in yaml-protocol.
- [protobuf-protocol](https://github.com/egao1980/protobuf-protocol)'s `load-schema` takes `.proto` through this backend.

## License

MIT — see [LICENSE](LICENSE).
