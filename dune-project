(lang dune 3.0)

(name protojson-jsont)

(generate_opam_files true)

(source
 (github ocaml-sdks/protojson-jsont))

(documentation "https://ocaml-sdks.github.io/protojson-jsont/")

(license ISC)

(authors "Jérôme Vouillon")

(maintainers "Jérôme Vouillon")

(package
 (name protojson-jsont)
 (synopsis "Proto3 JSON mapping of scalar and well-known types for Jsont")
 (description
  "Jsont codecs for the ProtoJSON format of protocol buffers: 64-bit integers as strings, doubles with NaN and infinities, base64 bytes, Timestamp, Duration, FieldMask, Struct, Value, ListValue, NullValue, the wrapper types, Empty and enums. They suit Google's JSON APIs. Pure OCaml; works with js_of_ocaml.")
 (depends
  (ocaml (>= 4.14))
  (jsont (>= 0.4.0))
  (ptime (>= 1.2.0))
  (bytesrw :with-test)
  (odoc :with-doc)))
