# protojson-jsont

[Jsont](https://erratique.ch/software/jsont) codecs for the ProtoJSON
format of protocol buffers: the JSON mapping of proto3's scalar types and
of the well-known types of `google.protobuf`, as protobuf.dev specifies it.
They suit Google's JSON APIs, whose messages follow this mapping.

Encoding writes the canonical form; decoding also accepts the other forms
the mapping allows. A value outside its type's range fails, decoding or
encoding, with an error naming it.

Pure OCaml (OCaml 4.14 or later), depending on `jsont` and `ptime` only;
works with js_of_ocaml.

The documentation of the codecs is at
<https://ocaml-sdks.github.io/protojson-jsont/>.

## Example

```ocaml
type subscription = {
  name : string;
  ack_deadline : Ptime.Span.t option;
  created : Ptime.t option;
  size : int64;
  update_mask : string list;
}

let subscription =
  let make name ack_deadline created size update_mask =
    { name; ack_deadline; created; size; update_mask }
  in
  Jsont.Object.map ~kind:"Subscription" make
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun s -> s.name)
  |> Jsont.Object.opt_mem "ackDeadline" Protojson_jsont.duration ~enc:(fun s ->
      s.ack_deadline)
  |> Jsont.Object.opt_mem "created" Protojson_jsont.timestamp ~enc:(fun s ->
      s.created)
  |> Jsont.Object.mem "size" Protojson_jsont.int64 ~dec_absent:0L
       ~enc_omit:(Int64.equal 0L) ~enc:(fun s -> s.size)
  |> Jsont.Object.mem "updateMask" Protojson_jsont.field_mask ~dec_absent:[]
       ~enc_omit:(( = ) []) ~enc:(fun s -> s.update_mask)
  |> Jsont.Object.skip_unknown |> Jsont.Object.finish

let () =
  let json =
    {|{"name":"s","ackDeadline":"10.5s","created":"2026-12-02T10:15:40.12+01:00",
       "size":"9007199254740993","updateMask":"ackDeadline,labels.envName"}|}
  in
  match Jsont_bytesrw.decode_string subscription json with
  | Error e -> prerr_endline e
  | Ok s ->
      (* [s.update_mask] is ["ack_deadline"; "labels.env_name"]. *)
      print_endline (Result.get_ok (Jsont_bytesrw.encode_string subscription s))
```

prints

```json
{"name":"s","ackDeadline":"10.500s","created":"2026-12-02T09:15:40.120Z","size":"9007199254740993","updateMask":"ackDeadline,labels.envName"}
```

## Types covered

| protobuf type | OCaml type | codec | JSON written | JSON read |
|---|---|---|---|---|
| `int64`, `sint64`, `sfixed64` | `int64` | `int64` | `"-3"` | a number or a decimal string (`"1e3"`, `"1.0"`), integral, in range |
| `uint64`, `fixed64` | `int64` (unsigned bits) | `uint64` | `"18446744073709551615"` | as `int64` |
| `int32`, `sint32`, `sfixed32` | `int32` or `int` | `int32`, `int32_int` | `-3` | a number or a decimal string, integral, in range |
| `uint32`, `fixed32` | `int64` or `int` | `uint32`, `uint32_int` | `3` | as `int32` |
| `double` | `float` | `double` | a number, `"NaN"`, `"Infinity"`, `"-Infinity"` | those, or a number in a string; finite |
| `float` | `float` | `float` | as `double`, rounded to single precision | as `double`, rounded; in range |
| `bytes` | `string` | `bytes`, `bytes_url` | base64, standard alphabet, padded (URL-safe with `bytes_url`) | either alphabet, padded or not |
| `Timestamp` | `Ptime.t` | `timestamp` | `"2026-12-02T09:15:40.120Z"`: UTC, 0, 3, 6 or 9 fractional digits | RFC 3339, any offset, years 1 to 9999, at most 9 fractional digits |
| `Duration` | `Ptime.Span.t` | `duration` | `"3.500s"`: 0, 3, 6 or 9 fractional digits | `"-0.000000001s"`, at most 9 fractional digits, within ±315576000000.999999999 s |
| `FieldMask` | `string list` | `field_mask` | `"displayName,labels.env"` from snake_case paths | lowerCamelCase paths, to snake_case |
| `FieldMask` (paths as in JSON) | `string list` | `field_mask_json` | `"displayName,labels.env"` | the same, unconverted |
| `Struct` | `Jsont.json` | `struct_` | an object | an object; the last of duplicate members kept |
| `Value` | `Jsont.json` | `value` | any JSON; NaN and infinities fail | any JSON |
| `ListValue` | `Jsont.json` | `list_value` | an array | an array |
| `NullValue` | `unit` | `null_value` | `null` | `null`, `"NULL_VALUE"`, `0` |
| wrappers (`DoubleValue`, ..., `BytesValue`) | `'a option` | `double_value`, ..., `bytes_value`, `wrapper` | the value, or `null` | the value, or `null` |
| `Empty` | `unit` | `empty` | `{}` | any object |
| `Any` | `Jsont.json` | `any` | an object with `@type` | an object with a string `@type` |
| enums | any | `enum` | the name | a name or a number; unknown numbers optionally kept |
| (RFC 3339 full date) | `Ptime.date` | `date` | `"2026-12-02"` | the same |

Each string-carried type also has functions to and from its text
(`duration_of_string`, `timestamp_to_string`, `uint64_to_string`...), for
URL query parameters.

## Not covered

- Messages themselves: field names (lowerCamelCase or `json_name`, and the
  original proto names a parser also accepts), presence, `null` members and
  unknown fields are the business of the `Jsont.Object` maps using these
  codecs.
- `Any` is checked and kept as JSON: packing and unpacking messages needs a
  registry of types by URL.
- The printer options of the mapping (enums as numbers, proto field names,
  default values emitted) are left to the caller: `enum` writes names.
- Encoding uses the encoder's number format for finite numbers
  (`Jsont_bytesrw`'s default is `%.17g`: `0.1` is written
  `0.10000000000000001`, which reads back as the same double).
- `google.type` messages (`Date`, `LatLng`...) are ordinary messages in
  JSON; `date` is the RFC 3339 full-date string some JSON APIs use.

## Licence

ISC. See [LICENSE.md](LICENSE.md).
