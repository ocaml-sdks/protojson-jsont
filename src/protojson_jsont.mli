(** The ProtoJSON format of protocol buffers, for [Jsont].

    Codecs for the JSON mapping of proto3's scalar types and of the
    well-known types of [google.protobuf] (the "ProtoJSON format" of
    protobuf.dev): 64-bit integers as strings, floating-point numbers with
    [NaN] and the infinities, base64 bytes, [Timestamp], [Duration],
    [FieldMask], [Struct], [Value], [ListValue], [NullValue], the wrapper
    types, [Empty], and enums. They suit Google's JSON APIs, whose messages
    follow this mapping.

    Encoding writes the canonical form; decoding also accepts the other
    forms the mapping allows (a 64-bit integer as a number, an [int32] as a
    string, a [Timestamp] with an offset). A value outside its type's range
    fails, decoding or encoding, with an error naming it.

    The module is meant to be used qualified, as [Jsont] is: some of its
    values are named after protobuf's types, and [float] and
    [float_of_string] are also [Stdlib]'s.

    {b Members.} The codecs map values, not members: a message is a
    [Jsont.Object] map whose members use them. A member without presence
    holding its default value is left out ([~enc_omit]); a member whose
    value is [null] reads as absent ([Jsont.option], {!wrapper}). *)

(** {1:integers Integers}

    64-bit integers are written as JSON strings (["-3"], an unsigned one in
    an [int64]'s bits: ["18446744073709551615"] is [-1L]); 32-bit integers
    as JSON numbers. All are read from a JSON number or a string, a
    string holding a decimal number: an optional sign ([-] or [+]), digits,
    an optional fraction and an optional exponent (["1e3"], ["1.0"],
    ["150e-1"]). Its value must be an integer of the type's range:
    ["1.5"], ["15e-1"], [""], ["0x10"], ["1_000"] and [" 1"] fail, as does
    a JSON number with a fraction. A JSON number is a double: beyond 2{^53}, it is the nearest
    one ([9007199254740993] reads as [9007199254740992]), as the mapping
    asks; the strings are exact.

    Errors read [1.9 is not int64], ["9223372036854775808" is not int64],
    [Expected int64 but found bool]. *)

val int64 : int64 Jsont.t
(** [int64], [sint64], [sfixed64]: an [int64], written as a string. *)

val uint64 : int64 Jsont.t
(** [uint64], [fixed64]: an unsigned 64-bit integer held in an [int64]
    (values from 2{^63} are negative: [Int64.unsigned_compare] and
    [Int64.unsigned_to_int] treat them as unsigned), written as an
    unsigned decimal string ({!uint64_to_string}). *)

val int64_of_string : string -> int64 option
(** An [int64] from a decimal number, as {!int64} reads a string. *)

val uint64_of_string : string -> int64 option
(** An unsigned 64-bit integer from a decimal number, as {!uint64} reads a
    string. *)

val uint64_to_string : int64 -> string
(** The unsigned decimal text of a {!uint64} value. *)

val int32 : int32 Jsont.t
(** [int32], [sint32], [sfixed32]: written as a number. *)

val uint32 : int64 Jsont.t
(** [uint32], [fixed32], in an [int64] from [0] to [4294967295] (an
    [int] does not hold them under js_of_ocaml), written as a number.
    Encoding fails outside that range. *)

val int32_int : int Jsont.t
(** {!int32} as an [int]. Decoding fails for a value an [int] does not
    hold: none with 63-bit and 32-bit ints (natively, js_of_ocaml), beyond
    \[-2{^30};2{^30}-1\] with wasm_of_ocaml's 31 bits. Encoding fails
    outside the range of [int32]. *)

val uint32_int : int Jsont.t
(** {!uint32} as an [int]: decoding fails for a value an [int] does not
    hold (beyond 2{^31}-1 under js_of_ocaml, 2{^30}-1 under
    wasm_of_ocaml), encoding outside \[0;2{^32}-1\]. *)

(** {2 Aliases}

    The other integer types of protobuf, which differ from these in their
    binary encoding only. *)

val sint32 : int32 Jsont.t
(** {!int32}. *)

val sfixed32 : int32 Jsont.t
(** {!int32}. *)

val fixed32 : int64 Jsont.t
(** {!uint32}. *)

val sint64 : int64 Jsont.t
(** {!int64}. *)

val sfixed64 : int64 Jsont.t
(** {!int64}. *)

val fixed64 : int64 Jsont.t
(** {!uint64}. *)

(** {1:floats Floating-point numbers}

    A JSON number, or for the values that have none, the strings ["NaN"],
    ["Infinity"] and ["-Infinity"] ([Jsont.number] would write [null]).
    Read from a number, those strings, or a decimal number in a string
    (["1.5"], ["-2e10"]; not ["nan"], ["+Infinity"] nor [""]). A number
    beyond the type's range ([1e400], as a number or a string) fails; one
    below it reads as [0.] or a subnormal. [null] reads as [nan], as
    [Jsont.number] reads it. *)

val double : float Jsont.t
(** [double]. Finite numbers are written as [Jsont.number] writes them
    (in the number format of the encoder: [%.17g] by default with
    [Jsont_bytesrw]). *)

val double_to_string : float -> string
(** A double's text, as {!double} writes it in a string ([NaN],
    [Infinity], [-Infinity]) or as a URL query parameter: an integer
    below 10{^15} without fraction (["3"]), others with 17 significant
    digits. *)

val double_of_string : string -> (float, string) result
(** A double's value, from {!double_to_string}'s text or a decimal
    number (an error beyond the range of doubles). *)

val float : float Jsont.t
(** [float]: a single-precision number, held in a [float]. Decoding
    rounds to the nearest single-precision value (ties to even) and fails
    beyond its range ([3.5e38]). Encoding writes the shortest decimal
    as the double nearest to the shortest decimal that rounds to the same
    single-precision value (a [float] read from [0.1] is written as the
    double [0.1], not as [0.100000001490116...]: [0.1] by an encoder
    writing the shortest form of doubles, [0.10000000000000001] by
    [Jsont_bytesrw]'s default format, [%.17g]), and fails for a finite
    value beyond the range of single precision. *)

val float_to_string : float -> string
(** A float's text: as {!double_to_string}, for the shortest decimal of
    its single-precision value. Raises [Invalid_argument] beyond the range
    of single precision. *)

val float_of_string : string -> (float, string) result
(** A float's value, as {!double_of_string} reads it, rounded to single
    precision (an error beyond its range). *)

(** {1:base64 Bytes}

    Base64 (RFC 4648): written in the standard alphabet with padding, or
    in the URL-safe one ([-], [_]) with {!bytes_url}; read in either
    alphabet, padded or not, line breaks (CR, LF) skipped. Refused: other
    characters, a last group of one character (6 bits, not a byte), [=]
    before the end or more than two, and padding that does not complete
    the last group ("Invalid base64: ..."). Bits left over in the last
    group are ignored. *)

val bytes : string Jsont.t
(** [bytes]: the standard alphabet on output. *)

val bytes_url : string Jsont.t
(** Bytes written in the URL-safe alphabet, padded: for APIs documenting a
    member as base64url, whose servers may refuse the standard one. Read as
    {!bytes} reads. *)

val base64_encode : string -> string
(** The text of bytes as {!bytes} writes it. *)

val base64url_encode : string -> string
(** The text of bytes as {!bytes_url} writes it. *)

val base64_decode : string -> (string, string) result
(** The bytes of a text, as {!bytes} and {!bytes_url} read it. *)

(** {1:times Timestamps, dates and durations} *)

val timestamp : Ptime.t Jsont.t
(** [google.protobuf.Timestamp]: an RFC 3339 date-time, written in UTC
    ([Z]) with 0, 3, 6 or 9 fractional digits, the fewest that hold its
    nanoseconds (["2026-12-02T09:15:40Z"],
    ["2026-12-02T09:15:40.120Z"]); finer than a nanosecond is
    truncated. Read with any offset (["2026-12-02T10:15:40.5+01:00"]),
    from [0001-01-01T00:00:00Z] to [9999-12-31T23:59:59.999999999Z],
    with at most 9 fractional digits. Lowercase [t] or [z], a space for
    [T], a missing offset and offsets other than [hh:mm] fail (RFC 3339's
    strict form); a leap second ([23:59:60]) reads as the next second.
    Encoding fails before year 1. *)

val timestamp_of_string : string -> (Ptime.t, string) result
(** The value of a timestamp, as {!timestamp} reads it. *)

val timestamp_to_string : Ptime.t -> string
(** The text of a timestamp, as {!timestamp} writes it. Raises
    [Invalid_argument] before year 1. *)

val duration : Ptime.Span.t Jsont.t
(** [google.protobuf.Duration]: seconds, with up to 9 fractional digits,
    negative or not, and the suffix [s] (["3.5s"], ["-0.000000001s"]),
    from [-315576000000.999999999s] to [315576000000.999999999s] (about
    10,000 years). Written with 0, 3, 6 or 9 fractional digits, the fewest
    that hold its nanoseconds (["3.500s"], ["0s"]); finer than a
    nanosecond is truncated (towards zero). Refused: ["3.s"], [".5s"],
    ["+3s"], ["1e3s"], ["3.5"] ("... is not a duration (seconds, as
    "3.5s")"). Encoding fails beyond the range. *)

val duration_of_string : string -> (Ptime.Span.t, string) result
(** The value of a duration, as {!duration} reads it. *)

val duration_to_string : Ptime.Span.t -> string
(** The text of a duration, as {!duration} writes it. Raises
    [Invalid_argument] beyond the range. *)

val date : Ptime.date Jsont.t
(** An RFC 3339 full date, [YYYY-MM-DD] (["2026-12-02"]), which must be a
    valid date from year 0 to 9999. Not a type of protobuf's: the [date]
    format of Google's API descriptions ([google.type.Date] is a message,
    an object). Encoding fails for an invalid date. *)

val date_of_string : string -> (Ptime.date, string) result
(** The value of a date, as {!date} reads it. *)

val date_to_string : Ptime.date -> string
(** The text of a date, as {!date} writes it. Raises [Invalid_argument]
    for an invalid date. *)

(** {1:field_masks Field masks}

    A [google.protobuf.FieldMask] is a list of paths, field names separated
    by dots ([labels.env]). In JSON it is one string, its paths separated
    by commas, each name in lowerCamelCase (["displayName,labels.env"]); in
    a protobuf message the names are snake_case ([display_name]).
    {!field_mask} converts between the two; {!field_mask_json} keeps the
    paths as JSON writes them.

    The conversion is not lossless for every name: snake_case names with
    an uppercase letter, or with an underscore at the start, at the end,
    doubled or followed by anything but a lowercase letter ([x_0], [_x],
    [foo__bar]) have no JSON name that reads back as them, and fail to
    encode; a JSON name with an underscore, or starting with an uppercase
    letter, fails to decode. *)

val field_mask : string list Jsont.t
(** Paths in snake_case, converted to and from lowerCamelCase: the JSON
    ["displayName,labels.env"] is [["display_name"; "labels.env"]]. [""]
    is no path. An empty path or name, or a blank, fails. *)

val field_mask_of_string : string -> (string list, string) result
(** The snake_case paths of a JSON field mask, as {!field_mask} reads it. *)

val field_mask_to_string : string list -> string
(** The JSON text of snake_case paths, as {!field_mask} writes it. Raises
    [Invalid_argument] for a path without JSON form. *)

val field_mask_path_of_json : string -> (string, string) result
(** One path, from lowerCamelCase to snake_case ([labels.envName] is
    [labels.env_name]). *)

val field_mask_path_to_json : string -> (string, string) result
(** One path, from snake_case to lowerCamelCase. *)

val field_mask_json : string list Jsont.t
(** Paths as JSON writes them, not converted (["displayName,labels.env"]
    is [["displayName"; "labels.env"]]): for APIs whose documentation names
    the fields in lowerCamelCase. An empty path, or one with blanks, fails
    ("... is not a field mask (paths separated by commas)"). *)

val field_mask_json_of_string : string -> (string list, string) result
(** The paths of a field mask, as {!field_mask_json} reads it ([""] is
    none). *)

val field_mask_json_to_string : string list -> string
(** The text of a field mask, as {!field_mask_json} writes it (for URL
    query parameters such as [updateMask]). *)

(** {1:struct Struct, Value, ListValue, NullValue}

    Arbitrary JSON, as [Jsont.json] values. Decoding keeps the last of
    members of the same name (at its place), and fails on a number beyond
    the range of doubles. Encoding fails on a number without JSON form
    (NaN, an infinity: as a [Value], it would be written as a string and
    read back as one) and on members of the same name. *)

val value : Jsont.json Jsont.t
(** [google.protobuf.Value]: any JSON value, [null] included. *)

val struct_ : Jsont.json Jsont.t
(** [google.protobuf.Struct]: a JSON object. *)

val list_value : Jsont.json Jsont.t
(** [google.protobuf.ListValue]: a JSON array. *)

val null_value : unit Jsont.t
(** [google.protobuf.NullValue]: written [null]; read from [null], or
    as the enum it is, from ["NULL_VALUE"] or [0]. *)

(** {1:wrappers Wrappers and Empty} *)

val wrapper : 'a Jsont.t -> 'a option Jsont.t
(** [wrapper t]: a wrapper type of [t]'s values ([google.protobuf.*Value]),
    written as [t] writes them; [null] is [None]. Unlike a member that
    may be absent, [""] for a {!string_value} is [Some ""]. *)

val double_value : float option Jsont.t
(** [google.protobuf.DoubleValue]: {!wrapper} {!double}. *)

val float_value : float option Jsont.t
(** [google.protobuf.FloatValue]: {!wrapper} {!val-float}. *)

val int64_value : int64 option Jsont.t
(** [google.protobuf.Int64Value]: {!wrapper} {!int64}. *)

val uint64_value : int64 option Jsont.t
(** [google.protobuf.UInt64Value]: {!wrapper} {!uint64}. *)

val int32_value : int32 option Jsont.t
(** [google.protobuf.Int32Value]: {!wrapper} {!int32}. *)

val uint32_value : int64 option Jsont.t
(** [google.protobuf.UInt32Value]: {!wrapper} {!uint32}. *)

val bool_value : bool option Jsont.t
(** [google.protobuf.BoolValue]: {!wrapper} [Jsont.bool] ([true],
    [false]). *)

val string_value : string option Jsont.t
(** [google.protobuf.StringValue]: {!wrapper} [Jsont.string]. *)

val bytes_value : string option Jsont.t
(** [google.protobuf.BytesValue]: {!wrapper} {!val-bytes}. *)

val empty : unit Jsont.t
(** [google.protobuf.Empty]: written [{}]; read from any object, its
    members ignored (as unknown fields). *)

(** {1:any_type Any} *)

val any : Jsont.json Jsont.t
(** [google.protobuf.Any], as JSON: an object with a string member
    [@type], the type URL; the message's members beside it, or for a
    well-known type with a JSON form of its own, its JSON as member
    [value]. Checked and kept as JSON, as {!value} keeps it: packing and
    unpacking messages needs their types, by URL, which this module does
    not have. Encoding checks the same: an object with a string [@type]. *)

(** {1:enums Enums} *)

val enum :
  ?kind:string ->
  ?unknown:(int -> 'a) ->
  ?unknown_number:('a -> int option) ->
  (string * int * 'a) list ->
  'a Jsont.t
(** [enum cases]: an enum whose values are [cases], [(name, number,
    value)]. Written as the name of the first case whose value is
    structurally equal; read from a name (any of a value's aliases) or a
    number (a JSON number, an [int32]). [kind] (default ["enum"]) names
    the enum in errors ("["RED"] is not a value of Color").

    proto3's enums are open: a number without case is [unknown n] if
    given, else fails; a value without case is written as the number
    [unknown_number] gives it, else fails. A name without case fails. For
    instance:
    {[
      type color = Unspecified | Red | Green | Other of int

      let color =
        Protojson_jsont.enum ~kind:"Color"
          ~unknown:(fun n -> Other n)
          ~unknown_number:(function Other n -> Some n | _ -> None)
          [
            ("COLOR_UNSPECIFIED", 0, Unspecified);
            ("RED", 1, Red);
            ("GREEN", 2, Green);
          ]
    ]} *)
