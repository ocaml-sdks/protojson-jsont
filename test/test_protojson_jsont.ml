(* Protojson_jsont's codecs: examples and edge cases of each type, valid and
   invalid, and bounded round trips of pseudo-random values. Run natively
   and, where js_of_ocaml and node are installed, under node (32-bit
   ints): the output must be the same. *)

module P = Protojson_jsont

(* Error messages without ANSI escapes (jsont styles them when it
   believes it writes to a terminal, and always under js_of_ocaml), on one
   line, with the path to the value. *)
let plain s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then (
        let j = ref (i + 2) in
        while !j < n && not (s.[!j] >= '@' && s.[!j] <= '~') do
          incr j
        done;
        go (!j + 1))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let json_error ((context, _, kind) : Jsont.Error.t) =
  let path =
    String.concat ""
      (List.map
         (fun (_, (i : Jsont.Path.index)) ->
           match i with
           | Mem (n, _) -> "." ^ n
           | Nth (k, _) -> Printf.sprintf "[%d]" k)
         context)
  in
  let msg =
    String.map
      (function '\n' -> ' ' | c -> c)
      (plain (Jsont.Error.kind_to_string kind))
  in
  if path = "" then msg else Printf.sprintf "%s (at %s)" msg path

let decode t s = Result.map_error json_error (Jsont_bytesrw.decode_string' t s)
let encode t v = Result.map_error json_error (Jsont_bytesrw.encode_string' t v)
let encoded t v = match encode t v with Ok s -> s | Error e -> "error: " ^ e
let failures = ref 0

let check name b =
  if not b then (
    incr failures;
    Printf.printf "FAILED: %s\n" name)

(* [show name t to_string inputs]: each JSON input decoded, shown, and
   encoded again. *)
let show name t to_string inputs =
  Printf.printf "%s:\n" name;
  List.iter
    (fun s ->
      match decode t s with
      | Ok v ->
          Printf.printf "  %-26s -> %s, encoded %s\n" s (to_string v)
            (encoded t v)
      | Error e -> Printf.printf "  %-26s -> error: %s\n" s e)
    inputs

let show_enc name t to_string values =
  Printf.printf "%s, encoding:\n" name;
  List.iter
    (fun v -> Printf.printf "  %s -> %s\n" (to_string v) (encoded t v))
    values

let opt f = function None -> "None" | Some v -> "Some " ^ f v
let json_text j = encoded Jsont.json j
let unit () = "()"
let hex f = Printf.sprintf "%h" f

(* {1 Durations, field masks, timestamps, doubles, base64: in text} *)

let () =
  print_endline "== durations";
  List.iter
    (fun s ->
      match P.duration_of_string s with
      | Ok d ->
          let days, ps = Ptime.Span.to_d_ps d in
          Printf.printf "  %s -> %s (%d d, %Ld ps)\n" s (P.duration_to_string d)
            days ps
      | Error e -> Printf.printf "  %s -> error: %s\n" s e)
    [
      "3.5s";
      "0s";
      "-0.5s";
      "1.000000001s";
      "-1.000001s";
      "315576000000s";
      "315576000000.000000001s";
      "86400.25s";
      "1.0000000001s";
      "3.s";
      ".5s";
      "3.5";
      "+3s";
      "1e3s";
      "";
    ];
  let span = Ptime.Span.of_float_s 1.2345678912 |> Option.get in
  Printf.printf "  finer than a nanosecond: %s\n" (P.duration_to_string span);
  print_endline "== field masks";
  List.iter
    (fun s ->
      match P.field_mask_json_of_string s with
      | Ok l ->
          Printf.printf "  %S -> [%s] -> %S\n" s (String.concat "; " l)
            (P.field_mask_json_to_string l)
      | Error e -> Printf.printf "  %S -> error: %s\n" s e)
    [ "name,labels.env"; "description"; ""; "a,,b"; "a, b"; "a," ];
  print_endline "== timestamps";
  List.iter
    (fun s ->
      match P.timestamp_of_string s with
      | Ok t -> Printf.printf "  %s -> %s\n" s (P.timestamp_to_string t)
      | Error e -> Printf.printf "  %s -> error: %s\n" s e)
    [
      "2026-12-02T10:15:40.120Z";
      "2026-12-02T10:15:40.123456789+01:00";
      "2026-12-02T10:15:40.1234567891Z";
      "2026-12-02";
      "02/12/2026";
    ];
  print_endline "== in a body, read back";
  let body =
    Jsont.Object.map (fun retention ttl -> (retention, ttl))
    |> Jsont.Object.opt_mem "messageRetentionDuration" P.duration ~enc:fst
    |> Jsont.Object.opt_mem "ttl" P.duration ~enc:snd
    |> Jsont.Object.finish
  in
  (match
     decode body {|{"messageRetentionDuration":"604800s","ttl":"2678400.5s"}|}
   with
  | Ok ((r, t) as v) ->
      Printf.printf "  retention %s, ttl %s\n  %s\n"
        (Option.fold ~none:"-" ~some:P.duration_to_string r)
        (Option.fold ~none:"-" ~some:P.duration_to_string t)
        (encoded body v)
  | Error e -> print_endline e);
  match decode body {|{"messageRetentionDuration":"a week"}|} with
  | Ok _ -> print_endline "  a malformed duration: decoded?!"
  | Error e -> Printf.printf "  a malformed duration: %s\n" e

let () =
  print_endline "== doubles";
  List.iter
    (fun s ->
      match decode P.double s with
      | Ok f -> Printf.printf "%s -> %h\n" s f
      | Error e -> Printf.printf "%s -> error %s\n" s e)
    [
      {|"1e400"|};
      {|"-1e400"|};
      {|"1e-400"|};
      {|"5e-324"|};
      {|"1.7976931348623157e308"|};
      {|"NaN"|};
      {|"-Infinity"|};
      {|"nan"|};
      {|"+Infinity"|};
      {|""|};
      "1e400";
      "-1e400";
      "1e-400";
      "null";
      "-0";
    ];
  List.iter
    (fun f ->
      match encode P.double f with
      | Ok s -> Printf.printf "%h -> %s\n" f s
      | Error e -> Printf.printf "%h -> error %s\n" f e)
    [ -0.0; Float.nan; Float.infinity; Float.neg_infinity; 0.5 ];
  List.iter
    (fun s ->
      Printf.printf "double_of_string %S: %s\n" s
        (match P.double_of_string s with
        | Ok f -> Printf.sprintf "%h" f
        | Error e -> e))
    [ "1e400"; "1e-400"; "Infinity" ]

let () =
  print_endline "base64:";
  let bytes = String.init 256 Char.chr in
  List.iter
    (fun s ->
      match decode P.bytes s with
      | Ok v -> Printf.printf "  %s -> %S -> %s\n" s v (encoded P.bytes v)
      | Error e -> Printf.printf "  %s -> error: %s\n" s e)
    [
      {|"aGVsbG8="|};
      {|"aGVsbG8"|};
      {|"-_8="|};
      {|"+/8="|};
      {|"-_8"|};
      {|"+/8"|};
      {|"YQ"|};
      {|"YQ=="|};
      {|"YR=="|};
      {|"YWJj\r\nZA=="|};
      {|""|};
      {|"a b"|};
      {|"Y"|};
      {|"YQ="|};
      {|"YQ==YQ=="|};
      {|"YQ==="|};
      {|"YWJj="|};
      {|"YWJjZ"|};
    ];
  Printf.printf "  256 bytes: %b; lengths 0-4: %s\n"
    (decode P.bytes (encoded P.bytes bytes) = Ok bytes)
    (String.concat " "
       (List.map
          (fun n -> P.base64_encode (String.sub "abcd" 0 n))
          [ 0; 1; 2; 3; 4 ]))

(* {1 Integers} *)

let () =
  show "int64" P.int64 Int64.to_string
    [
      "0";
      "-3";
      "1.9";
      "2147483648";
      "4294967296";
      "9007199254740991";
      "9007199254740993";
      "-9223372036854775808";
      "9223372036854775808";
      "1e30";
      "1e3";
      "-1.0e2";
      {|"9223372036854775807"|};
      {|"-9223372036854775808"|};
      {|"9223372036854775808"|};
      {|"-9223372036854775809"|};
      {|"0x10"|};
      {|"1_000"|};
      {|""|};
      {|" 1"|};
      {|"1 "|};
      {|"+1"|};
      {|"-0"|};
      {|"007"|};
      {|"1e3"|};
      {|"1E+2"|};
      {|"1.0"|};
      {|"15e-1"|};
      {|"1.5"|};
      {|"1e-1"|};
      {|"0e999999999"|};
      {|"0.000e-5"|};
      {|"1e19"|};
      {|"922337203685477580.7e1"|};
      {|"9223372036854775807000e-3"|};
      {|"1e999999999"|};
      {|"1e-999999999"|};
      {|".5"|};
      {|"1."|};
      {|"1e"|};
      {|"-"|};
      {|"+-1"|};
      {|"1e2.5"|};
      {|"Infinity"|};
      "true";
      "null";
      "[]";
    ];
  show_enc "int64" P.int64 Int64.to_string
    [ 0L; -1L; Int64.max_int; Int64.min_int ];
  show "uint64" P.uint64 P.uint64_to_string
    [
      "0";
      "-1";
      "1.5";
      "9223372036854775808";
      "18446744073709549568";
      "18446744073709551616";
      {|"18446744073709551615"|};
      {|"18446744073709551616"|};
      {|"9223372036854775808"|};
      {|"-1"|};
      {|"-0"|};
      {|"+5"|};
      {|"1e19"|};
      {|"1.8446744073709551615e19"|};
      {|"abc"|};
      "false";
    ];
  show_enc "uint64" P.uint64 P.uint64_to_string [ 0L; -1L; Int64.min_int ];
  Printf.printf
    "  int64_of_string \"12e2\" = %s, uint64_of_string \"-5\" = %s\n"
    (opt Int64.to_string (P.int64_of_string "12e2"))
    (opt Int64.to_string (P.uint64_of_string "-5"));
  show "int32" P.int32 Int32.to_string
    [
      "2147483647";
      "-2147483648";
      "2147483648";
      "-2147483649";
      "1.0";
      "1.5";
      "1e9";
      "1e10";
      {|"2147483647"|};
      {|"-2147483649"|};
      {|"1e9"|};
      {|"5.0"|};
      {|""|};
      "null";
    ];
  show_enc "int32" P.int32 Int32.to_string [ Int32.min_int; Int32.max_int; 0l ];
  show "uint32" P.uint32 Int64.to_string
    [
      "0"; "4294967295"; "4294967296"; "-1"; {|"4294967295"|}; {|"12a"|}; "null";
    ];
  show_enc "uint32" P.uint32 Int64.to_string
    [ 0L; 4294967295L; 4294967296L; -1L ];
  show "int32_int" P.int32_int string_of_int
    [ "-2147483648"; "2147483647"; "2147483648" ];
  show "uint32_int" P.uint32_int string_of_int
    [ "0"; "2147483647"; "-1"; "4294967296" ];
  (* What an int holds depends on the platform: checked, not printed. *)
  let big = Int64.to_int 4294967295L in
  (match decode P.uint32_int "4294967295" with
  | Ok v ->
      check "uint32_int 2^32-1 (63-bit ints)" (Sys.int_size > 32 && v = big)
  | Error _ -> check "uint32_int 2^32-1 (32-bit ints)" (Sys.int_size <= 32));
  if Sys.int_size > 32 then (
    check "int32_int encodes 2^31"
      (Result.is_error (encode P.int32_int (Int64.to_int 2147483648L)));
    check "uint32_int encodes 2^32"
      (Result.is_error (encode P.uint32_int (Int64.to_int 4294967296L))));
  Printf.printf "  aliases: %b\n"
    (P.sint32 == P.int32 && P.sfixed32 == P.int32 && P.fixed32 == P.uint32
   && P.sint64 == P.int64 && P.sfixed64 == P.int64 && P.fixed64 == P.uint64)

(* {1 Floating-point numbers} *)

let () =
  show "double" P.double hex
    [
      "1.5";
      "-2e10";
      {|"1.5"|};
      {|"-2e10"|};
      {|"Infinity"|};
      {|" 1"|};
      {|"0x1p3"|};
      {|"1_0"|};
      "true";
    ];
  show_enc "double" P.double hex [ 0.1; 1e300; 1e21; 3.; -1.5e-7 ];
  Printf.printf "  double_to_string: %s\n"
    (String.concat " "
       (List.map P.double_to_string [ 3.; 0.1; 1e15; -0.; Float.nan ]));
  show "float" P.float hex
    [
      "0.1";
      "3.4028234663852886e38";
      "3.4028235e38";
      "3.5e38";
      "1e39";
      "1e400";
      "1.4e-45";
      "1e-46";
      "16777217";
      {|"0.1"|};
      {|"3.5e38"|};
      {|"1e400"|};
      {|"NaN"|};
      {|"-Infinity"|};
      {|"nan"|};
      "null";
    ];
  show_enc "float" P.float hex
    [
      0.1;
      1e-45;
      3.4028234663852886e38;
      1e39;
      Float.nan;
      Float.neg_infinity;
      16777217.;
    ];
  Printf.printf "  float_to_string: %s; 1e39: %s\n"
    (String.concat " "
       (List.map P.float_to_string [ 0.1; 3.; 1e20; Float.infinity ]))
    (match P.float_to_string 1e39 with
    | s -> s
    | exception Invalid_argument e -> "Invalid_argument: " ^ e);
  Printf.printf "  float_of_string: %s\n"
    (String.concat "; "
       (List.map
          (fun s ->
            match P.float_of_string s with Ok f -> hex f | Error e -> e)
          [ "0.1"; "1e39"; "1e400"; "x" ]))

(* {1 Bytes} *)

let () =
  show "bytes_url" P.bytes_url (Printf.sprintf "%S")
    [ {|"-_8="|}; {|"+/8"|}; {|"YQ"|}; {|"YQ="|}; "3" ];
  show_enc "bytes" P.bytes (Printf.sprintf "%S") [ ""; "\251\255"; "hello" ];
  show_enc "bytes_url" P.bytes_url (Printf.sprintf "%S")
    [ ""; "\251\255"; "hello" ];
  Printf.printf "  base64_decode \"YQ\": %s; \"Y\": %s\n"
    (match P.base64_decode "YQ" with Ok s -> s | Error e -> e)
    (match P.base64_decode "Y" with Ok s -> s | Error e -> e)

(* {1 Timestamps, durations, dates} *)

let show_time = P.timestamp_to_string

let () =
  show "timestamp" P.timestamp show_time
    [
      {|"1970-01-01T00:00:00Z"|};
      {|"1970-01-01T00:00:00.010Z"|};
      {|"1970-01-01T00:00:00.000010Z"|};
      {|"1970-01-01T00:00:00.000000010Z"|};
      {|"1970-01-01T00:00:00.5Z"|};
      {|"1970-01-01T00:00:00.12345Z"|};
      {|"2026-12-02T10:15:40.5+01:00"|};
      {|"2026-12-02T10:15:40.123456789-07:30"|};
      {|"2026-12-02T10:15:40-00:00"|};
      {|"1969-12-31T23:59:59.999Z"|};
      {|"0001-01-01T00:00:00Z"|};
      {|"0001-01-01T00:59:59+01:00"|};
      {|"0000-12-31T23:59:59Z"|};
      {|"0000-12-31T23:00:00-01:00"|};
      {|"9999-12-31T23:59:59.999999999Z"|};
      {|"9999-12-31T23:59:59Z"|};
      {|"9999-12-31T23:00:00-01:00"|};
      {|"10000-01-01T00:00:00Z"|};
      {|"2016-12-31T23:59:60Z"|};
      {|"2026-12-02t10:15:40Z"|};
      {|"2026-12-02T10:15:40z"|};
      {|"2026-12-02 10:15:40Z"|};
      {|"2026-12-02T10:15:40"|};
      {|"2026-12-02T10:15:40+0100"|};
      {|"2026-12-02T10:15:40.Z"|};
      {|"2026-12-02T10:15:40.0000000000Z"|};
      {|"2026-13-02T10:15:40Z"|};
      {|""|};
      "1733136940";
      "null";
      "true";
    ];
  let at ps = Option.get (Ptime.of_span (Ptime.Span.v (20424, ps))) in
  show_enc "timestamp" P.timestamp show_time
    [
      at 0L;
      at 500_000_000_000L;
      at 10_000_000L;
      at 1_000L;
      at 999L;
      at 123_456_789_000L;
      Ptime.max;
    ];
  Printf.printf "  year 0: %s\n" (encoded P.timestamp Ptime.min);
  Printf.printf "  timestamp_to_string year 0: %s\n"
    (match P.timestamp_to_string Ptime.min with
    | s -> s
    | exception Invalid_argument e -> "Invalid_argument: " ^ e)

let show_span d = Printf.sprintf "%s" (P.duration_to_string d)

let () =
  show "duration" P.duration show_span
    [
      {|"315576000000.999999999s"|};
      {|"-315576000000.999999999s"|};
      {|"315576000001s"|};
      {|"-315576000001s"|};
      {|"9999999999999s"|};
      {|"000000000000001s"|};
      {|"0.000000001s"|};
      {|"-0s"|};
      {|"-0.000s"|};
      {|"1.000000000s"|};
      {|"1.010s"|};
      {|"1.00001s"|};
      {|"1.5S"|};
      {|" 1s"|};
      {|"1 s"|};
      {|"--1s"|};
      {|"PT1S"|};
      "1";
      "null";
    ];
  let span s = Option.get (Ptime.Span.of_float_s s) in
  show_enc "duration" P.duration show_span
    [ span (-1.5); span 0.000_000_000_5; span (-0.000_000_000_5); span (-1e-9) ];
  Printf.printf "  beyond the range: %s\n"
    (encoded P.duration (Ptime.Span.v (3652501, 0L)));
  show "date" P.date P.date_to_string
    [
      {|"2026-12-02"|};
      {|"2024-02-29"|};
      {|"0000-01-01"|};
      {|"2023-02-29"|};
      {|"2026-12-2"|};
      {|"2026-12-02T00:00:00Z"|};
      {|""|};
      "true";
    ];
  Printf.printf "  invalid date: %s\n" (encoded P.date (2023, 2, 29))

(* {1 Field masks} *)

let paths l = "[" ^ String.concat "; " l ^ "]"

let () =
  show "field_mask" P.field_mask paths
    [
      {|"displayName,labels.env"|};
      {|"fooBar.bazQux"|};
      {|"fooBAR"|};
      {|"a1b2,x0"|};
      {|""|};
      {|"foo_bar"|};
      {|"FooBar"|};
      {|"a.Foo"|};
      {|"a,,b"|};
      {|"a..b"|};
      {|"a."|};
      {|"a, b"|};
      "[]";
    ];
  show_enc "field_mask" P.field_mask paths
    [
      [ "display_name"; "labels.env" ];
      [ "a.b_c.d" ];
      [];
      [ "x_0" ];
      [ "_x" ];
      [ "x_" ];
      [ "foo__bar" ];
      [ "fooBar" ];
      [ "" ];
      [ "a..b" ];
      [ "a b" ];
    ];
  let res = function Ok s -> s | Error e -> "error: " ^ e in
  Printf.printf
    "  path_of_json \"labels.envName\": %s; path_to_json \"a.b_c\": %s\n"
    (res (P.field_mask_path_of_json "labels.envName"))
    (res (P.field_mask_path_to_json "a.b_c"));
  Printf.printf "  field_mask_to_string [\"x_0\"]: %s\n"
    (match P.field_mask_to_string [ "x_0" ] with
    | s -> s
    | exception Invalid_argument e -> "Invalid_argument: " ^ e);
  show "field_mask_json" P.field_mask_json paths
    [ {|"displayName,labels.env"|}; {|"foo_bar"|}; {|""|}; {|"a,,b"|}; "1" ]

(* {1 Struct, Value, ListValue, NullValue} *)

let () =
  show "value" P.value json_text
    [
      "null";
      "true";
      "1.5";
      {|"s"|};
      {|[1,null,"a",[],{}]|};
      {|{"a":1,"b":[true,null],"a":2}|};
      {|{"x":{"k":1,"k":{"k":3}}}|};
      "1e400";
      "[1e400]";
    ];
  let num f = Jsont.Json.number f in
  show_enc "value" P.value json_text
    [
      num 1.;
      num Float.nan;
      Jsont.Json.list [ num Float.infinity ];
      Jsont.Json.object'
        [ (Jsont.Json.name "a", num 1.); (Jsont.Json.name "a", num 2.) ];
      Jsont.Json.object'
        [
          ( Jsont.Json.name "a",
            Jsont.Json.object' [ (Jsont.Json.name "b", num Float.neg_infinity) ]
          );
        ];
    ];
  show "struct" P.struct_ json_text
    [ {|{"a":{"b":[1,2]}}|}; "{}"; "[]"; "null"; {|"x"|} ];
  show_enc "struct" P.struct_ json_text
    [ Jsont.Json.list []; Jsont.Json.object' [] ];
  show "list_value" P.list_value json_text
    [ {|[1,"a",null]|}; "[]"; "{}"; "null" ];
  show_enc "list_value" P.list_value json_text
    [ Jsont.Json.object' []; Jsont.Json.list [] ];
  show "null_value" P.null_value unit
    [ "null"; {|"NULL_VALUE"|}; "0"; "1"; {|"null"|}; "false" ]

(* {1 Wrappers, Empty, Any} *)

let () =
  show "string_value" P.string_value
    (opt (Printf.sprintf "%S"))
    [ {|""|}; {|"a"|}; "null"; "1" ];
  show "int64_value" P.int64_value (opt Int64.to_string)
    [ {|"5"|}; "5"; "null"; {|""|} ];
  show "uint64_value" P.uint64_value (opt P.uint64_to_string)
    [ {|"18446744073709551615"|}; "null" ];
  show "int32_value" P.int32_value (opt Int32.to_string)
    [ "5"; {|"5"|}; "null" ];
  show "uint32_value" P.uint32_value (opt Int64.to_string) [ "5"; "null"; "-5" ];
  show "double_value" P.double_value (opt hex) [ {|"NaN"|}; "0"; "null" ];
  show "float_value" P.float_value (opt hex) [ "0.1"; "null" ];
  show "bool_value" P.bool_value (opt string_of_bool)
    [ "false"; "null"; {|"true"|} ];
  show "bytes_value" P.bytes_value
    (opt (Printf.sprintf "%S"))
    [ {|""|}; {|"YQ"|}; "null" ];
  show "list of int32_value" (Jsont.list P.int32_value)
    (fun l -> String.concat "," (List.map (opt Int32.to_string) l))
    [ {|[1,null,"3"]|} ];
  show "empty" P.empty unit [ "{}"; {|{"a":1}|}; "[]"; "null" ];
  show "any" P.any json_text
    [
      {|{"@type":"type.googleapis.com/google.protobuf.Duration","value":"1.5s"}|};
      {|{"@type":"type.googleapis.com/a.B","x":1,"x":2}|};
      {|{"value":"1.5s"}|};
      {|{"@type":1}|};
      {|{"@type":"a","@type":1}|};
      {|{"@type":1,"@type":"a"}|};
      "[]";
    ];
  show_enc "any" P.any json_text
    [
      Jsont.Json.list [];
      Jsont.Json.object' [];
      Jsont.Json.object' [ (Jsont.Json.name "@type", Jsont.Json.string "u") ];
    ]

(* {1 Enums} *)

type color = Unspecified | Red | Green | Other of int

let color_name = function
  | Unspecified -> "Unspecified"
  | Red -> "Red"
  | Green -> "Green"
  | Other n -> Printf.sprintf "Other %d" n

let () =
  let cases =
    [
      ("COLOR_UNSPECIFIED", 0, Unspecified);
      ("RED", 1, Red);
      ("GREEN", 2, Green);
      ("VERT", 2, Green);
    ]
  in
  let open_color =
    P.enum ~kind:"Color"
      ~unknown:(fun n -> Other n)
      ~unknown_number:(function Other n -> Some n | _ -> None)
      cases
  in
  let closed_color = P.enum ~kind:"Color" cases in
  let inputs =
    [
      {|"RED"|};
      {|"VERT"|};
      "1";
      "2.0";
      "7";
      "-7";
      "1.5";
      "2147483648";
      {|"BLUE"|};
      {|"1"|};
      {|"red"|};
      "null";
    ]
  in
  show "enum (open)" open_color color_name inputs;
  show_enc "enum (open)" open_color color_name
    [ Red; Green; Unspecified; Other 7 ];
  show "enum (closed)" closed_color color_name [ "7"; {|"GREEN"|} ];
  show_enc "enum (closed)" closed_color color_name [ Other 7 ];
  show "enum (default kind)" (P.enum [ ("A", 1, ()) ]) unit [ {|"B"|} ]

(* {1 Round trips}

   Pseudo-random values, a fixed number of each, from a 64-bit linear
   congruential generator (the same values natively and under node). *)

let state = ref 0x2545F4914F6CDD1DL

let next64 () =
  state :=
    Int64.add (Int64.mul !state 6364136223846793005L) 1442695040888963407L;
  !state

(* 30 random bits: an int on every platform. *)
let bits30 () = Int64.to_int (Int64.shift_right_logical (next64 ()) 34)
let below n = bits30 () mod n

(* Values near the edges of a range, as often as values inside it. *)
let pick edges f =
  if below 4 = 0 then List.nth edges (below (List.length edges)) else f ()

let round_trip name n gen eq t =
  let bad = ref None in
  for _ = 1 to n do
    let v = gen () in
    if !bad = None then
      match encode t v with
      | Error e -> bad := Some ("encode: " ^ e)
      | Ok s -> (
          match decode t s with
          | Ok v' when eq v v' -> ()
          | Ok _ -> bad := Some ("differs: " ^ s)
          | Error e -> bad := Some (s ^ ": " ^ e))
  done;
  match !bad with
  | None -> Printf.printf "  %s: %d round trips\n" name n
  | Some e ->
      incr failures;
      Printf.printf "  %s: FAILED %s\n" name e

let same_float a b =
  (Float.is_nan a && Float.is_nan b)
  || Int64.bits_of_float a = Int64.bits_of_float b

let () =
  print_endline "round trips:";
  let n = 2000 in
  let i64 () = next64 () in
  round_trip "int64" n
    (fun () -> pick [ 0L; Int64.max_int; Int64.min_int; -1L ] i64)
    Int64.equal P.int64;
  round_trip "uint64" n
    (fun () -> pick [ 0L; -1L; Int64.min_int ] i64)
    Int64.equal P.uint64;
  round_trip "int32" n
    (fun () ->
      pick [ Int32.max_int; Int32.min_int ] (fun () -> Int64.to_int32 (i64 ())))
    Int32.equal P.int32;
  round_trip "uint32" n
    (fun () ->
      pick [ 0L; 0xFFFF_FFFFL ] (fun () -> Int64.logand (i64 ()) 0xFFFF_FFFFL))
    Int64.equal P.uint32;
  (* Integers also read back from a JSON number (exact below 2^53) and
     from a string with an exponent. *)
  let bad = ref 0 in
  for _ = 1 to n do
    let v = Int64.shift_right (next64 ()) 11 in
    let s = Int64.to_string v in
    if decode P.int64 s <> Ok v then incr bad;
    if decode P.int64 (Printf.sprintf "\"%s000e-3\"" s) <> Ok v then incr bad
  done;
  check "int64 from numbers and exponents" (!bad = 0);
  Printf.printf "  int64 from numbers and exponents: %d values\n" n;
  round_trip "double" n
    (fun () ->
      pick
        [
          0.;
          -0.;
          Float.nan;
          Float.infinity;
          Float.neg_infinity;
          Float.max_float;
          5e-324;
        ] (fun () -> Int64.float_of_bits (i64 ())))
    same_float P.double;
  round_trip "float" n
    (fun () ->
      pick
        [
          0.;
          Float.nan;
          Float.infinity;
          3.4028234663852886e38;
          Int32.float_of_bits 1l;
        ]
        (fun () -> Int32.float_of_bits (Int64.to_int32 (i64 ()))))
    same_float P.float;
  let bytes () = String.init (below 40) (fun _ -> Char.chr (below 256)) in
  round_trip "bytes" n bytes String.equal P.bytes;
  round_trip "bytes_url" n bytes String.equal P.bytes_url;
  let ns () =
    match below 4 with
    | 0 -> 0
    | 1 -> below 1000 * 1_000_000
    | 2 -> below 1_000_000 * 1000
    | _ -> below 1_000_000_000
  in
  (* Days from 0001-01-01 (-719162) to 9999-12-31 (2932896). *)
  let timestamp () =
    let d = -719162 + below 3652059 and s = below 86400 in
    let ps =
      Int64.add
        (Int64.mul (Int64.of_int s) 1_000_000_000_000L)
        (Int64.mul (Int64.of_int (ns ())) 1000L)
    in
    Option.get (Ptime.of_span (Ptime.Span.v (d, ps)))
  in
  round_trip "timestamp" n
    (fun () ->
      pick
        [
          Option.get (Ptime.of_date (1, 1, 1));
          Result.get_ok (P.timestamp_of_string "9999-12-31T23:59:59.999999999Z");
          Ptime.epoch;
        ]
        timestamp)
    Ptime.equal P.timestamp;
  let digits_ok = ref true in
  for _ = 1 to n do
    let s = P.timestamp_to_string (timestamp ()) in
    (* YYYY-MM-DDTHH:MM:SSZ, or with a dot and 3, 6 or 9 digits. *)
    if not (List.mem (String.length s) [ 20; 24; 27; 30 ]) then (
      Printf.printf "  digits: %s\n" s;
      digits_ok := false)
  done;
  check "timestamp digits" !digits_ok;
  let duration () =
    let s = Int64.rem (next64 ()) 315_576_000_001L in
    let neg = Int64.compare s 0L < 0 in
    let s = Int64.abs s and ns = ns () in
    let span =
      Ptime.Span.v
        ( Int64.to_int (Int64.div s 86400L),
          Int64.add
            (Int64.mul (Int64.rem s 86400L) 1_000_000_000_000L)
            (Int64.mul (Int64.of_int ns) 1000L) )
    in
    if neg then Ptime.Span.neg span else span
  in
  round_trip "duration" n
    (fun () ->
      pick
        [
          Ptime.Span.zero;
          Result.get_ok (P.duration_of_string "315576000000.999999999s");
          Result.get_ok (P.duration_of_string "-315576000000.999999999s");
        ]
        duration)
    Ptime.Span.equal P.duration;
  let name () =
    let b = Buffer.create 12 in
    Buffer.add_char b (Char.chr (97 + below 26));
    for _ = 1 to below 4 do
      (match below 3 with
      | 0 -> Buffer.add_char b '_'
      | 1 -> Buffer.add_char b (Char.chr (48 + below 10))
      | _ -> ());
      Buffer.add_char b (Char.chr (97 + below 26))
    done;
    Buffer.contents b
  in
  let path () =
    String.concat "." (List.init (1 + below 3) (fun _ -> name ()))
  in
  let mask () = List.init (below 4) (fun _ -> path ()) in
  round_trip "field_mask" n mask (List.equal String.equal) P.field_mask;
  round_trip "field_mask_json" n mask (List.equal String.equal)
    P.field_mask_json;
  let rec json depth =
    match below (if depth = 0 then 4 else 6) with
    | 0 -> Jsont.Json.null ()
    | 1 -> Jsont.Json.bool (below 2 = 0)
    | 2 ->
        Jsont.Json.number
          (Int64.float_of_bits (Int64.shift_right_logical (next64 ()) 2))
    | 3 -> Jsont.Json.string (name ())
    | 4 -> Jsont.Json.list (List.init (below 4) (fun _ -> json (depth - 1)))
    | _ ->
        Jsont.Json.object'
          (List.mapi
             (fun i _ ->
               ( Jsont.Json.name (Printf.sprintf "%s%d" (name ()) i),
                 json (depth - 1) ))
             (List.init (below 4) Fun.id))
  in
  round_trip "value" n (fun () -> json 3) Jsont.Json.equal P.value

let () =
  if !failures > 0 then (
    Printf.printf "%d checks FAILED\n" !failures;
    exit 1)
  else print_endline "all checks passed"
