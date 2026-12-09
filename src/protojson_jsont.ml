(* The ProtoJSON format of protocol buffers: scalar and well-known types.
   See the interface. *)

let fail fmt = Printf.ksprintf (fun e -> Jsont.Error.msg Jsont.Meta.none e) fmt

(* A codec of values carried as JSON strings, from a parser returning an
   error message. Other sorts of JSON values fail with "Expected string
   but found ...". *)
let of_string ~kind ~enc of_string =
  Jsont.map ~kind
    ~dec:(fun s ->
      match of_string s with
      | Ok v -> v
      | Error e -> Jsont.Error.msg Jsont.Meta.none e)
    ~enc Jsont.string

(* The same, but other sorts of JSON values fail with "Expected [kind]
   but found ...". *)
let of_string_kind ~kind ~enc parse =
  let t = of_string ~kind ~enc parse in
  Jsont.any ~kind ~dec_string:t ~enc:(fun _ -> t) ()

(* An encoding function that raises [Invalid_argument], as a codec's
   encoder: the message becomes the encoding error. *)
let checked_enc f v =
  match f v with v -> v | exception Invalid_argument e -> fail "%s" e

(* {1 Integers} *)

(* A number as written: the shortest form that reads back the same. *)
let number_text f =
  let short = Printf.sprintf "%.15g" f in
  if float_of_string_opt short = Some f then short else Printf.sprintf "%.17g" f

let is_digit c = c >= '0' && c <= '9'

(* An integer written as a decimal number: an optional sign, digits, an
   optional fraction and an optional exponent ([12], [-3], [+1], [1.0],
   [1e3], [15e-1]). [Some (negative, digits)] if its value is an
   integer, the digits without leading zeros (["0"] for zero), at most 21
   of them; [None] for anything else, including integers of more than 21
   digits (beyond any 64-bit integer). *)
let integer_digits s =
  let n = String.length s in
  let i = ref 0 in
  let negative = n > 0 && s.[0] = '-' in
  if n > 0 && (s.[0] = '-' || s.[0] = '+') then incr i;
  let digits () =
    let start = !i in
    while !i < n && is_digit s.[!i] do
      incr i
    done;
    String.sub s start (!i - start)
  in
  let whole = digits () in
  let frac =
    if !i < n && s.[!i] = '.' then (
      incr i;
      Some (digits ()))
    else None
  in
  let exponent =
    if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then (
      incr i;
      let negative = !i < n && s.[!i] = '-' in
      if !i < n && (s.[!i] = '-' || s.[!i] = '+') then incr i;
      let d = digits () in
      (* Leading zeros dropped; an exponent beyond 6 digits is either
         beyond every 64-bit integer or a fraction: kept as 10^6. *)
      let k = ref 0 and j = ref 0 in
      while !j < String.length d && d.[!j] = '0' do
        incr j
      done;
      let d = String.sub d !j (String.length d - !j) in
      if String.length d > 6 then k := 1_000_000
      else if d <> "" then k := int_of_string d;
      Some ((if negative then - !k else !k), String.length d + !j > 0))
    else Some (0, true)
  in
  match (frac, exponent) with
  | _ when whole = "" || !i <> n -> None
  | Some "", _ | _, (None | Some (_, false)) -> None
  | _, Some (e, true) ->
      let frac = Option.value ~default:"" frac in
      let m = whole ^ frac in
      let k = e - String.length frac in
      let j = ref 0 in
      while !j < String.length m && m.[!j] = '0' do
        incr j
      done;
      let m = String.sub m !j (String.length m - !j) in
      let len = String.length m in
      if m = "" then Some (false, "0")
      else if k >= 0 then
        if len + k > 21 then None else Some (negative, m ^ String.make k '0')
      else
        let drop = -k in
        if drop >= len then None
        else
          let kept = String.sub m 0 (len - drop) in
          if String.for_all (( = ) '0') (String.sub m (len - drop) drop) then
            Some (negative, kept)
          else None

let signed_of_digits (negative, d) =
  Int64.of_string_opt (if negative then "-" ^ d else d)

let unsigned_of_digits (negative, d) =
  if negative && d <> "0" then None
  else if String.length d > 20 then None
  else Int64.of_string_opt ("0u" ^ d)

let int64_of_string s = Option.bind (integer_digits s) signed_of_digits
let uint64_of_string s = Option.bind (integer_digits s) unsigned_of_digits

(* A JSON number as an int64: an integral one only (1.5 is not an
   integer); beyond 2^53 a JSON number is not exact (a float): the
   nearest one. *)
let int64_of_number f =
  if
    Float.is_integer f
    && f >= -9.223372036854775808e18
    && f < 9.223372036854775808e18
  then Some (Int64.of_float f)
  else None

let uint64_of_number f =
  if not (Float.is_integer f) then None
  else if f >= 0. && f < 9.223372036854775808e18 then Some (Int64.of_float f)
  else if f >= 9.223372036854775808e18 && f < 1.8446744073709551616e19 then
    Some (Int64.of_float (f -. 1.8446744073709551616e19))
  else None

(* JSON numbers or strings, read with [of_number] and [of_string], then
   checked by [check]; written with [enc]. *)
let integer ~kind ~of_number ~of_string ~check enc =
  Jsont.any ~kind
    ~dec_number:
      (Jsont.map ~kind
         ~dec:(fun f ->
           match Option.bind (of_number f) check with
           | Some v -> v
           | None -> fail "%s is not %s" (number_text f) kind)
         Jsont.number)
    ~dec_string:
      (Jsont.map ~kind
         ~dec:(fun s ->
           match Option.bind (of_string s) check with
           | Some v -> v
           | None -> fail "%S is not %s" s kind)
         Jsont.string)
    ~enc:(fun _ -> enc)
    ()

let int64 =
  integer ~kind:"int64" ~of_number:int64_of_number ~of_string:int64_of_string
    ~check:Option.some Jsont.int64_as_string

let uint64_to_string = Printf.sprintf "%Lu"

let uint64 =
  integer ~kind:"uint64" ~of_number:uint64_of_number ~of_string:uint64_of_string
    ~check:Option.some
    (Jsont.map ~kind:"uint64" ~enc:uint64_to_string Jsont.string)

let int32_of_int64 v =
  if Int64.compare v (-2147483648L) >= 0 && Int64.compare v 2147483647L <= 0
  then Some (Int64.to_int32 v)
  else None

let uint32_of_int64 v =
  if Int64.compare v 0L >= 0 && Int64.compare v 0xFFFF_FFFFL <= 0 then Some v
  else None

let int32 =
  integer ~kind:"int32" ~of_number:int64_of_number ~of_string:int64_of_string
    ~check:int32_of_int64
    (Jsont.map ~kind:"int32" ~enc:Int32.to_float Jsont.number)

let uint32_check v =
  if Int64.compare v 0L >= 0 && Int64.compare v 0xFFFF_FFFFL <= 0 then v
  else fail "%Ld is not uint32" v

let uint32 =
  integer ~kind:"uint32" ~of_number:int64_of_number ~of_string:int64_of_string
    ~check:uint32_of_int64
    (Jsont.map ~kind:"uint32"
       ~enc:(fun v -> Int64.to_float (uint32_check v))
       Jsont.number)

(* Ints: an int64 within the range of both the protobuf type and OCaml's
   int on this platform. *)
let int_of_int64 ~kind v =
  if
    Int64.compare v (Int64.of_int min_int) >= 0
    && Int64.compare v (Int64.of_int max_int) <= 0
  then Int64.to_int v
  else fail "%Ld is %s but not an int on this platform" v kind

let int32_int =
  Jsont.map ~kind:"int32"
    ~dec:(fun v -> int_of_int64 ~kind:"int32" (Int64.of_int32 v))
    ~enc:(fun i ->
      match int32_of_int64 (Int64.of_int i) with
      | Some v -> v
      | None -> fail "%d is not int32" i)
    int32

let uint32_int =
  Jsont.map ~kind:"uint32"
    ~dec:(int_of_int64 ~kind:"uint32")
    ~enc:(fun i ->
      match uint32_of_int64 (Int64.of_int i) with
      | Some v -> v
      | None -> fail "%d is not uint32" i)
    uint32

let sint32 = int32
let sfixed32 = int32
let fixed32 = uint32
let sint64 = int64
let sfixed64 = int64
let fixed64 = uint64

(* {1 Floating-point numbers} *)

(* A query parameter's text of a finite number. *)
let finite_text f =
  if Float.is_integer f && Float.abs f < 1e15 then Printf.sprintf "%.0f" f
  else Printf.sprintf "%.17g" f

let double_to_string f =
  if Float.is_nan f then "NaN"
  else if f = Float.infinity then "Infinity"
  else if f = Float.neg_infinity then "-Infinity"
  else finite_text f

let real_of_string ~kind s =
  match s with
  | "NaN" -> Ok Float.nan
  | "Infinity" -> Ok Float.infinity
  | "-Infinity" -> Ok Float.neg_infinity
  | _ -> (
      let decimal =
        s <> ""
        && String.for_all
             (function
               | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true | _ -> false)
             s
      in
      match if decimal then float_of_string_opt s else None with
      | Some f when Float.is_finite f -> Ok f
      | Some _ -> Error (Printf.sprintf "%S is out of the range of %ss" s kind)
      | None ->
          Error
            (Printf.sprintf
               "%S is not a %s (a number, NaN, Infinity or -Infinity)" s kind))

let double_of_string = real_of_string ~kind:"double"

let double_string =
  of_string ~kind:"double" ~enc:double_to_string double_of_string

(* A decimal beyond the range of doubles is refused, as a number or a
   string; below it, it reads as 0 or a subnormal. *)
let finite_number =
  Jsont.map ~kind:"double"
    ~dec:(fun f ->
      if Float.is_finite f then f
      else
        Jsont.Error.msg Jsont.Meta.none "a number out of the range of doubles")
    ~enc:Fun.id Jsont.number

let double =
  Jsont.any ~kind:"double" ~dec_null:Jsont.number ~dec_number:finite_number
    ~dec_string:double_string
    ~enc:(fun f -> if Float.is_finite f then Jsont.number else double_string)
    ()

(* Single precision: a double rounded to the nearest float (ties to
   even), through the bits of an int32. *)
let to_single f = Int32.float_of_bits (Int32.bits_of_float f)

(* The shortest decimal that rounds to the same float, as a double. *)
let shortest_single f =
  let rec go p =
    let s = Printf.sprintf "%.*g" p f in
    let g = float_of_string s in
    if p >= 9 || to_single g = f then g else go (p + 1)
  in
  go 1

let single_of_double f =
  if not (Float.is_finite f) then Ok f
  else
    let g = to_single f in
    if Float.is_finite g then Ok g else Error "out of the range of floats"

let float_of_string s =
  match real_of_string ~kind:"float" s with
  | Error e -> Error e
  | Ok f -> (
      match single_of_double f with
      | Ok g -> Ok g
      | Error _ -> Error (Printf.sprintf "%S is out of the range of floats" s))

let float_to_string f =
  match single_of_double f with
  | Ok g when Float.is_finite g -> finite_text (shortest_single g)
  | Ok g -> double_to_string g
  | Error _ ->
      invalid_arg
        (Printf.sprintf "%s is out of the range of floats" (number_text f))

let float =
  let kind = "float" in
  let finite =
    Jsont.map ~kind
      ~dec:(fun f ->
        if not (Float.is_finite f) then
          Jsont.Error.msg Jsont.Meta.none "a number out of the range of floats"
        else
          match single_of_double f with
          | Ok g -> g
          | Error _ -> fail "%s is out of the range of floats" (number_text f))
      ~enc:
        (checked_enc (fun f ->
             match single_of_double f with
             | Ok g -> shortest_single g
             | Error _ ->
                 invalid_arg
                   (Printf.sprintf "%s is out of the range of floats"
                      (number_text f))))
      Jsont.number
  in
  let strings = of_string ~kind ~enc:double_to_string float_of_string in
  Jsont.any ~kind
    ~dec_null:(Jsont.map ~kind ~dec:to_single Jsont.number)
    ~dec_number:finite ~dec_string:strings
    ~enc:(fun f -> if Float.is_finite f then finite else strings)
    ()

(* {1 Bytes} *)

let b64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode s =
  let n = String.length s in
  let b = Buffer.create ((n + 2) / 3 * 4) in
  let get i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let x = (get i lsl 16) lor (get (i + 1) lsl 8) lor get (i + 2) in
      for k = 0 to 3 do
        Buffer.add_char b
          (if i + k - 1 < n then b64.[(x lsr (18 - (6 * k))) land 63] else '=')
      done;
      go (i + 3))
  in
  go 0;
  Buffer.contents b

let base64url_encode s =
  String.map (function '+' -> '-' | '/' -> '_' | c -> c) (base64_encode s)

exception Base64 of string

(* Both alphabets, padded or not, and line breaks skipped (line-wrapped
   base64). Refused: other characters, a last group of one character
   (6 bits, not a byte), "=" before the end or more than two, and padding
   that does not complete the last group. Bits left over in the last
   group are ignored, as most decoders do. *)
let base64_decode s =
  let fail fmt = Printf.ksprintf (fun e -> raise (Base64 e)) fmt in
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - 65
    | 'a' .. 'z' as c -> Char.code c - 71
    | '0' .. '9' as c -> Char.code c + 4
    | '+' | '-' -> 62
    | '/' | '_' -> 63
    | c -> fail "Invalid base64 character %C" c
  in
  let b = Buffer.create (String.length s * 3 / 4) in
  let acc = ref 0 and bits = ref 0 and chars = ref 0 and pad = ref 0 in
  match
    String.iter
      (fun c ->
        match c with
        | '\n' | '\r' -> ()
        | '=' ->
            incr pad;
            if !pad > 2 then fail "Invalid base64: more than two '='"
        | c ->
            if !pad > 0 then fail "Invalid base64: '=' before the end";
            acc := (!acc lsl 6) lor value c land 0xffffff;
            bits := !bits + 6;
            incr chars;
            if !bits >= 8 then (
              bits := !bits - 8;
              Buffer.add_char b (Char.chr ((!acc lsr !bits) land 0xff))))
      s;
    if !chars mod 4 = 1 then
      fail "Invalid base64: a last group of one character";
    if !pad > 0 && (!chars + !pad) mod 4 <> 0 then
      fail "Invalid base64: padding that does not complete the last group"
  with
  | () -> Ok (Buffer.contents b)
  | exception Base64 e -> Error e

let bytes = of_string ~kind:"bytes" ~enc:base64_encode base64_decode

let bytes_url =
  of_string ~kind:"bytes (URL-safe)" ~enc:base64url_encode base64_decode

(* {1 Timestamps and dates} *)

let one_line s =
  String.concat " "
    (List.filter (( <> ) "")
       (String.split_on_char ' '
          (String.map (function '\n' -> ' ' | c -> c) s)))

let min_timestamp = Option.get (Ptime.of_date (1, 1, 1))
let timestamp_range = "0001-01-01T00:00:00Z to 9999-12-31T23:59:59.999999999Z"

(* The number of fractional digits of an RFC 3339 date-time: after
   YYYY-MM-DDTHH:MM:SS, which [Ptime.of_rfc3339 ~strict:true] checked. *)
let fraction_digits s =
  let n = String.length s in
  if n > 19 && s.[19] = '.' then (
    let i = ref 20 in
    while !i < n && is_digit s.[!i] do
      incr i
    done;
    !i - 20)
  else 0

let timestamp_of_string s =
  match Ptime.of_rfc3339 ~strict:true s with
  | Error (`RFC3339 (_, e)) ->
      Error
        (Printf.sprintf "%S is not an RFC 3339 date-time: %s" s
           (one_line (Format.asprintf "%a" Ptime.pp_rfc3339_error e)))
  | Ok (t, _, _) ->
      if fraction_digits s > 9 then
        Error
          (Printf.sprintf "%S is not a timestamp: more than 9 fractional digits"
             s)
      else if Ptime.compare t min_timestamp < 0 then
        Error
          (Printf.sprintf "%S is out of the range of timestamps (%s)" s
             timestamp_range)
      else Ok t

let nanoseconds_of_ps ps = Int64.to_int (Int64.div ps 1000L)

(* 0, 3, 6 or 9 fractional digits: the fewest that hold the
   nanoseconds. *)
let fraction_width ns =
  if ns = 0 then 0
  else if ns mod 1_000_000 = 0 then 3
  else if ns mod 1000 = 0 then 6
  else 9

let timestamp_to_string t =
  if Ptime.compare t min_timestamp < 0 then
    invalid_arg
      (Printf.sprintf "%s is out of the range of timestamps (%s)"
         (Ptime.to_rfc3339 ~tz_offset_s:0 t)
         timestamp_range)
  else
    let _, ps = Ptime.Span.to_d_ps (Ptime.frac_s t) in
    let frac_s = fraction_width (nanoseconds_of_ps ps) in
    Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s t

let timestamp =
  of_string_kind ~kind:"Timestamp"
    ~enc:(checked_enc timestamp_to_string)
    timestamp_of_string

let digits s i n =
  let rec go k acc =
    if k = n then Some acc
    else
      match s.[i + k] with
      | '0' .. '9' as c -> go (k + 1) ((acc * 10) + Char.code c - 48)
      | _ -> None
  in
  go 0 0

let date_of_string s =
  let parsed =
    if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then None
    else
      match (digits s 0 4, digits s 5 2, digits s 8 2) with
      | Some y, Some m, Some d when Ptime.of_date (y, m, d) <> None ->
          Some (y, m, d)
      | _ -> None
  in
  match parsed with
  | Some d -> Ok d
  | None -> Error (Printf.sprintf "%S is not a date (YYYY-MM-DD)" s)

let date_to_string ((y, m, d) as date) =
  if Ptime.of_date date = None then
    invalid_arg (Printf.sprintf "(%d, %d, %d) is not a date" y m d)
  else Printf.sprintf "%04d-%02d-%02d" y m d

let date =
  of_string_kind ~kind:"date" ~enc:(checked_enc date_to_string) date_of_string

(* {1 Durations} *)

let max_duration_s = 315_576_000_000L
let ps_per_s = 1_000_000_000_000L
let duration_range = "-315576000000.999999999s to 315576000000.999999999s"

let duration_of_string s =
  let fail () =
    Error (Printf.sprintf "%S is not a duration (seconds, as \"3.5s\")" s)
  in
  let n = String.length s in
  let digits t = t <> "" && String.for_all is_digit t in
  if n < 2 || s.[n - 1] <> 's' then fail ()
  else
    let body = String.sub s 0 (n - 1) in
    let neg = body <> "" && body.[0] = '-' in
    let body =
      if neg then String.sub body 1 (String.length body - 1) else body
    in
    let whole, frac =
      match String.index_opt body '.' with
      | Some i ->
          ( String.sub body 0 i,
            String.sub body (i + 1) (String.length body - i - 1) )
      | None -> (body, "")
    in
    if
      (not (digits whole))
      || (frac <> "" && not (digits frac))
      || String.length frac > 9
      || (String.contains body '.' && frac = "")
    then fail ()
    else if
      let significant =
        let j = ref 0 in
        while !j < String.length whole - 1 && whole.[!j] = '0' do
          incr j
        done;
        String.length whole - !j
      in
      significant > 12
      || Int64.compare (Int64.of_string whole) max_duration_s > 0
    then
      Error
        (Printf.sprintf "%S is out of the range of durations (%s)" s
           duration_range)
    else
      let secs = Int64.of_string whole in
      let nanos =
        if frac = "" then 0
        else
          int_of_string frac
          * int_of_string ("1" ^ String.make (9 - String.length frac) '0')
      in
      let d = Int64.to_int (Int64.div secs 86400L)
      and ps =
        Int64.add
          (Int64.mul (Int64.rem secs 86400L) ps_per_s)
          (Int64.mul (Int64.of_int nanos) 1000L)
      in
      match Ptime.Span.of_d_ps (d, ps) with
      | Some span -> Ok (if neg then Ptime.Span.neg span else span)
      | None -> fail ()

(* 0, 3, 6 or 9 fractional digits; finer than a nanosecond is
   truncated. *)
let duration_to_string span =
  let neg = Ptime.Span.compare span Ptime.Span.zero < 0 in
  let d, ps = Ptime.Span.to_d_ps (if neg then Ptime.Span.neg span else span) in
  let secs =
    Int64.add (Int64.mul (Int64.of_int d) 86400L) (Int64.div ps ps_per_s)
  in
  let nanos = nanoseconds_of_ps (Int64.rem ps ps_per_s) in
  if Int64.compare secs max_duration_s > 0 then
    invalid_arg
      (Printf.sprintf "%s%Lds is out of the range of durations (%s)"
         (if neg then "-" else "")
         secs duration_range)
  else
    let frac =
      match fraction_width nanos with
      | 0 -> ""
      | 3 -> Printf.sprintf ".%03d" (nanos / 1_000_000)
      | 6 -> Printf.sprintf ".%06d" (nanos / 1000)
      | _ -> Printf.sprintf ".%09d" nanos
    in
    let neg = neg && (secs <> 0L || nanos <> 0) in
    Printf.sprintf "%s%Ld%ss" (if neg then "-" else "") secs frac

let duration =
  of_string ~kind:"Duration"
    ~enc:(checked_enc duration_to_string)
    duration_of_string

(* {1 Field masks} *)

let is_blank = function ' ' | '\t' | '\n' | '\r' -> true | _ -> false

let field_mask_json_of_string s =
  if s = "" then Ok []
  else
    let paths = String.split_on_char ',' s in
    if List.exists (fun p -> p = "" || String.exists is_blank p) paths then
      Error
        (Printf.sprintf "%S is not a field mask (paths separated by commas)" s)
    else Ok paths

let field_mask_json_to_string = String.concat ","

let field_mask_json =
  of_string ~kind:"FieldMask" ~enc:field_mask_json_to_string
    field_mask_json_of_string

let is_lower c = c >= 'a' && c <= 'z'
let is_upper c = c >= 'A' && c <= 'Z'

let map_segments f path =
  let rec go acc = function
    | [] -> Ok (String.concat "." (List.rev acc))
    | seg :: rest -> (
        match f seg with Ok s -> go (s :: acc) rest | Error e -> Error e)
  in
  go [] (String.split_on_char '.' path)

let field_mask_path_to_json path =
  map_segments
    (fun seg ->
      let n = String.length seg in
      let b = Buffer.create n in
      let rec go i =
        if i >= n then Ok (Buffer.contents b)
        else
          let c = seg.[i] in
          if is_upper c then
            Error
              (Printf.sprintf "%S is not a field mask path: uppercase %C" path c)
          else if is_blank c then
            Error (Printf.sprintf "%S is not a field mask path: a blank" path)
          else if c = '_' then
            if i = 0 || i + 1 >= n || not (is_lower seg.[i + 1]) then
              Error
                (Printf.sprintf
                   "%S has no JSON name: each '_' must be inside a name and \
                    followed by a lowercase letter"
                   path)
            else (
              Buffer.add_char b (Char.uppercase_ascii seg.[i + 1]);
              go (i + 2))
          else (
            Buffer.add_char b c;
            go (i + 1))
      in
      if seg = "" then
        Error (Printf.sprintf "%S is not a field mask path: an empty name" path)
      else go 0)
    path

let field_mask_path_of_json path =
  map_segments
    (fun seg ->
      let n = String.length seg in
      let b = Buffer.create (n + 4) in
      let rec go i =
        if i >= n then Ok (Buffer.contents b)
        else
          let c = seg.[i] in
          if c = '_' then
            Error
              (Printf.sprintf "%S is not a JSON field mask path: it has a '_'"
                 path)
          else if is_blank c then
            Error
              (Printf.sprintf "%S is not a JSON field mask path: a blank" path)
          else if is_upper c then
            if i = 0 then
              Error
                (Printf.sprintf
                   "%S is not a JSON field mask path: a name starts with an \
                    uppercase letter"
                   path)
            else (
              Buffer.add_char b '_';
              Buffer.add_char b (Char.lowercase_ascii c);
              go (i + 1))
          else (
            Buffer.add_char b c;
            go (i + 1))
      in
      if seg = "" then
        Error
          (Printf.sprintf "%S is not a JSON field mask path: an empty name" path)
      else go 0)
    path

let all_ok f l =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest -> (
        match f x with Ok y -> go (y :: acc) rest | Error e -> Error e)
  in
  go [] l

let field_mask_of_string s =
  if s = "" then Ok []
  else all_ok field_mask_path_of_json (String.split_on_char ',' s)

let field_mask_to_string paths =
  match all_ok field_mask_path_to_json paths with
  | Ok l -> String.concat "," l
  | Error e -> invalid_arg e

let field_mask =
  of_string ~kind:"FieldMask"
    ~enc:(checked_enc field_mask_to_string)
    field_mask_of_string

(* {1 Struct, Value, ListValue, NullValue} *)

module Names = Set.Make (String)

(* Decoded values: duplicate names, the last one wins (at its place);
   numbers beyond the range of doubles fail. *)
let rec value_dec (j : Jsont.json) : Jsont.json =
  match j with
  | Null _ | Bool _ | String _ -> j
  | Number (f, _) ->
      if Float.is_finite f then j
      else
        Jsont.Error.msg Jsont.Meta.none "a number out of the range of doubles"
  | Array (l, m) -> Array (List.map value_dec l, m)
  | Object (mems, m) ->
      let _, kept =
        List.fold_left
          (fun (seen, kept) (((n, _), _) as mem) ->
            if Names.mem n seen then (seen, kept)
            else (Names.add n seen, mem :: kept))
          (Names.empty, []) (List.rev mems)
      in
      Object (List.map (fun (n, v) -> (n, value_dec v)) kept, m)

(* Values to encode: numbers must be finite, names unique. *)
let rec value_enc (j : Jsont.json) : Jsont.json =
  match j with
  | Null _ | Bool _ | String _ -> j
  | Number (f, _) ->
      if Float.is_finite f then j
      else
        fail "%s has no JSON number (a Value would read back as a string)"
          (double_to_string f)
  | Array (l, _) ->
      List.iter (fun v -> ignore (value_enc v)) l;
      j
  | Object (mems, _) ->
      ignore
        (List.fold_left
           (fun seen ((n, _), v) ->
             if Names.mem n seen then fail "Duplicate member %S" n
             else (
               ignore (value_enc v);
               Names.add n seen))
           Names.empty mems);
      j

let value = Jsont.map ~kind:"Value" ~dec:value_dec ~enc:value_enc Jsont.json

let struct_ =
  let kind = "Struct" in
  Jsont.any ~kind
    ~dec_object:(Jsont.map ~kind ~dec:value_dec Jsont.json_object)
    ~enc:(function
      | Jsont.Object _ -> Jsont.map ~kind ~enc:value_enc Jsont.json
      | j ->
          fail "A Struct is an object, not %s"
            (Jsont.Sort.to_string (Jsont.Json.sort j)))
    ()

let list_value =
  let kind = "ListValue" in
  Jsont.any ~kind
    ~dec_array:(Jsont.map ~kind ~dec:value_dec Jsont.json_array)
    ~enc:(function
      | Jsont.Array _ -> Jsont.map ~kind ~enc:value_enc Jsont.json
      | j ->
          fail "A ListValue is an array, not %s"
            (Jsont.Sort.to_string (Jsont.Json.sort j)))
    ()

let null_value =
  let kind = "NullValue" in
  Jsont.any ~kind ~dec_null:(Jsont.null ())
    ~dec_string:
      (Jsont.map ~kind
         ~dec:(function
           | "NULL_VALUE" -> () | s -> fail "%S is not a NullValue" s)
         Jsont.string)
    ~dec_number:
      (Jsont.map ~kind
         ~dec:(fun f ->
           if f = 0. then () else fail "%s is not a NullValue" (number_text f))
         Jsont.number)
    ~enc:(fun () -> Jsont.null ())
    ()

(* {1 Wrappers and Empty} *)

let wrapper t = Jsont.option ~kind:(Jsont.kind t) t
let double_value = wrapper double
let float_value = wrapper float
let int64_value = wrapper int64
let uint64_value = wrapper uint64
let int32_value = wrapper int32
let uint32_value = wrapper uint32
let bool_value = wrapper Jsont.bool
let string_value = wrapper Jsont.string
let bytes_value = wrapper bytes

let empty =
  Jsont.Object.map ~kind:"Empty" ()
  |> Jsont.Object.skip_unknown |> Jsont.Object.finish

(* {1 Any} *)

(* An object with a string member "@type", its duplicate members
   dropped first. *)
let check_any (j : Jsont.json) =
  match j with
  | Object (mems, _) -> (
      match List.find_opt (fun ((n, _), _) -> n = "@type") mems with
      | Some (_, String _) -> j
      | Some _ -> fail "An Any's \"@type\" is a string"
      | None -> fail "An Any has a \"@type\" member")
  | j ->
      fail "An Any is an object, not %s"
        (Jsont.Sort.to_string (Jsont.Json.sort j))

let any =
  let kind = "Any" in
  Jsont.any ~kind
    ~dec_object:
      (Jsont.map ~kind
         ~dec:(fun j -> check_any (value_dec j))
         Jsont.json_object)
    ~enc:(fun _ ->
      Jsont.map ~kind ~enc:(fun j -> value_enc (check_any j)) Jsont.json)
    ()

(* {1 Enums} *)

let enum ?(kind = "enum") ?unknown ?unknown_number cases =
  let by_name name = List.find_opt (fun (n, _, _) -> n = name) cases in
  let by_number k = List.find_opt (fun (_, n, _) -> n = k) cases in
  let of_number f =
    match
      if Float.is_integer f && f >= -2147483648. && f <= 2147483647. then
        Some (int_of_float f)
      else None
    with
    | None -> fail "%s is not %s (a name or an int32)" (number_text f) kind
    | Some k -> (
        match (by_number k, unknown) with
        | Some (_, _, v), _ -> v
        | None, Some f -> f k
        | None, None -> fail "%d is not a value of %s" k kind)
  in
  let name =
    Jsont.map ~kind
      ~dec:(fun s ->
        match by_name s with
        | Some (_, _, v) -> v
        | None -> fail "%S is not a value of %s" s kind)
      ~enc:(fun v ->
        match List.find_opt (fun (_, _, v') -> v' = v) cases with
        | Some (n, _, _) -> n
        | None -> fail "A value of %s without name" kind)
      Jsont.string
  in
  let number =
    Jsont.map ~kind ~dec:of_number
      ~enc:(fun v ->
        match Option.bind unknown_number (fun f -> f v) with
        | Some n -> float_of_int n
        | None -> fail "A value of %s without name nor number" kind)
      Jsont.number
  in
  Jsont.any ~kind ~dec_string:name ~dec_number:number
    ~enc:(fun v ->
      if List.exists (fun (_, _, v') -> v' = v) cases then name else number)
    ()
