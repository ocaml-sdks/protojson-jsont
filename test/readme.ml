(* The example of README.md. *)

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
