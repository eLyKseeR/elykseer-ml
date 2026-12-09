(* test helper for test_sinks.sh: changes objects on a sink behind the back of the
   tools. usage: sinkctl sinks.json <sink> (remove <key> | upload <key> <file>) *)

open Elykseer__Lxr
open Elykseer_utils

(* any file, also one of the wrong size, which a put of a sink refuses *)
let upload sink key file =
  let open Distribution in
  match sink with
  | FS s ->
    let target = FSSink.sink_path s key in
    ignore (Sys.command (Filename.quote_command "mkdir" ["-p"; Filename.dirname target]));
    Out_channel.with_open_bin target (fun oc ->
        output_string oc (In_channel.with_open_bin file In_channel.input_all));
    true
  | S3 s -> is_ok (S3Transport.result (S3Transport.put s.connection s.creds (S3Sink.resource s key) (S3Sink.part_resource s key) file))
  | DAV s -> is_ok (DavTransport.result (DavTransport.put s.connection s.creds (DavSink.resource s key) (DavSink.part_resource s key) file))
  | SFTP s -> is_ok (SftpTransport.result (SftpTransport.put s.connection s.creds (SftpSink.resource s key) (SftpSink.part_resource s key) file))
  | RCLONE s -> is_ok (RcloneTransport.result (RcloneTransport.put s.connection s.creds (RcloneSink.resource s key) (RcloneSink.part_resource s key) file))
  | IMAP s -> is_ok (ImapTransport.result (ImapTransport.put s.connection s.creds (ImapSink.resource s key) (ImapSink.part_resource s key) file))

let () =
  let conf : Configuration.configuration =
    { config_nchunks = Nchunks.from_int 16; path_chunks = ""; path_db = ""; my_id = "sinkctl";
      trace = Tracer.nullTracer } in
  let sink config name =
    match Sinkconfig.load ~insecure:true conf config with
    | Error msg -> prerr_endline msg; exit 2
    | Ok (_, sinks) -> List.find (fun s -> Distribution.sink_name s = name) sinks in
  let remove s key = Distribution.is_ok (Distribution.sink_remove s key) in
  match Array.to_list Sys.argv with
  | [ _; config; name; "remove"; key ] -> exit (if remove (sink config name) key then 0 else 1)
  | [ _; config; name; "upload"; key; file ] ->
    let s = sink config name in
    (* removed first: a mailbox would keep both messages *)
    exit (if remove s key && upload s key file then 0 else 1)
  | _ -> prerr_endline "usage: sinkctl sinks.json <sink> (remove <key> | upload <key> <file>)"; exit 2
