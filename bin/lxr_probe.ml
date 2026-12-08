(* checks copies of chunks on sinks: one request (JSON) per line on stdin, one
   result per line on stdout. It opens no database; what a result means is Coq
   code (theories/Distribution.v). lxr_audit is the tool that uses it *)

open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

(* example:
   echo '{"sink":"fs_copy","key":"ab/cd/<cident>.lxr","mode":"exists"}' | lxr_probe -c sinks.json
*)

let arg_configpath = ref ""
let arg_insecure = ref false

let argspec =
  [
    ("-c", Arg.Set_string arg_configpath, "sets path for sink configuration file");
    ("--insecure", Arg.Set arg_insecure, "allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
  ]

let usage_msg = "lxr_probe -c sinks.json [--insecure] < requests"

let anon_args_fun a = raise (Arg.Bad (Printf.sprintf "unexpected argument: '%s'" a))

(* the result, and what was compared: a chunk without tags is only asked for its size.
   [tmp] receives the tags *)
let check tmp sink (r : Probeio.request) size =
  let digest = Distribution.sink_digest sink r.key r.tagkey in
  if r.tagkey = "" then (Distribution.probe size digest r.mode, r.mode) else
    let segment = match r.mode with Distribution.ProbeRange (i, _) -> Some i | _ -> None in
    let result, compared =
      Distribution.probe_tagged size (fun () -> Distribution.get_tags sink r.key tmp) digest segment in
    (result, if compared then r.mode else Distribution.ProbeExists)

let probe tmp sink (r : Probeio.request) =
  let t0 = Elykseer_base.Clock.now_us () in
  let size = Distribution.sink_size sink r.key in
  let t1 = Elykseer_base.Clock.now_us () in
  let result, mode = check tmp sink r size in
  let t2 = Elykseer_base.Clock.now_us () in
  { Probeio.rsink = r.sink; rkey = r.key; result; lat_us = t1 - t0; us = t2 - t0;
    bytes = Conversion.n2i (Distribution.probe_bytes mode result) }

let main () = Arg.parse argspec anon_args_fun usage_msg;
  Cli.require argspec usage_msg [("-c", !arg_configpath)];
  (* only results go to stdout: what a library prints must not get between them *)
  let out = Unix.out_channel_of_descr (Unix.dup Unix.stdout) in
  Unix.dup2 Unix.stderr Unix.stdout;
  let conf : configuration = {
                  config_nchunks = Nchunks.from_int Cli.min_nchunks;
                  path_chunks = "";
                  path_db     = "";
                  my_id       = Cli.default_myid;
                  trace       = Tracer.stdoutTracerWarning } in
  let sinks = match Sinkconfig.load ~insecure:!arg_insecure conf !arg_configpath with
    | Ok (_, sinks) -> sinks
    | Error msg -> Printf.eprintf "%s\n" msg; exit 2 in
  let dir = Filename.temp_dir "lxr_probe" "" in
  let tmp = Filename.concat dir "tags" in
  Fun.protect ~finally:(fun () -> ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]))) @@ fun () ->
  let rec loop code =
    match In_channel.input_line stdin with
    | None -> code
    | Some "" -> loop code
    | Some line ->
      let invalid msg = Printf.eprintf "invalid request: %s\n%!" msg; loop 2 in
      match Probeio.request_of_line line with
      | Error msg -> invalid msg
      | Ok r ->
        match List.find_opt (fun s -> Distribution.sink_name s = r.sink) sinks with
        | None -> invalid (Printf.sprintf "sink '%s' is not configured" r.sink)
        | Some s ->
          let response = probe tmp s r in
          output_string out (Probeio.response_to_line response ^ "\n");
          flush out;
          loop (if Distribution.is_healthy response.result then code else max code 1) in
  loop 0

let () = exit (main ())
