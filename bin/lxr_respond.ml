(* answers challenges next to the data, in a directory that holds chunks as an FS
   or SFTP sink lays them out: one request (JSON) per line on stdin, one answer per
   line on stdout. It stores nothing; what it answers is Coq code
   (theories/Distribution.v). lxr_audit is the tool that uses it *)

open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

(* example, as "respond" of a sink in sinks.json:
   [ "ssh", "lxr@box.example.com", "lxr_respond", "-r", "/srv/lxr" ]
*)

let arg_basepath = ref ""

let argspec = [ ("-r", Arg.Set_string arg_basepath, "sets the directory that holds the chunks") ]

let usage_msg = "lxr_respond -r directory < challenges"

let anon_args_fun a = raise (Arg.Bad (Printf.sprintf "unexpected argument: '%s'" a))

let main () = Arg.parse argspec anon_args_fun usage_msg;
  Cli.require argspec usage_msg [("-r", !arg_basepath)];
  let conf : configuration = {
                  config_nchunks = Nchunks.from_int Cli.min_nchunks;
                  path_chunks = "";
                  path_db     = "";
                  my_id       = Cli.default_myid;
                  trace       = Tracer.stdoutTracerWarning } in
  let fields = List.fold_left (fun m (k, v) -> Distribution.SMap.add k v m) Distribution.SMap.empty
      [ "name", "respond"; "user", "*"; "basepath", !arg_basepath ] in
  let sink = match Distribution.FSSink.init conf fields with
    | Some s -> Distribution.FS s
    | None -> Printf.eprintf "cannot use '%s'\n" !arg_basepath; exit 2 in
  let rec loop code =
    match In_channel.input_line stdin with
    | None -> code
    | Some "" -> loop code
    | Some line ->
      match Probeio.challenge_of_line line with
      | Error msg -> Printf.eprintf "invalid request: %s\n%!" msg; loop 2
      | Ok (key, k) ->
        print_endline (Probeio.answer_to_line key (Distribution.respond sink key k));
        loop code in
  loop 0

let () = exit (main ())
