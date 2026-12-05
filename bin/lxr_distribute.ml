(* copies the chunks of an assembly to sinks (PUT) or back (GET);
   the plan, the copies and the retries are Coq code (theories/Distribution.v).
   With a database (-D), PUT records the copies (relation relchunks) and GET
   without weights fetches every chunk from the sinks recorded for it; without
   a record it first asks the sinks which chunks they hold *)

open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

(* example:
   dune exec bin/lxr_distribute.exe -- -v -d PUT -n 16 -x ../elykseer.chunks -i $MYID -a $AID -c sinks.json 4 99
*)

let arg_verbose = ref false
let arg_weights : int list ref = ref []
let arg_aid = ref ""
let arg_chunkpath = ref ""
let arg_configpath = ref ""
let arg_nchunks : int ref = ref 0  (* 0: not given *)
let arg_dbpath = ref ""
let arg_myid = ref Cli.default_myid
let arg_direction = ref "PUT"  (* or GET *)
let arg_insecure = ref false

let argspec =
  [
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-d", Arg.Set_string arg_direction, "sets direction of copy: GET | PUT (default)");
    ("-a", Arg.Set_string arg_aid, "sets assembly id; - reads it from stdin");
    ("-x", Arg.Set_string arg_chunkpath, "sets path for encrypted chunks");
    ("-n", Cli.nchunks_spec arg_nchunks, "sets number of chunks (16-256) per assembly; required without -D, else taken from the database");
    ("-D", Arg.Set_string arg_dbpath, "sets path of the meta data database: PUT records the copies, GET without weights uses the record");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("-c", Arg.Set_string arg_configpath, "sets path for sink configuration file");
    ("--insecure", Arg.Set arg_insecure, "allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
  ]

let usage_msg = "lxr_distribute -a aid -x chunkpath -c sinks.json (-n nchunks | -D dbpath) [-d GET|PUT] [-i myid] [-v] [--insecure] <weight1> [<weight2>] ...\n  weights, one per sink, may be omitted for -d GET with -D"

let anon_args_fun fn =
  match int_of_string_opt fn with
  | Some w when w >= 0 -> arg_weights := w :: !arg_weights
  | _ -> raise (Arg.Bad (Printf.sprintf "weight must be a non-negative integer: '%s'" fn))

let sink_label = function
  | Distribution.FS s -> "FS " ^ s.name
  | Distribution.S3 s -> "S3 " ^ s.name

let result_label = function
  | Distribution.Copied -> "copied"
  | Distribution.Present -> "present"
  | Distribution.Retry c -> Printf.sprintf "retry %d" (Conversion.z2i c)
  | Distribution.Failed c -> Printf.sprintf "failed %d" (Conversion.z2i c)

(* the number of chunks of the assembly, from its key in the database *)
let nchunks_in_db conf aid =
  let%lwt db = Relkeys.new_map conf in
  let%lwt key = Relkeys.find aid db in
  let%lwt () = Relkeys.close_map db in
  Lwt.return (Option.map (fun (k : Assembly.keyinformation) -> Conversion.p2i k.localnchunks) key)

let find_record conf aid =
  let%lwt db = Relchunks.new_map conf in
  let%lwt r = Relchunks.find aid db in
  let%lwt () = Relchunks.close_map db in
  Lwt.return r

(* merges the copies into the record; returns the keys of the chunks that differ from it *)
let save_record conf aid fresh =
  let%lwt db = Relchunks.new_map conf in
  let%lwt r = match%lwt Relchunks.find aid db with
    | Error msg -> Lwt.return (Error msg)
    | Ok old ->
      let chunks, conflicts = Relchunks.merge (Option.value old ~default:[]) fresh in
      Lwt.map (Result.map (fun _ -> conflicts)) (Relchunks.add aid chunks db) in
  let%lwt () = Relchunks.close_map db in
  Lwt.return r

let failure code msg = Printf.eprintf "%s\n" msg; exit code

(* true if the copies, pairs of (sink name, key), are now in the record *)
let record_copies conf aid keys copied =
  copied = [] ||
  let fresh = Relchunks.describe ~chunkpath:conf.path_chunks ~stored:(Relchunks.utc_now ()) keys ~copied in
  match Lwt_main.run (save_record conf aid fresh) with
  | Error msg -> Printf.eprintf "%s\n" msg; false
  | Ok conflicts ->
    List.iter (Printf.eprintf "%s: differs from the recorded chunk, its new copies are not recorded\n") conflicts;
    conflicts = []

(* asks every sink for every chunk. The answers are recorded only if all sinks
   gave one: a partial record would hide the other copies from the next GET.
   Returns the entries for plan_get and whether recording went well *)
let discover conf aid dbpath sinks keys =
  let answers = Distribution.ask Distribution.sink_size sinks keys in
  let held = Distribution.holders Distribution.sink_name answers in
  let copied = List.concat_map (fun (k, names) -> List.map (fun n -> (n, k)) names) held in
  if copied = [] then
    failure 1 (Printf.sprintf "no distribution of assembly '%s' is recorded in '%s', and no sink answered with one of its chunks" (Assembly.short_aid aid) dbpath);
  Printf.eprintf "no record of assembly '%s': found %d copies on the sinks\n" (Assembly.short_aid aid) (List.length copied);
  if Distribution.all_answered answers then (held, record_copies conf aid keys copied)
  else begin
    Printf.eprintf "not recorded: a sink did not answer\n"; (held, true)
  end

let main () = Arg.parse argspec anon_args_fun usage_msg;
  Cli.require argspec usage_msg [("-a", !arg_aid); ("-x", !arg_chunkpath); ("-c", !arg_configpath)];
  arg_aid := Cli.read_aid argspec usage_msg !arg_aid;
  let direction = match !arg_direction with
    | "PUT" -> Distribution.PUT
    | "GET" -> Distribution.GET
    | _ -> Cli.usage_error argspec usage_msg "-d must be GET or PUT" in
  let with_db = !arg_dbpath <> "" in
  let from_record = with_db && !arg_weights = [] && direction = Distribution.GET in
  if !arg_weights = [] && not from_record then
    Cli.usage_error argspec usage_msg "missing weights: one per sink (only -d GET with -D needs none)";
  (* no default: a number that is too small would leave out chunks and still succeed *)
  if not with_db && !arg_nchunks = 0 then
    Cli.usage_error argspec usage_msg "missing -n: only -D takes the number of chunks from the database";
  Cli.warn_default_myid !arg_myid;
  if with_db then begin
    (* the database paths are built from characters 5 and 6 of the identifier *)
    if String.length !arg_aid < 6 then Cli.usage_error argspec usage_msg "-a: not an assembly id";
    Cli.require_db !arg_dbpath
  end;
  let tracer = if !arg_verbose then Tracer.stdoutTracerDebug else Tracer.stdoutTracerWarning in
  let conf : configuration = {
                  config_nchunks = Nchunks.from_int (max !arg_nchunks Cli.min_nchunks);
                  path_chunks = !arg_chunkpath;
                  path_db     = if with_db then !arg_dbpath else Filename.concat (Filename.get_temp_dir_name ()) "db";
                  my_id       = !arg_myid;
                  trace       = tracer } in
  let n =
    if not with_db then !arg_nchunks
    else match Lwt_main.run (nchunks_in_db conf !arg_aid) with
      | None -> failure 2 (Printf.sprintf "no key for assembly '%s' in '%s' (check -a and -i)" (Assembly.short_aid !arg_aid) !arg_dbpath)
      | Some n when !arg_nchunks <> 0 && !arg_nchunks <> n ->
        failure 2 (Printf.sprintf "assembly '%s' has %d chunks, not %d (-n)" (Assembly.short_aid !arg_aid) n !arg_nchunks)
      | Some n -> n in
  let nchunks = Nchunks.from_int n in
  let sinks = match Sinkconfig.load ~insecure:!arg_insecure conf !arg_configpath with
    | Ok (_, sinks) -> sinks
    | Error msg -> failure 2 msg in
  let keys = Distribution.enumerate_chunk_keys conf !arg_aid nchunks in
  let discovery_recorded = ref true in
  let plan =
    if from_record then begin
      let held = match Lwt_main.run (find_record conf !arg_aid) with
        | Error msg -> failure 1 msg
        | Ok (Some chunks) -> List.map (fun k -> (k, Relchunks.sinks_of k chunks)) keys
        | Ok None ->
          let held, ok = discover conf !arg_aid !arg_dbpath sinks keys in
          discovery_recorded := ok;
          held in
      List.iter (Printf.eprintf "%s: no configured sink holds this chunk\n")
        (Distribution.unheld Distribution.sink_name sinks held);
      Distribution.plan_get Distribution.sink_name sinks held
    end else
      let ws = List.rev_map Conversion.i2n !arg_weights in
      (* a sum above nchunks stores chunks on more than one sink *)
      match Distribution.plan sinks ws keys with
      | Some p -> p
      | None ->
        Cli.usage_error argspec usage_msg
          (Printf.sprintf "need one weight per sink (%d weights for %d sinks) summing up to at least the %d chunks (sum %d)"
             (List.length ws) (List.length sinks) n (List.fold_left (+) 0 !arg_weights)) in
  List.iteri (fun i (s, ks) ->
      Printf.printf "%d : %s, %d chunks\n" (i + 1) (sink_label s) (List.length ks);
      if !arg_verbose then List.iteri (fun j k -> Printf.printf "  %d: %s\n" (j + 1) k) ks)
    plan;
  let results = Distribution.run direction plan in
  List.iter (fun (f : _ Distribution.final) ->
      let ok = Distribution.is_ok f.f_result in
      if !arg_verbose || not ok then
        Printf.printf "%s %s: %s after %d attempt%s\n" (sink_label f.f_sink) f.f_key
          (result_label f.f_result) (Sinkconfig.int_of_nat f.f_attempts) (if Sinkconfig.int_of_nat f.f_attempts = 1 then "" else "s"))
    results;
  let copied = List.filter_map (fun (f : _ Distribution.final) ->
      if Distribution.is_ok f.f_result then Some (Distribution.sink_name f.f_sink, f.f_key) else None) results in
  let recorded =
    !discovery_recorded && (direction <> Distribution.PUT || not with_db || record_copies conf !arg_aid keys copied) in
  (* PUT: every planned copy; GET: every chunk from at least one sink *)
  if not (Distribution.run_ok direction keys results) then begin
    let nfailed = List.length (List.filter (fun (f : _ Distribution.final) -> not (Distribution.is_ok f.f_result)) results) in
    if nfailed = 0 then Printf.eprintf "distribution incomplete: chunks are missing\n"
    else Printf.eprintf "distribution incomplete: %d cop%s failed\n" nfailed (if nfailed = 1 then "y" else "ies");
    1
  end
  else if recorded then 0 else 1

let () = exit (main ())
