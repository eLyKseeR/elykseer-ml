(* copies the chunks of an assembly to sinks (PUT) or back (GET);
   the plan, the copies, the retries and the choice of the sources are Coq code
   (theories/Distribution.v). GET fetches every chunk from one sink that holds it,
   the best one first. With a database (-D), PUT records the copies (relation
   relchunks) and GET without weights uses the record; without a record it first
   asks the sinks which chunks they hold *)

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
let arg_signer = ref ""
let arg_myid = ref Cli.default_myid
let arg_direction = ref "PUT"  (* or GET *)
let arg_insecure = ref false
let arg_metricspath = ref ""
let arg_dryrun = ref false

let argspec =
  [
    Keysetup.signer_spec arg_signer;
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-d", Arg.Set_string arg_direction, "sets direction of copy: GET | PUT (default)");
    ("-a", Arg.Set_string arg_aid, "sets assembly id; - reads it from stdin");
    ("-x", Arg.Set_string arg_chunkpath, "sets path for encrypted chunks");
    ("-n", Cli.nchunks_spec arg_nchunks, "sets number of chunks (16-256) per assembly; required without -D, else taken from the database");
    ("-D", Arg.Set_string arg_dbpath, "sets path of the meta data database: PUT records the copies, GET without weights uses the record");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("-c", Arg.Set_string arg_configpath, "sets path for sink configuration file");
    ("-m", Arg.Set_string arg_metricspath, "sets path of the repository for transfer measurements (created if missing): they decide which sinks GET prefers");
    ("--dry-run", Arg.Set arg_dryrun, "shows the plan and what it costs; nothing is transferred or written");
    ("--insecure", Arg.Set arg_insecure, "allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
  ]

let usage_msg = "lxr_distribute -a aid -x chunkpath -c sinks.json (-n nchunks | -D dbpath) [-d GET|PUT] [-m metricspath] [--dry-run] [-i myid] [-v] [--insecure] <weight1> [<weight2>] ...\n  weights, one per sink, may be omitted for -d GET with -D"

let anon_args_fun fn =
  match int_of_string_opt fn with
  | Some w when w >= 0 -> arg_weights := w :: !arg_weights
  | _ -> raise (Arg.Bad (Printf.sprintf "weight must be a non-negative integer: '%s'" fn))

let sink_label s = Sinkconfig.kind s ^ " " ^ Distribution.sink_name s

let result_label = function
  | Distribution.Copied -> "copied"
  | Distribution.Present -> "present"
  | Distribution.Retry c -> Printf.sprintf "retry %d" (Conversion.z2i c)
  | Distribution.Failed c when c = Distribution.hedged_out -> "given up, another sink was faster"
  | Distribution.Failed c -> Printf.sprintf "failed %d" (Conversion.z2i c)

(* the number of chunks of the assembly, from its key in the database *)
let nchunks_in_db conf aid =
  let%lwt db = Relkeys.new_map conf in
  let%lwt key = Relkeys.find aid db in
  let%lwt () = Relkeys.close_map db in
  Lwt.return (Option.map (fun (k : Assembly.keyinformation) -> Conversion.p2i k.localnchunks) key)

let failure code msg = Printf.eprintf "%s\n" msg; exit code

let print_plan plan =
  List.iteri (fun i (s, ks) ->
      Printf.printf "%d : %s, %d chunks\n" (i + 1) (sink_label s) (List.length ks);
      if !arg_verbose then List.iteri (fun j k -> Printf.printf "  %d: %s\n" (j + 1) k) ks)
    plan

let print_results results =
  List.iter (fun (f : _ Distribution.final) ->
      let ok = Distribution.is_ok f.f_result in
      if !arg_verbose || not (ok || f.f_result = Distribution.Failed Distribution.hedged_out) then
        Printf.printf "%s %s: %s after %d attempt%s\n" (sink_label f.f_sink) f.f_key
          (result_label f.f_result) (Sinkconfig.int_of_nat f.f_attempts) (if Sinkconfig.int_of_nat f.f_attempts = 1 then "" else "s"))
    results

(* 1 if the chunks did not all arrive *)
let incomplete results =
  let nfailed = List.length (List.filter (fun (f : _ Distribution.final) ->
      not (Distribution.is_ok f.f_result || f.f_result = Distribution.Failed Distribution.hedged_out)) results) in
  if nfailed = 0 then Printf.eprintf "distribution incomplete: chunks are missing\n"
  else Printf.eprintf "distribution incomplete: %d cop%s failed\n" nfailed (if nfailed = 1 then "y" else "ies");
  1

let saved (src : Sourcing.t) =
  match Lwt_main.run (Sourcing.save src) with
  | Ok () -> true
  | Error msg -> Printf.eprintf "%s\n" msg; false

let gigabytes chunks = float_of_int (chunks * Conversion.n2i Distribution.chunk_size) /. 1e9

(* the plan and its price: uploads and a month of storage, or downloads *)
let report_dry_run (src : Sourcing.t) plan =
  print_plan plan;
  let transfer, storage = List.fold_left (fun (transfer, storage) (s, ks) ->
      let n = List.length ks in
      let c = Option.value (List.assoc_opt (Distribution.sink_name s) src.costs) ~default:Sinkconfig.no_cost in
      match src.direction with
      | Distribution.PUT ->
        (transfer +. float_of_int (2 * n) *. c.put_per_1000 /. 1000., storage +. gigabytes n *. c.storage_gb_month)
      | Distribution.GET ->
        (transfer +. float_of_int n *. c.get_per_1000 /. 1000. +. gigabytes n *. c.egress_gb, storage))
      (0., 0.) plan in
  if src.direction = Distribution.PUT then begin
    Printf.printf "upload cost: %.6f %s\n" transfer src.currency;
    Printf.printf "monthly storage cost: %.6f %s\n" storage src.currency
  end else
    Printf.printf "download cost: %.6f %s\n" transfer src.currency;
  Printf.printf "dry run: nothing was transferred\n";
  0

let put (src : Sourcing.t) conf keys plan =
  if !arg_dryrun then report_dry_run src plan else
  let () = print_plan plan in
  (* with a record, a local chunk that differs from it gets no tags *)
  let sha3 = match (if !arg_dbpath = "" then Ok None else Lwt_main.run (Sourcing.find_record conf !arg_aid)) with
    | Ok (Some chunks) -> Sourcing.expected chunks
    | Ok None | Error _ -> fun _ -> "" in       (* record_copies reports a damaged record *)
  let results, measurements = Distribution.run (Distribution.chunk_tag_key !arg_aid) sha3 plan in
  print_results results;
  Sourcing.note src measurements;
  let kept = saved src in
  let copied = List.filter_map (fun (f : _ Distribution.final) ->
      if Distribution.is_ok f.f_result then Some (Distribution.sink_name f.f_sink, f.f_key) else None) results in
  let recorded = !arg_dbpath = "" || Lwt_main.run
      (Sourcing.record_copies ~challenges:(src.responders <> []) conf !arg_aid keys copied) in
  (* every planned copy is wanted *)
  if not (Distribution.distribution_ok results) then incomplete results
  else if recorded && kept then 0 else 1

(* what GET would fetch from where: nothing is read from the sinks *)
let planned_get (src : Sourcing.t) conf expected held =
  let wanted = List.filter (fun (k, _) ->
      Distribution.local_chunk (Filename.concat conf.path_chunks k) (expected k) <> Distribution.LocalReady) held in
  let assigned = Distribution.assign (Conversion.i2n src.time_value) false (fun _ -> Conversion.i2n 0)
      (Sourcing.sources src) wanted in
  List.iter (fun ((k, _), source) -> if source = None then Printf.eprintf "%s: no configured sink holds this chunk\n" k) assigned;
  List.map (fun s ->
      (s, List.filter_map (fun ((k, _), source) -> if source = Some (Distribution.sink_name s) then Some k else None) assigned))
    src.sinks

let get (src : Sourcing.t) conf expected held recorded =
  if !arg_dryrun then report_dry_run src (planned_get src conf expected held) else
  let r = Sourcing.fetch src ~expected ~tagkey:(Distribution.chunk_tag_key !arg_aid) held in
  print_plan (List.map (fun s ->
      (s, List.filter_map (fun (f : _ Distribution.final) ->
           if Distribution.is_ok f.f_result && Distribution.sink_name f.f_sink = Distribution.sink_name s
           then Some f.f_key else None) r.results))
      src.sinks);
  print_results r.results;
  let kept = saved src in
  (* every chunk from one sink *)
  if r.missing <> [] then incomplete r.results
  else if recorded && kept then 0 else 1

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
  (* the measurements are encrypted with the keys of the database's keyring *)
  if not with_db && !arg_metricspath <> "" then
    Cli.usage_error argspec usage_msg "-m needs -D: the transfer measurements are encrypted with the keys of its meta data";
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
  if with_db then Lwt_main.run (Keysetup.unlock ~signer:!arg_signer ~db:!arg_dbpath ~my_id:!arg_myid);
  let n =
    if not with_db then !arg_nchunks
    else match Lwt_main.run (nchunks_in_db conf !arg_aid) with
      | None -> failure 2 (Printf.sprintf "no key for assembly '%s' in '%s' (check -a and -i)" (Assembly.short_aid !arg_aid) !arg_dbpath)
      | Some n when !arg_nchunks <> 0 && !arg_nchunks <> n ->
        failure 2 (Printf.sprintf "assembly '%s' has %d chunks, not %d (-n)" (Assembly.short_aid !arg_aid) n !arg_nchunks)
      | Some n -> n in
  let nchunks = Nchunks.from_int n in
  let src = match Lwt_main.run (Sourcing.load ~insecure:!arg_insecure conf ~configpath:!arg_configpath
                                  (* a dry run creates no repository *)
                                  ~metrics:(if !arg_dryrun && not (Cli.db_exists !arg_metricspath) then "" else !arg_metricspath)
                                  direction) with
    | Ok src -> src
    | Error msg -> failure 2 msg in
  let sinks = src.sinks in
  let keys = Distribution.enumerate_chunk_keys conf !arg_aid nchunks in
  (* the plan of the weights: one per sink *)
  let by_weight () =
    let ws = List.rev_map Conversion.i2n !arg_weights in
    (* a sum above nchunks stores chunks on more than one sink *)
    match Distribution.plan sinks ws keys with
    | Some p -> p
    | None ->
      Cli.usage_error argspec usage_msg
        (Printf.sprintf "need one weight per sink (%d weights for %d sinks) summing up to at least the %d chunks (sum %d)"
           (List.length ws) (List.length sinks) n (List.fold_left (+) 0 !arg_weights)) in
  let record () =
    if not with_db then None else
      match Lwt_main.run (Sourcing.find_record conf !arg_aid) with
      | Ok r -> r
      | Error msg -> failure 1 msg in
  match direction with
  | Distribution.PUT ->
    let plan = by_weight () in
    List.iter (fun (s, ks) ->
        let name = Distribution.sink_name s in
        if ks <> [] && not (List.assoc name src.settings).may_put then
          Cli.usage_error argspec usage_msg (Printf.sprintf "sink '%s' has no role \"put\": give it the weight 0" name))
      plan;
    put src conf keys plan
  | Distribution.GET ->
    if from_record then
      match record () with
      | Some chunks ->
        get src conf (Sourcing.expected chunks) (List.map (fun k -> (k, Relchunks.sinks_of k chunks)) keys) true
      | None when !arg_dryrun ->
        failure 1 (Printf.sprintf "no distribution of assembly '%s' is recorded: a dry run does not ask the sinks" (Assembly.short_aid !arg_aid))
      | None ->
        match Lwt_main.run (Sourcing.discover src !arg_aid keys) with
        | Error msg -> failure 1 msg
        | Ok (held, recorded) ->
          let chunks = Option.value (record ()) ~default:[] in
          get src conf (Sourcing.expected chunks) held recorded
    else
      (* the weights only say which sinks hold what *)
      let plan = by_weight () in
      let held = List.map (fun k ->
          (k, List.filter_map (fun (s, ks) -> if List.mem k ks then Some (Distribution.sink_name s) else None) plan)) keys in
      get src conf (Sourcing.expected (Option.value (record ()) ~default:[])) held true

let () = exit (main ())
