open Elykseer__Lxr
open Elykseer__Lxr.Configuration

type t = {
  conf : Configuration.configuration;
  direction : Distribution.direction;
  sinks : Distribution.sink_type list;
  settings : (string * Sinkconfig.sourcing) list;
  costs : (string * Sinkconfig.cost) list;
  currency : string;
  time_value : int;
  responders : (string * string list) list;
  metrics : string;
  table : (string, Relmetrics.transfer) Hashtbl.t;
  mutable changed : string list
}

let now () = int_of_float (Unix.time ())

(* speed depends on the machine that measures *)
let host () = Unix.gethostname ()

let with_metrics t f =
  let%lwt db = Relmetrics.new_map { t.conf with path_db = t.metrics } in
  Lwt.finalize (fun () -> f db) (fun () -> Relmetrics.close_map db)

let read_measurements t =
  if t.metrics = "" then Lwt.return () else
    with_metrics t (fun db ->
        Lwt_list.iter_s (fun sink ->
            let name = Distribution.sink_name sink in
            match%lwt Relmetrics.find_transfer ~host:(host ()) name db with
            | Ok e -> Hashtbl.replace t.table name e; Lwt.return ()
            | Error msg -> Printf.eprintf "%s: they are replaced\n" msg; Lwt.return ())
          t.sinks)

let load ~insecure conf ~configpath ~metrics direction =
  match Sinkconfig.load ~insecure conf configpath with
  | Error msg -> Lwt.return (Error msg)
  | Ok (j, sinks) ->
    match Sinkconfig.sourcing j sinks, Sinkconfig.costs j, Sinkconfig.time_value j, Sinkconfig.responders j with
    | Error msg, _, _, _ | _, Error msg, _, _ | _, _, Error msg, _ | _, _, _, Error msg -> Lwt.return (Error msg)
    | Ok settings, Ok costs, Ok time_value, Ok responders ->
      let t = { conf; direction; sinks; settings; costs; currency = Sinkconfig.currency j;
                time_value; responders; metrics; table = Hashtbl.create 8; changed = [] } in
      let%lwt () = read_measurements t in
      Lwt.return (Ok t)

let transfer t name = Option.value (Hashtbl.find_opt t.table name) ~default:Relmetrics.no_transfer

(* what is known about a sink in this direction: the statistics, aged, and their age *)
let known t name =
  let e = transfer t name in
  match (match t.direction with Distribution.GET -> e.get | Distribution.PUT -> e.put) with
  | None -> Distribution.no_stats, 0
  | Some m ->
    let age = max 0 (now () - m.updated_s) in
    Distribution.aged (Conversion.i2n age) m.stats, age

let millionths price = Conversion.i2n (Float.to_int (Float.round (price *. 1e6)))

let sources t =
  List.filter_map (fun (name, (s : Sinkconfig.sourcing)) ->
      if not s.may_get then None else
        let stats, age = known t name in
        let c = Option.value (List.assoc_opt name t.costs) ~default:Sinkconfig.no_cost in
        Some { Distribution.src_name = name;
               src_prior_lat_us = Conversion.i2n s.prior_lat_us;
               src_prior_bw = Conversion.i2n s.prior_bw;
               src_egress = millionths c.egress_gb;
               src_get = millionths c.get_per_1000;
               src_stats = stats;
               src_age_s = Conversion.i2n age })
    t.settings

let note t (ms : Distribution.measurement list) =
  List.iter (fun (m : Distribution.measurement) ->
      if m.m_result <> Distribution.Present then begin
        let stats, _ = known t m.m_sink in
        let measured = Some { Relmetrics.stats = Distribution.observe stats m; updated_s = now () } in
        let e = transfer t m.m_sink in
        Hashtbl.replace t.table m.m_sink
          (match t.direction with Distribution.GET -> { e with get = measured } | Distribution.PUT -> { e with put = measured });
        if not (List.mem m.m_sink t.changed) then t.changed <- m.m_sink :: t.changed
      end)
    ms

let save t =
  if t.metrics = "" || t.changed = [] then Lwt.return (Ok ()) else
    with_metrics t (fun db ->
        let%lwt r = Relmetrics.add_transfers ~host:(host ())
            (List.rev_map (fun name -> (name, transfer t name)) t.changed) db in
        if Result.is_ok r then t.changed <- [];
        Lwt.return (Result.map ignore r))

type found = {
  held : (string * string list) list;
  copied : (string * string) list;
  complete : bool
}

let find_record conf aid =
  let%lwt db = Relchunks.new_map conf in
  let%lwt r = Relchunks.find aid db in
  let%lwt () = Relchunks.close_map db in
  Lwt.return r

(* merges the copies into the record; returns the keys of the chunks that differ from it *)
let save_record ~challenges conf aid fresh =
  let%lwt db = Relchunks.new_map conf in
  let%lwt r = match%lwt Relchunks.find aid db with
    | Error msg -> Lwt.return (Error msg)
    | Ok old ->
      let chunks, conflicts = Relchunks.merge (Option.value old ~default:[]) fresh in
      let chunks = if not challenges then chunks else
          Relchunks.add_challenges ~aid ~chunkpath:conf.Configuration.path_chunks ~now:(now ()) chunks in
      Lwt.map (Result.map (fun _ -> conflicts)) (Relchunks.add aid chunks db) in
  let%lwt () = Relchunks.close_map db in
  Lwt.return r

let record_copies ?(hashes = true) ?(challenges = false) conf aid keys copied =
  if copied = [] then Lwt.return true else
    let fresh = Relchunks.describe ~chunkpath:conf.path_chunks ~stored:(Relchunks.utc_now ()) keys ~copied in
    let fresh = if hashes then fresh else
        List.map (fun (c : Relchunks.chunk) -> { c with sha3 = ""; segments = [] }) fresh in
    match%lwt save_record ~challenges conf aid fresh with
    | Error msg -> Printf.eprintf "%s\n" msg; Lwt.return false
    | Ok conflicts ->
      List.iter (Printf.eprintf "%s: differs from the recorded chunk, its new copies are not recorded\n") conflicts;
      Lwt.return (conflicts = [])

let ask t aid keys =
  let answers = Distribution.ask Distribution.sink_size t.sinks keys in
  let held = Distribution.holders Distribution.sink_name answers in
  let copied = List.concat_map (fun (k, names) -> List.map (fun n -> (n, k)) names) held in
  if copied = [] then
    Error (Printf.sprintf "no distribution of assembly '%s' is recorded in '%s', and no sink answered with one of its chunks"
             (Assembly.short_aid aid) t.conf.path_db)
  else begin
    Printf.eprintf "no record of assembly '%s': found %d copies on the sinks\n%!" (Assembly.short_aid aid) (List.length copied);
    Ok { held; copied; complete = Distribution.all_answered answers }
  end

let discover t aid keys =
  match ask t aid keys with
  | Error msg -> Lwt.return (Error msg)
  | Ok found when found.complete ->
    (* without hashes: a local chunk may be damaged, and must not become the
       recorded one. A PUT with the chunks adds them *)
    let%lwt recorded = record_copies ~hashes:false t.conf aid keys found.copied in
    Lwt.return (Ok (found.held, recorded))
  | Ok found ->
    Printf.eprintf "not recorded: a sink did not answer\n";
    Lwt.return (Ok (found.held, true))

let expected chunks key =
  match List.find_opt (fun (c : Relchunks.chunk) -> c.key = key) chunks with
  | Some c -> c.sha3
  | None -> ""

type fetched = {
  results : (Distribution.sink_type, string) Distribution.final list;
  missing : string list
}

let lots held =
  let random = Random.State.make_self_init () in
  let table = Hashtbl.create (List.length held) in
  List.iter (fun (k, _) -> Hashtbl.replace table k (Conversion.i2n (Random.State.full_int random 1_000_000_000_000))) held;
  Hashtbl.find table

let fetch t ~expected ~tagkey held =
  (* the chunk directory is a source too *)
  let state (k, _) =
    let path = Filename.concat t.conf.path_chunks k in
    match Distribution.local_chunk path (expected k) with
    | Distribution.LocalReady -> `Ready
    | Distribution.LocalAbsent -> `Wanted
    | Distribution.LocalDiffers _ ->
      Printf.eprintf "%s: the local chunk differs from the recorded hash; a verified copy replaces it, and it is kept as *.corrupt\n%!" k; `Wanted
    | Distribution.LocalUnreadable ->
      Printf.eprintf "%s: the local chunk cannot be read\n%!" k; `Stuck in
  let states = List.map (fun e -> (e, state e)) held in
  let having s = List.filter_map (fun (e, s') -> if s = s' then Some e else None) states in
  let todo = having `Wanted and stuck = List.map fst (having `Stuck) in
  if todo = [] then { results = []; missing = stuck } else begin
    let srcs = sources t in
    let usable = List.filter (fun s ->
        List.exists (fun (src : Distribution.source) -> src.src_name = Distribution.sink_name s) srcs) t.sinks in
    List.iter (Printf.eprintf "%s: no configured sink holds this chunk\n%!")
      (Distribution.unheld Distribution.sink_name usable todo);
    (* names the temporary files of this run *)
    let tag = Printf.sprintf "%d-%06x" (Unix.getpid ()) (Random.State.bits (Random.State.make_self_init ()) land 0xffffff) in
    let results, ms =
      Distribution.get_chunks tag (Conversion.i2n t.time_value)
        (t.metrics <> "")          (* only explore if the measurements are kept *)
        (lots todo) expected tagkey usable srcs todo in
    List.iter (fun (f : _ Distribution.final) ->
        if f.f_result = Distribution.Failed Distribution.bad_hash then
          Printf.eprintf "sink '%s' delivered a chunk that differs from the recorded hash or its tag: %s\n%!"
            (Distribution.sink_name f.f_sink) f.f_key)
      results;
    note t ms;
    let missing = List.filter (fun (k, _) -> not (Distribution.restore_ok [k] results)) todo in
    { results; missing = stuck @ List.map fst missing }
  end

(* brings the chunks of one assembly into the chunk directory, given its number of
   chunks and its record. A problem is only reported here: who reads the
   assembly finds out whether its data is there *)
let fetch_assembly ~verbose t aid (nchunks, record) =
  let keys = Distribution.enumerate_chunk_keys t.conf aid nchunks in
  let short = Assembly.short_aid aid in
  let get chunks held =
    let r = fetch t ~expected:(expected chunks) ~tagkey:(Distribution.chunk_tag_key aid) held in
    if r.missing <> [] then
      Printf.eprintf "assembly %s: %d chunks could not be fetched\n%!" short (List.length r.missing)
    else if verbose && r.results <> [] then
      Printf.eprintf "assembly %s: chunks fetched from the sinks\n%!" short in
  let local k =
    Distribution.is_chunk_file (Mlcpp_filesystem.Filesystem.Path.from_string (Filename.concat t.conf.path_chunks k)) in
  match record with
  | Error msg -> Printf.eprintf "%s\n%!" msg
  | Ok (Some chunks) -> get chunks (List.map (fun k -> (k, Relchunks.sinks_of k chunks)) keys)
  (* nothing is recorded: the sinks are only asked if chunks are missing *)
  | Ok None when List.for_all local keys -> ()
  | Ok None ->
    (* reading does not write the database: local chunks that may be damaged
       must not become the recorded ones *)
    match ask t aid keys with
    | Error msg -> Printf.eprintf "%s\n%!" msg
    | Ok found -> get [] found.held

let on_demand ~verbose ~retry t =
  let waiting = Hashtbl.create 16 in
  Elykseer_base.Source_hook.hook := (fun aid ->
      Option.iter (fun a ->
          if not retry then Hashtbl.remove waiting aid;
          fetch_assembly ~verbose t aid a) (Hashtbl.find_opt waiting aid));
  fun aid (ki : Assembly.keyinformation) ->
    let nchunks = Nchunks.from_int (Conversion.p2i ki.localnchunks) in
    let%lwt record = find_record t.conf aid in
    Hashtbl.replace waiting aid (nchunks, record);
    Lwt.return ()
