(* checks that the sinks still hold what the record of the distribution (relation
   relchunks) says: it selects what to check (Coq code, theories/Distribution.v),
   starts one lxr_probe per sink, keeps the results in a repository of their own
   (relation relmetrics) and reports. With --repair, lost and damaged copies are
   written again from a healthy one. On a sink with a "respond" command, data is
   checked by a challenge to lxr_respond next to it instead of a download *)

open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

(* example:
   lxr_audit -d db -m metrics -c sinks.json -i $MYID --sample 0.1 --full 0.01
*)

let arg_verbose = ref false
let arg_dbpath = ref ""
let arg_signer = ref ""
let arg_metricspath = ref ""
let arg_configpath = ref ""
let arg_myid = ref Cli.default_myid
let arg_aid = ref ""
let arg_sample = ref 0.1
let arg_full = ref 0.01
let arg_insecure = ref false
let arg_repair = ref false
let arg_discard = ref false

let argspec =
  [
    Keysetup.signer_spec arg_signer;
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-d", Arg.Set_string arg_dbpath, "sets path of the meta data database");
    ("-m", Arg.Set_string arg_metricspath, "sets path of the repository for the results (created if missing)");
    ("-c", Arg.Set_string arg_configpath, "sets path for sink configuration file");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("-a", Arg.Set_string arg_aid, "checks only this assembly; - reads the id from stdin");
    ("--sample", Arg.Set_float arg_sample, "sets the fraction of the copies of which one 16 KiB segment is checked (default 0.1)");
    ("--full", Arg.Set_float arg_full, "sets the fraction of the copies that are checked in full (default 0.01)");
    ("--repair", Arg.Set arg_repair, "writes lost and damaged copies again, from a healthy copy that has the recorded hash; a damaged object is removed first");
    ("--discard-challenges", Arg.Set arg_discard, "drops the unused challenges; needed after an old copy of the database was restored");
    ("--insecure", Arg.Set arg_insecure, "allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
  ]

let usage_msg = "lxr_audit -d dbpath -m metricspath -c sinks.json [-i myid] [-a aid] [--sample P] [--full P] [--repair] [--discard-challenges] [-v] [--insecure]"

let anon_args_fun a = raise (Arg.Bad (Printf.sprintf "unexpected argument: '%s'" a))

let failure code msg = Printf.eprintf "%s\n" msg; exit code

(* a recorded copy of a chunk *)
type copy = {
  aid : string;
  chunk : Relchunks.chunk;
  sink : string;
  previous : Relmetrics.check option
}

(* the records of the assemblies, with the results of the last checks;
   false if a record could not be read *)
let read_records conf mconf =
  let%lwt db = Relchunks.new_map conf in
  let%lwt metrics = Relmetrics.new_map mconf in
  let%lwt aids = if !arg_aid <> "" then Lwt.return [!arg_aid] else Relchunks.aids db in
  let%lwt records = Lwt_list.map_s (fun aid ->
      match%lwt Relchunks.find aid db with
      | Error msg -> Printf.eprintf "%s\n" msg; Lwt.return (Error ())
      | Ok None -> Printf.eprintf "no distribution of assembly '%s' is recorded\n" (Assembly.short_aid aid); Lwt.return (Error ())
      | Ok (Some chunks) ->
        let%lwt checks = match%lwt Relmetrics.find aid metrics with
          | Ok checks -> Lwt.return checks
          | Error msg -> Printf.eprintf "%s: they are replaced\n" msg; Lwt.return [] in
        Lwt.return (Ok (aid, chunks, checks)))
      aids in
  let%lwt () = Relmetrics.close_map metrics in
  let%lwt () = Relchunks.close_map db in
  Lwt.return (List.filter_map Result.to_option records, List.for_all Result.is_ok records)

let save_checks mconf records =
  let%lwt metrics = Relmetrics.new_map mconf in
  let%lwt r = Relmetrics.add_all records metrics in
  let%lwt () = Relmetrics.close_map metrics in
  Lwt.return (Result.map ignore r)

let copies_of (aid, chunks, checks) =
  List.concat_map (fun (chunk : Relchunks.chunk) ->
      List.map (fun (c : Relchunks.copy) ->
          let previous = List.find_opt (fun (m : Relmetrics.check) -> m.key = chunk.key && m.sink = c.sink) checks in
          { aid; chunk; sink = c.sink; previous })
        chunk.copies)
    chunks

(* "2026-12-05T17:00:00Z" as the number 20261205170000; "" as 0 *)
let stamp s =
  String.fold_left (fun n c -> match c with '0'..'9' -> n * 10 + Char.code c - Char.code '0' | _ -> n) 0 s
  |> Conversion.i2n

let candidate i (c : copy) =
  let before f = match c.previous with Some m -> f m | None -> "" in
  { Distribution.c_id = Conversion.i2n i;
    c_hashed = true;      (* data can be checked: against the record, else against the tags on the sink *)
    c_damaged = Probeio.result_of_name (before (fun m -> m.result)) = Some Distribution.Damaged;
    c_sampled = stamp (before (fun m -> m.sampled));
    c_full = stamp (before (fun m -> m.full_checked));
    c_lot = Conversion.i2n (Random.bits ()) }

let has_hashes (c : copy) =
  c.chunk.sha3 <> "" && List.length c.chunk.segments = Conversion.n2i Distribution.segments

(* the tag key of a request that reads data of a copy without recorded hashes *)
let tagkey_of (c : copy) mode =
  if has_hashes c || mode = Distribution.ProbeExists then ""
  else Distribution.chunk_tag_key c.aid c.chunk.key

let mode_of (c : copy) cand = function
  | Distribution.ByExists -> Distribution.ProbeExists
  | Distribution.ByFull -> Distribution.ProbeFull (if has_hashes c then c.chunk.sha3 else "")
  | Distribution.ByRange ->
    let i = Distribution.segment_of cand in
    Distribution.ProbeRange (i, if has_hashes c then List.nth c.chunk.segments (Conversion.n2i i) else "")

(* the lxr_probe next to this program, else the one on the PATH *)
let probe_program () =
  let name = if Filename.check_suffix Sys.executable_name ".exe" then "lxr_probe.exe" else "lxr_probe" in
  let beside = Filename.concat (Filename.dirname Sys.executable_name) name in
  if Sys.file_exists beside then beside else name

(* the signals of exiting children interrupt the wait for another one *)
let rec wait_for pid =
  try snd (Unix.waitpid [] pid)
  with Unix.Unix_error (Unix.EINTR, _, _) -> wait_for pid

(* starts a program with the lines on its stdin; files instead of pipes, so that
   neither side can block the other. The result waits for it and reads its lines.
   shortcut: no timeout of its own, a "respond" command that hangs holds the audit;
   ssh has ConnectTimeout and ServerAliveInterval *)
let start argv lines =
  let input = Filename.temp_file "lxr_audit" ".req" and output = Filename.temp_file "lxr_audit" ".res" in
  let cleanup () = List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) [input; output] in
  Out_channel.with_open_text input (fun oc ->
      List.iter (fun l -> output_string oc (l ^ "\n")) lines);
  let fdin = Unix.openfile input [Unix.O_RDONLY; Unix.O_CLOEXEC] 0
  and fdout = Unix.openfile output [Unix.O_WRONLY; Unix.O_CLOEXEC] 0 in
  let pid =
    try Ok (Unix.create_process (List.hd argv) (Array.of_list argv) fdin fdout Unix.stderr)
    with Unix.Unix_error (e, _, _) -> Error (Unix.error_message e) in
  Unix.close fdin; Unix.close fdout;
  fun what ->
    Fun.protect ~finally:cleanup (fun () ->
        let failed msg = Printf.eprintf "%s failed: %s\n" what msg in
        match pid with
        | Error msg -> failed msg; []
        | Ok pid ->
          begin match wait_for pid with
            | Unix.WEXITED (0 | 1) -> ()
            | Unix.WEXITED n -> failed (Printf.sprintf "exit code %d" n)
            | Unix.WSIGNALED n | Unix.WSTOPPED n -> failed (Printf.sprintf "signal %d" n)
          end;
          In_channel.with_open_text output In_channel.input_lines)

(* one program per sink that has something to do, all at the same time; the result
   waits for them and gives the answers by (sink, key) *)
let per_sink program argv_of jobs parse =
  let running = List.filter_map (fun (sink, argv) ->
      match List.filter_map (fun (s, line) -> if s = sink then Some line else None) jobs with
      | [] -> None
      | lines -> Some (sink, start argv lines))
      argv_of in
  fun () ->
    let answers = Hashtbl.create (List.length jobs) in
    List.iter (fun (sink, wait) ->
        List.iter (fun line ->
            match parse line with
            | Some (s, key, answer) when Option.value s ~default:sink = sink -> Hashtbl.replace answers (sink, key) answer
            | _ -> ())
          (wait (Printf.sprintf "%s for sink '%s'" program sink)))
      running;
    answers

let probe_all sinks requests =
  let argv = [ probe_program (); "-c"; !arg_configpath ] @ (if !arg_insecure then ["--insecure"] else []) in
  per_sink "lxr_probe" (List.map (fun s -> (s, argv)) sinks)
    (List.map (fun (r : Probeio.request) -> (r.sink, Probeio.request_to_line r)) requests)
    (fun line -> Option.map (fun (r : Probeio.response) -> (Some r.rsink, r.rkey, r)) (Probeio.response_of_line line))

(* challenges: pairs of (copy, challenge) *)
let challenge_all responders challenges =
  per_sink "the respond command" responders
    (List.map (fun ((c : copy), (ch : Relchunks.challenge)) ->
         let k = Distribution.chunk_challenge_key c.aid c.chunk.key (string_of_int ch.number) in
         (c.sink, Probeio.challenge_to_line ~key:c.chunk.key ~k)) challenges)
    (fun line -> Option.map (fun (key, answer) -> (None, key, answer)) (Probeio.answer_of_line line))

(* takes a challenge out of the record for every copy of [wanted] (index, copy) that
   has one left, and stores the records before any of them is sent; false if a record
   could not be stored: its challenges are not used *)
let take_challenges conf aids wanted =
  let%lwt db = Relchunks.new_map conf in
  let%lwt taken = Lwt_list.map_s (fun aid ->
      match%lwt Relchunks.find aid db with
      | Error _ | Ok None -> Lwt.return (Ok [])        (* reported by read_records *)
      | Ok (Some old) ->
        let start = if !arg_discard then Relchunks.drop_challenges old else old in
        let chunks, taken = List.fold_left (fun (chunks, taken) (i, (c : copy)) ->
            match if c.aid = aid then Relchunks.take_challenge c.chunk.key chunks else None with
            | None -> (chunks, taken)
            | Some (ch, chunks) -> (chunks, (i, ch) :: taken))
            (start, []) wanted in
        if chunks = old then Lwt.return (Ok taken) else
          match%lwt Relchunks.add aid chunks db with
          | Ok _ -> Lwt.return (Ok taken)
          | Error msg -> Printf.eprintf "%s\n" msg; Lwt.return (Error ()))
      aids in
  let%lwt () = Relchunks.close_map db in
  Lwt.return (List.concat_map (Result.value ~default:[]) taken, List.for_all Result.is_ok taken)

(* a copy with what was asked and answered *)
type checked = {
  copy : copy;
  mode : Distribution.probe_mode option;  (* None: the sink is not configured *)
  challenged : bool;                      (* asked lxr_respond, not the sink *)
  response : Probeio.response option;
  result : Distribution.probe_result
}

(* data of the copy should have been read, but the sink holds no tags for it *)
let untagged (c : checked) =
  match c.mode, c.response with
  | Some mode, Some r -> tagkey_of c.copy mode <> "" && Distribution.is_healthy c.result && r.bytes = 0
  | _ -> false

(* what to keep of a check; the times of earlier ones stay *)
let to_check now (c : checked) =
  match c.mode with
  | None -> c.copy.previous
  | Some mode ->
    let before f = match c.copy.previous with Some m -> f m | None -> "" in
    (* a damaged copy stays so when its tags are gone *)
    let seen = if untagged c then Distribution.NoAnswer Distribution.no_result else c.result in
    let remembered = match Probeio.result_of_name (before (fun m -> m.result)) with
      | Some old when old = Distribution.Damaged -> Distribution.remember old seen
      | _ -> c.result in
    let full = match mode with Distribution.ProbeFull _ -> true | _ -> false in
    let read = if untagged c then Distribution.ProbeExists else mode in
    (* [sampled] and [full_checked] also move on without tags, so that such copies do
       not stay first in line *)
    Some { Relmetrics.key = c.copy.chunk.key; sink = c.copy.sink;
           result = Probeio.result_name remembered;
           mode = if c.challenged then "challenge" else Probeio.mode_name read; checked = now;
           sampled = if mode = Distribution.ProbeExists then before (fun m -> m.sampled) else now;
           full_checked = if full then now else before (fun m -> m.full_checked);
           verified_full = if full && Distribution.is_healthy c.result && not (untagged c) then now else before (fun m -> m.verified_full) }

let median = function
  | [] -> 0
  | l -> List.nth (List.sort compare l) (List.length l / 2)

let report_sink checked sink =
  match List.filter (fun c -> c.copy.sink = sink) checked with
  | [] -> ()
  | cs ->
    let count name = List.length (List.filter (fun c -> Probeio.result_name c.result = name) cs) in
    let latencies = List.filter_map (fun c -> Option.map (fun (r : Probeio.response) -> r.lat_us) c.response) cs in
    Printf.printf "sink %s: %d copies: %d ok, %d missing, %d wrong-size, %d corrupt, %d unreachable; median latency %d us\n"
      sink (List.length cs) (count "ok") (count "missing") (count "wrong-size") (count "corrupt") (count "unreachable")
      (median latencies)

(* fetches the chunks of the copies to repair into a temporary directory, each from
   a healthy copy and verified, and writes them to their sinks again. Returns the
   copies with their state afterwards; false if measurements could not be kept *)
let repair conf checked =
  let wanted = List.filter (fun c -> c.mode <> None && Distribution.needs_repair c.result) checked in
  if wanted = [] then (checked, true) else
  let dir = Filename.temp_dir "lxr_repair" "" in
  Fun.protect ~finally:(fun () -> ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]))) (fun () ->
      let src = match Lwt_main.run (Sourcing.load ~insecure:!arg_insecure { conf with path_chunks = dir }
                                      ~configpath:!arg_configpath ~metrics:!arg_metricspath Distribution.GET) with
        | Ok src -> src
        | Error msg -> failure 2 msg in
      let describe c = Printf.sprintf "%s %s %s: %s" (Assembly.short_aid c.copy.aid) c.copy.sink c.copy.chunk.key
          (Probeio.result_name c.result) in
      let may_put c = (List.assoc c.copy.sink src.settings).may_put in
      let possible, impossible = List.partition (fun c -> c.copy.chunk.sha3 <> "" && may_put c) wanted in
      List.iter (fun c ->
          Printf.printf "%s, not repaired: %s\n" (describe c)
            (if c.copy.chunk.sha3 = "" then "no hash is recorded" else "the sink has no role \"put\"")) impossible;
      let hashes = Hashtbl.create 64 in
      List.iter (fun c -> Hashtbl.replace hashes c.copy.chunk.key c.copy.chunk.sha3) possible;
      let expected key = Option.value (Hashtbl.find_opt hashes key) ~default:"" in
      let healthy key = List.filter_map (fun c ->
          if c.copy.chunk.key = key && Distribution.is_healthy c.result then Some c.copy.sink else None) checked in
      let held = List.sort_uniq compare (List.map (fun c -> c.copy.chunk.key) possible)
                 |> List.map (fun key -> (key, healthy key)) in
      (* only chunks with a recorded hash are fetched: the tags are not needed for them *)
      let fetched = Sourcing.fetch src ~expected ~tagkey:(fun _ -> "") held in
      let here c = not (List.mem c.copy.chunk.key fetched.missing) in
      let plan = List.map (fun sink ->
          (sink, List.filter_map (fun c ->
               if c.copy.sink = Distribution.sink_name sink && here c then Some c.copy.chunk.key else None) possible))
          src.sinks in
      let tagkeys = Hashtbl.create 64 in
      List.iter (fun c -> Hashtbl.replace tagkeys c.copy.chunk.key (Distribution.chunk_tag_key c.copy.aid c.copy.chunk.key)) possible;
      let tagkey key = Option.value (Hashtbl.find_opt tagkeys key) ~default:"" in
      let results, _ = Distribution.repair expected tagkey plan in
      let repaired c = List.exists (fun (f : _ Distribution.final) ->
          Distribution.sink_name f.f_sink = c.copy.sink && f.f_key = c.copy.chunk.key
          && Distribution.is_ok f.f_result) results in
      let after = List.map (fun c ->
          if not (List.memq c possible) then c
          else if repaired c then begin
            Printf.printf "%s, repaired\n" (describe c);
            { c with mode = Some (Distribution.ProbeFull c.copy.chunk.sha3); challenged = false;
                     result = Distribution.Healthy }
          end else begin
            Printf.printf "%s, not repaired: %s\n" (describe c)
              (if here c then "writing it again failed" else "no healthy copy could be fetched");
            c
          end) checked in
      match Lwt_main.run (Sourcing.save src) with
      | Ok () -> (after, true)
      | Error msg -> Printf.eprintf "%s\n" msg; (after, false))

(* true if every chunk of the assembly has a healthy copy *)
let report_assembly checked (aid, (chunks : Relchunks.chunk list), _) =
  let mine = List.filter (fun c -> c.copy.aid = aid) checked in
  let results = List.map (fun (chunk : Relchunks.chunk) ->
      (chunk.key, List.filter_map (fun c -> if c.copy.chunk.key = chunk.key then Some c.result else None) mine))
      chunks in
  let at_risk = Distribution.at_risk results in
  Printf.printf "assembly %s: %d chunks, %d of %d copies healthy" (Assembly.short_aid aid) (List.length chunks)
    (List.length (List.filter (fun c -> Distribution.is_healthy c.result) mine)) (List.length mine);
  if at_risk = [] then print_newline ()
  else Printf.printf ", AT RISK: %d chunk%s without a healthy copy\n" (List.length at_risk)
      (if List.length at_risk = 1 then "" else "s");
  if !arg_verbose then List.iter (Printf.printf "  no healthy copy: %s\n") at_risk;
  at_risk = []

(* storage of all recorded copies per month, and the requests and downloads of this run *)
let report_costs costs currency checked =
  let gb bytes = float_of_int bytes /. 1e9 in
  let storage, audit = List.fold_left (fun (storage, audit) c ->
      match List.assoc_opt c.copy.sink costs with
      | None -> (storage, audit)
      | Some (p : Sinkconfig.cost) ->
        let spent = match c.response with
          | None -> 0.
          | Some r ->
            (* size, data, and for the tags another size and download *)
            let tags = match c.mode with Some m when tagkey_of c.copy m <> "" && r.bytes > 0 -> 2 | _ -> 0 in
            let requests = (if r.bytes > 0 then 2 else 1) + tags in
            float_of_int requests *. p.get_per_1000 /. 1000. +. gb r.bytes *. p.egress_gb in
        (storage +. gb (Conversion.n2i Distribution.chunk_size) *. p.storage_gb_month, audit +. spent))
      (0., 0.) checked in
  if costs <> [] then begin
    Printf.printf "monthly storage cost: %.6f %s\n" storage currency;
    Printf.printf "cost of this audit: %.6f %s\n" audit currency
  end

let main () = Arg.parse argspec anon_args_fun usage_msg;
  Cli.require argspec usage_msg [("-d", !arg_dbpath); ("-m", !arg_metricspath); ("-c", !arg_configpath)];
  let ppm name p =
    if not (p >= 0. && p <= 1.) then Cli.usage_error argspec usage_msg (name ^ " must be between 0 and 1");
    (* a fraction above 0 must not round to 0 *)
    Conversion.i2n (int_of_float (Float.ceil (p *. 1e6))) in
  let full_ppm = ppm "--full" !arg_full and sample_ppm = ppm "--sample" !arg_sample in
  (* the database paths are built from characters 5 and 6 of the identifier *)
  arg_aid := Cli.read_aid argspec usage_msg !arg_aid;
  if !arg_aid <> "" && String.length !arg_aid < 6 then Cli.usage_error argspec usage_msg "-a: not an assembly id";
  Cli.warn_default_myid !arg_myid;
  Cli.require_db !arg_dbpath;
  let conf : configuration = {
                  config_nchunks = Nchunks.from_int Cli.min_nchunks;
                  path_chunks = "";
                  path_db     = !arg_dbpath;
                  my_id       = !arg_myid;
                  trace       = if !arg_verbose then Tracer.stdoutTracerDebug else Tracer.stdoutTracerWarning } in
  Lwt_main.run (Keysetup.unlock ~signer:!arg_signer ~db:!arg_dbpath ~my_id:!arg_myid);
  let mconf = { conf with path_db = !arg_metricspath } in
  let jconf, sinks = match Sinkconfig.load ~insecure:!arg_insecure conf !arg_configpath with
    | Ok r -> r
    | Error msg -> failure 2 msg in
  let costs = match Sinkconfig.costs jconf with
    | Ok c -> c
    | Error msg -> failure 2 msg in
  let responders = match Sinkconfig.responders jconf with
    | Ok r -> r
    | Error msg -> failure 2 msg in
  let names = List.map Distribution.sink_name sinks in
  let records, readable = Lwt_main.run (read_records conf mconf) in
  if records = [] then
    failure 1 (Printf.sprintf "nothing to check: no distribution is recorded for '%s' in '%s' (check -i and -a)" !arg_myid !arg_dbpath);
  let copies = Array.of_list (List.concat_map copies_of records) in
  let configured c = List.mem c.sink names in
  Array.to_list copies |> List.filter_map (fun c -> if configured c then None else Some c.sink)
  |> List.sort_uniq compare |> List.iter (Printf.eprintf "sink '%s' holds copies but is not configured\n");
  Random.self_init ();
  let candidates = List.filter_map Fun.id
      (List.mapi (fun i c -> if configured c then Some (candidate i c) else None) (Array.to_list copies)) in
  let modes = Hashtbl.create (Array.length copies) in
  List.iter (fun ((cand : Distribution.candidate), depth) ->
      let i = Conversion.n2i cand.c_id in
      Hashtbl.replace modes i (mode_of copies.(i) cand depth))
    (Distribution.select full_ppm sample_ppm candidates);
  (* where data is to be read next to a responder, a challenge does it *)
  let wanted = Hashtbl.fold (fun i mode acc ->
      let c = copies.(i) in
      if mode <> Distribution.ProbeExists && has_hashes c && List.mem_assoc c.sink responders
      then (i, c) :: acc else acc) modes [] in
  let taken, stored =
    if wanted = [] && not !arg_discard then ([], true)
    else Lwt_main.run (take_challenges conf (List.map (fun (aid, _, _) -> aid) records) wanted) in
  let asked = Hashtbl.create 64 in
  List.iter (fun (i, ch) ->
      Hashtbl.replace asked i ch;
      Hashtbl.replace modes i (Distribution.ProbeFull copies.(i).chunk.sha3)) taken;
  let requests = Hashtbl.fold (fun i mode acc ->
      if Hashtbl.mem asked i then acc else
        { Probeio.sink = copies.(i).sink; key = copies.(i).chunk.key; mode;
          tagkey = tagkey_of copies.(i) mode } :: acc) modes [] in
  let probing = probe_all names requests
  and challenging = challenge_all responders (List.map (fun (i, ch) -> (copies.(i), ch)) taken) in
  let answers = probing () and replies = challenging () in
  let checked = List.mapi (fun i copy ->
      let mode = Hashtbl.find_opt modes i in
      let at = (copy.sink, copy.chunk.key) in
      (* a request without a result line counts as unreachable *)
      let silent = Distribution.NoAnswer Distribution.no_result in
      match Hashtbl.find_opt asked i with
      | Some (ch : Relchunks.challenge) ->
        let result = match Hashtbl.find_opt replies at with
          | Some (size, mac) -> Distribution.challenge_verdict size mac ch.expected
          | None -> silent in
        { copy; mode; challenged = true; response = None; result }
      | None ->
        let response = Hashtbl.find_opt answers at in
        let result = match response with Some r -> r.result | None -> silent in
        { copy; mode; challenged = false; response; result })
      (Array.to_list copies) in
  let checked, measured = if !arg_repair then repair conf checked else (checked, true) in
  let now = Relchunks.utc_now () in
  let saved = match Lwt_main.run (save_checks mconf (List.map (fun (aid, _, _) ->
      (aid, List.filter_map (fun c -> if c.copy.aid = aid then to_check now c else None) checked)) records)) with
    | Ok () -> true
    | Error msg -> Printf.eprintf "%s\n" msg; false in
  List.iter (fun c ->
      if not (Distribution.is_healthy c.result) then
        Printf.printf "%s %s %s: %s\n" (Assembly.short_aid c.copy.aid) c.copy.sink c.copy.chunk.key (Probeio.result_name c.result))
    checked;
  let bare = List.length (List.filter untagged checked) in
  if bare > 0 then
    Printf.printf "%d cop%s without a recorded hash and without tags: only the size was checked\n"
      bare (if bare = 1 then "y" else "ies");
  let plural n = if n = 1 then "y" else "ies" in
  let n = List.length taken in
  if n > 0 then Printf.printf "%d cop%s checked by challenge, without a download\n" n (plural n);
  let n = List.length wanted - n in
  if n > 0 then
    Printf.printf "%d cop%s without a challenge left, read from the sink: lxr_distribute -d PUT -D adds new ones\n"
      n (plural n);
  List.iter (report_sink checked) (List.sort_uniq compare (List.map (fun c -> c.copy.sink) checked));
  let safe = List.map (report_assembly checked) records |> List.for_all Fun.id in
  report_costs costs (Sinkconfig.currency jconf) checked;
  if stored && measured && saved && readable && safe && List.for_all (fun c -> Distribution.is_healthy c.result) checked then 0 else 1

let () = exit (main ())
