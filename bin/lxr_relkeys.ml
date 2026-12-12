
open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils


let arg_verbose = ref false
let arg_xml = ref false
let arg_files = ref []
let arg_dbpath = ref ""
let arg_signer = ref ""
let arg_myid = ref Cli.default_myid

let usage_msg = "lxr_relkeys [-v] [-i myid] -d dbpath <file1> [<file2>] ..."

let argspec =
  [
    Keysetup.signer_spec arg_signer;
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-x", Arg.Set arg_xml, "XML output");
    ("-d", Arg.Set_string arg_dbpath, "sets database path");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
  ]

let anon_args_fun fn = arg_files := fn :: !arg_files


let filename2aidlist fn relfiles : string list Lwt.t =
  let%lwt rel = Relfiles.find (Elykseer_crypto.Sha3_256.string (fn ^ !arg_myid)) relfiles in
  match rel with
  | None -> Lwt.return []
  | Some r -> Lwt.return @@ List.map (fun (e : Assembly.blockinformation) -> e.blockaid) r.rfbs

let filenames2aidlist relfiles fns : string list Lwt.t =
  let%lwt l = Lwt_list.map_s (fun fn -> filename2aidlist fn relfiles) fns in
  Lwt.return (List.flatten l |> List.sort_uniq (compare))


let csv_output_keys fns relfiles relkeys =
  let%lwt laid = filenames2aidlist relfiles fns in
  let%lwt lk = Lwt_list.fold_left_s (fun acc aid -> let%lwt k = Relkeys.find_v aid relkeys in Lwt.return ((aid,k) :: acc))
                          [] laid in
  let li = List.fold_left (fun acc (aid,e) -> match e with
                            | None ->
                                let () = if !arg_verbose
                                  then Format.printf "missing key for aid ='%s'\n" (Assembly.short_aid aid) else () in
                                acc
                            | Some e' -> (aid,e') :: acc) [] lk in
  match li with
  | [] -> Lwt.return_unit
  | _ ->
    let%lwt () = Lwt_io.printl "\"nchunks\",\"version\",\"aid\",\"key\",\"iv\"" in
    Lwt_list.iter_s (fun ((aid,(version,ki)) : (string * (string * Assembly.keyinformation))) ->
                          Lwt_io.printlf "%d,\"%s\",\"%s\",\"%s\",\"%s\""
                            (Conversion.p2i ki.localnchunks)
                            version aid ki.pkey ki.ivec ) li

let xml_output_keys fns relfiles relkeys =
  let%lwt laid = filenames2aidlist relfiles fns in
  let%lwt lk = Lwt_list.fold_left_s (fun acc aid -> let%lwt k = Relkeys.find_v aid relkeys in Lwt.return ((aid,k) :: acc))
                          [] laid in
  let li = List.fold_left (fun acc (aid,e) -> match e with
                            | None ->
                                let () = if !arg_verbose
                                  then Format.printf "missing key for aid ='%s'\n" (Assembly.short_aid aid) else () in
                                acc
                            | Some e' -> (aid,e') :: acc) [] lk in
  match li with
  | [] -> Lwt.return_unit
  | _ ->
    let%lwt () = Lwt_io.printl "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" in
    let%lwt () = Lwt_io.printl "<keys>" in
    let%lwt () = Lwt_list.iter_s (fun ((aid,(version,ki)) : (string * (string * Assembly.keyinformation))) ->
                          Lwt_io.printlf "<key nchunks=\"%d\" version=\"%s\" aid=\"%s\"><secret>%s</secret><iv>%s</iv></key>"
                            (Conversion.p2i ki.localnchunks)
                            version aid ki.pkey ki.ivec ) li in
    Lwt_io.printl "</keys>"

(* main *)
let main () = Arg.parse argspec anon_args_fun usage_msg;
  if !arg_files <> []
    then
      let () = Cli.require argspec usage_msg [("-d", !arg_dbpath)] in
      let () = Cli.require_db !arg_dbpath in
      let nchunks = Nchunks.from_int 16 in (* not needed *)
      let myid = !arg_myid in
      let conf : configuration = {
                      config_nchunks = nchunks;
                      path_chunks = "lxr";
                      path_db     = !arg_dbpath;
                      my_id       = myid;
                      trace       = if !arg_verbose then Tracer.stdoutTracerDebug else Tracer.stdoutTracerWarning } in
      let%lwt () = Keysetup.unlock ~signer:!arg_signer ~db:!arg_dbpath ~my_id:myid in
      let%lwt relfiles = Relfiles.new_map conf in
      let%lwt relkeys = Relkeys.new_map conf in
      if !arg_xml then
        xml_output_keys !arg_files relfiles relkeys
      else
        csv_output_keys !arg_files relfiles relkeys
    else Lwt.return ()

let () = Lwt_main.run (main ())
