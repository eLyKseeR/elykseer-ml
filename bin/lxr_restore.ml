
open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

open Mlcpp_filesystem

let arg_verbose = ref false
let arg_files = ref []
let arg_dbpath = ref ""
let arg_chunkpath = ref ""
let arg_outpath = ref (Filename.get_temp_dir_name ())
let arg_myid = ref Cli.default_myid
let arg_verify = ref false
(* fetching missing chunks from sinks *)
let arg_sources = ref ""
let arg_metricspath = ref ""
let arg_insecure = ref false
(* cache of decrypted assemblies; unset = defaults / environment (see Elykseer_base.Slot) *)
let arg_noseal = ref false
let arg_cipher = ref ""
let arg_threads = ref (-1)

let usage_msg = "lxr_restore -x chunkpath -d dbpath [-o outpath] [-v] [-i myid] [--sources sinks.json [-m metricspath] [--insecure]] [--no-seal] [--cipher chacha20|aes256ctr] [--threads n] <file1> [<file2>] ...\n       lxr_restore --verify -x chunkpath -d dbpath [-v] [-i myid] [--sources sinks.json] [<file1> ...]"

let argspec =
  [
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-x", Arg.Set_string arg_chunkpath, "sets path for encrypted chunks");
    ("-o", Arg.Set_string arg_outpath, "sets output path for restored files (default: temp directory)");
    ("-d", Arg.Set_string arg_dbpath, "sets database path");
    ("-n", Arg.Int (fun _ -> prerr_endline "lxr_restore: parameter -n is obsolete and ignored, the number of chunks is read from the key information"), "obsolete, ignored");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("--sources", Arg.Set_string arg_sources, "sets path of a sink configuration: the missing chunks of an assembly are fetched from the sinks into the chunk directory when it is read");
    ("-m", Arg.Set_string arg_metricspath, "sets path of the repository for transfer measurements (with --sources)");
    ("--insecure", Arg.Set arg_insecure, "with --sources: allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
    ("--no-seal", Arg.Set arg_noseal, "keep decrypted assemblies in memory unsealed (also: LXR_SEAL=0); for debugging and measurements");
    ("--cipher", Arg.Symbol (["chacha20"; "aes256ctr"], fun c -> arg_cipher := c), " cipher that seals decrypted assemblies in memory (default aes256ctr; also: LXR_CIPHER); chacha20 for CPUs without AES instructions");
    ("--threads", Arg.Set_int arg_threads, "number of threads that load a decrypted assembly into the cache (default: performance cores, at most 8; also: LXR_THREADS)");
    ("--verify", Arg.Set arg_verify, "restores into a temporary directory, compares each file with its checksum from the meta data, and removes it; without file names: all files of the identifier");
  ]

let anon_args_fun fn = arg_files := fn :: !arg_files

(* the restored file must stay below the output directory, also when
   following symlinks that already exist in it *)
let contained_target basep fname =
  match Pathutils.restore_relpath fname with
  | Error msg -> Error msg
  | Ok relp ->
    let targetp = Filesystem.Path.append basep (Filesystem.Path.from_string relp) in
    match Filesystem.Path.weakly_canonical basep, Filesystem.Path.weakly_canonical targetp with
    | Some cbase, Some ctarget
      when Pathutils.is_below ~base:(Filesystem.Path.to_string cbase) (Filesystem.Path.to_string ctarget) ->
        Ok (Filesystem.Path.from_string relp, targetp)
    | _ -> Error (Printf.sprintf "file name '%s' resolves outside of the output directory" fname)

(* restores a file and returns (bytes restored, success, processor);
   a file that could not be completely restored is removed again *)
let restore_file proc basep (fname, ofbs) =
  match ofbs with
  | None -> let%lwt () = Lwt_io.printlf "  cannot restore file '%s': no meta data found" fname in Lwt.return (0,false,proc)
  | Some (rfbs : Relfiles.relation) ->
    match contained_target basep fname with
    | Error msg -> let%lwt () = Lwt_io.printlf "  cannot restore file '%s': %s" fname msg in Lwt.return (0,false,proc)
    | Ok (relp, targetp) ->
      let target = Filesystem.Path.to_string targetp in
      if Filesystem.Path.exists targetp then
        let%lwt () = Lwt_io.printlf "  cannot restore file '%s': '%s' already exists" fname target in
        Lwt.return (0,false,proc)
      else
        match Processor.file_restore proc basep relp rfbs.rfbs with
        | exception Elykseer_base.Assembly.Content_error msg ->
          if Sys.file_exists target then Sys.remove target;
          let%lwt () = Lwt_io.printlf "  failed to restore file '%s': %s" fname msg in
          Lwt.return (0,false,proc)
        | (n, proc') ->
        let n = Conversion.n2i n
        and fsize = Conversion.n2i rfbs.rfi.fsize in
        if n = fsize && !arg_verify then begin
          (* the blocks were verified already, this checks the file as a whole *)
          let ok = Elykseer_crypto.Sha3_256.file target = rfbs.rfi.fchecksum in
          Sys.remove target;
          let%lwt () = if not ok then Lwt_io.printlf "  failed to verify file '%s': checksum differs" fname
                       else if !arg_verbose then Lwt_io.printlf "  verified file '%s'" fname
                       else Lwt.return () in
          Lwt.return ((if ok then n else 0), ok, proc')
        end
        else if n = fsize then
          Lwt.return (n,true,proc')
        else begin
          (* missing blocks: e.g. lost chunks, wrong key, or corrupted data *)
          if Sys.file_exists target then Sys.remove target;
          let%lwt () = Lwt_io.printlf "  failed to restore file '%s': restored %d of %d bytes" fname n fsize in
          Lwt.return (0,false,proc')
        end

(* the assembly ids of the file blocks to be restored *)
let assembly_ids rels =
  let laids = List.fold_left (fun acc (_, ofbs) ->
                match ofbs with
                | None -> acc
                | Some (fbs : Relfiles.relation) ->
                    List.append (List.map (fun (bi : Assembly.blockinformation) -> bi.blockaid) fbs.rfbs) acc
              ) [] rels in
  List.sort_uniq (compare) laids

(* puts their encryption keys into the key store of the assembly cache *)
let ensure_keys_available (ac0 : AssemblyCache.assemblycache) relk rels =
  let%lwt kstore' = Lwt_list.fold_left_s (fun kstore aid ->
                      match%lwt Relkeys.find aid relk with
                      | None -> Lwt.return kstore
                      | Some ki -> Lwt.return (Store.KeyListStore.add aid ki kstore)
                    ) ac0.ackstore (assembly_ids rels)
                    in
  Lwt.return { ac0 with ackstore = kstore' }

(* brings the chunks of one assembly into the chunk directory, given its number of
   chunks and its record. A problem is only reported here: the restore decides for
   each file whether its data is there *)
let fetch_assembly (src : Sourcing.t) aid (nchunks, record) =
  let keys = Distribution.enumerate_chunk_keys src.conf aid nchunks in
  let short = Assembly.short_aid aid in
  let fetch chunks held =
    let r = Sourcing.fetch src ~expected:(Sourcing.expected chunks) ~tagkey:(Distribution.chunk_tag_key aid) held in
    if r.missing <> [] then
      Printf.eprintf "assembly %s: %d chunks could not be fetched\n%!" short (List.length r.missing)
    else if !arg_verbose && r.results <> [] then
      Printf.eprintf "assembly %s: chunks fetched from the sinks\n%!" short in
  let local k =
    Distribution.is_chunk_file (Filesystem.Path.from_string (Filename.concat src.conf.path_chunks k)) in
  match record with
  | Error msg -> Printf.eprintf "%s\n%!" msg
  | Ok (Some chunks) -> fetch chunks (List.map (fun k -> (k, Relchunks.sinks_of k chunks)) keys)
  (* nothing is recorded: the sinks are only asked if chunks are missing *)
  | Ok None when List.for_all local keys -> ()
  | Ok None ->
    (* a restore does not write the database: local chunks that may be damaged
       must not become the recorded ones *)
    match Sourcing.ask src aid keys with
    | Error msg -> Printf.eprintf "%s\n%!" msg
    | Ok found -> fetch [] found.held

(* lets the assembly cache fetch the chunks of an assembly when it needs them
   (Assembly.recall). The database is read before: recall cannot wait for it *)
let source_on_demand (src : Sourcing.t) relk aids =
  let%lwt known = Lwt_list.filter_map_s (fun aid ->
      match%lwt Relkeys.find aid relk with
      | None -> Lwt.return None      (* the restore reports the missing key *)
      | Some (ki : Assembly.keyinformation) ->
        let nchunks = Nchunks.from_int (Conversion.p2i ki.localnchunks) in
        let%lwt record = Sourcing.find_record src.conf aid in
        Lwt.return (Some (aid, (nchunks, record)))) aids in
  let waiting = Hashtbl.of_seq (List.to_seq known) in
  (* each assembly once: the cache may ask again for one it could not read *)
  Elykseer_base.Source_hook.hook := (fun aid ->
      Option.iter (fun a -> Hashtbl.remove waiting aid; fetch_assembly src aid a) (Hashtbl.find_opt waiting aid));
  Lwt.return ()

(* the meta data of a file. An empty file has no blocks and therefore no
   relation, or still the one of its former content: the directory listing knows *)
let find_relation relf fn =
  let fhash = Elykseer_crypto.Sha3_256.string (fn ^ !arg_myid) in
  match%lwt Reldirs.find_entry fn relf with
  | Some e when e.kind = Reldirs.File && e.size = 0 && e.fhash = fhash ->
    let rfi : Filesupport.fileinformation =
      { fname = fn; fhash; fsize = Conversion.i2n 0; fowner = string_of_int e.uid
      ; fpermissions = Conversion.i2n 0; fmodified = ""; fchecksum = e.fchecksum } in
    Lwt.return (Some { Relfiles.rfi; rfbs = [] })
  | _ -> Relfiles.find fhash relf

(* returns the number of files that failed to restore *)
let restore_files (proc0 : Processor.processor) src relf relk basep fns =
    match fns with
    | [] -> Lwt.return 0
    | _  -> (* the meta data of each file is read only once *)
            let%lwt rels = Lwt_list.map_s (fun fn ->
                             let%lwt ofbs = find_relation relf fn in
                             Lwt.return (fn, ofbs)) fns in
            let%lwt () = match src with
              | None -> Lwt.return ()
              | Some src -> source_on_demand src relk (assembly_ids rels) in
            let%lwt ac' = ensure_keys_available proc0.cache relk rels in
            let proc1 = { proc0 with cache = ac'} in
              let nf = List.length fns in
              let%lwt (cnt,nok,_proc') = Lwt_list.fold_left_s (fun (c,k,proc) fn ->
                                       let%lwt (c',ok,proc') = restore_file proc basep fn in
                                       Lwt.return(c + c', (if ok then k + 1 else k), proc')
                                     ) (0,0,proc1) rels in
              let%lwt () = match src with
                | None -> Lwt.return ()
                | Some src ->
                  match%lwt Sourcing.save src with
                  | Ok () -> Lwt.return ()
                  | Error msg -> Lwt_io.eprintl msg in
              let nfailed = nf - nok in
              let%lwt () = if !arg_verbose || nfailed > 0 then
                Lwt_io.printlf "  %s %d of %d files with %d bytes in total" (if !arg_verify then "verified" else "restored") nok nf cnt
                else Lwt.return () in
              Lwt.return nfailed

let exists_output_dir d =
  let dp = Filesystem.Path.from_string d in
  if Filesystem.Path.exists dp && Filesystem.Path.is_directory dp
    then true
    else begin
      Printf.printf "output directory '%s' does not exist or is not a directory\n" d;
      false
    end

let main () = Arg.parse argspec anon_args_fun usage_msg;
    let () = Elykseer_base.Slot.configure
        ?seal:(if !arg_noseal then Some false else None)
        ?cipher:(match !arg_cipher with "chacha20" -> Some Elykseer_base.Slot.Chacha20 | "aes256ctr" -> Some Elykseer_base.Slot.Aes256ctr | _ -> None)
        ?threads:(if !arg_threads >= 0 then Some !arg_threads else None) () in
    let () = if !arg_files <> [] || !arg_verify then begin
        Cli.require argspec usage_msg [("-x", !arg_chunkpath); ("-d", !arg_dbpath)];
        Cli.require_db !arg_dbpath;
        Cli.warn_default_myid !arg_myid end in
    if not !arg_verify && !arg_files <> [] && not (exists_output_dir !arg_outpath) then
      Lwt.return 1
    else if !arg_verify || !arg_files <> []
    then
      let myid = !arg_myid in
      let tracer = if !arg_verbose then Tracer.stdoutTracerDebug else Tracer.stdoutTracerWarning in
      let conf : configuration = {
                    (* restore reads the number of chunks from the key information *)
                    config_nchunks = Nchunks.from_int Cli.min_nchunks;
                    path_chunks = !arg_chunkpath;
                    path_db     = !arg_dbpath;
                    my_id       = myid;
                    trace       = tracer } in
      let%lwt src =
        if !arg_sources = "" then Lwt.return None else
          match%lwt Sourcing.load ~insecure:!arg_insecure conf ~configpath:!arg_sources
                      ~metrics:!arg_metricspath Distribution.GET with
          | Ok src -> Lwt.return (Some src)
          | Error msg -> prerr_endline msg; exit 2 in
      let proc = Processor.prepare_processor conf in
      let%lwt relf = Relfiles.new_map conf in
      let%lwt relk = Relkeys.new_map conf in
      if !arg_verify then
        let tmpdir = Filename.temp_dir "lxr_verify" "" in
        let%lwt fns = match !arg_files with
          | [] -> (* all files of this identifier *)
            let%lwt hs = Relfiles.hashes relf in
            Lwt_list.filter_map_s (fun h ->
                match%lwt Relfiles.find h relf with
                | Some r -> Lwt.return (Some r.rfi.fname)
                | None -> Lwt.return None) hs
          | fns -> Lwt.return fns in
        let%lwt nfailed = restore_files proc src relf relk (Filesystem.Path.from_string tmpdir) fns in
        ignore (Sys.command (Filename.quote_command "rm" ["-rf"; tmpdir]));
        Lwt.return nfailed
      else
      let basep = Filesystem.Path.from_string !arg_outpath in
      restore_files proc src relf relk basep !arg_files
    else
      let%lwt () = Lwt_io.printl "nothing to do." in
      Lwt.return 0

let () = if Lwt_main.run (main ()) > 0 then exit 1
