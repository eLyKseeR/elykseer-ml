(* mounts a snapshot of the meta data database as a read-only file system.
   Linux only; the file system calls are in lxr_mount_stubs.c.
   shortcut: one thread serves all requests, so a slow fetch from a sink blocks
   them all; and fetched chunks stay in the chunk directory. Change this when load
   tests or the size of the volume demand it *)

open Elykseer__Lxr
open Elykseer__Lxr.Configuration

open Elykseer_utils

(* the three types are read by the C code: keep the order *)
type error = Noent | Io | Notdir | Isdir [@@warning "-37"]
type attr = { kind : Reldirs.kind; mode : int; size : int; uid : int; gid : int; mtime_us : int }
[@@warning "-69"]
type ops = {
  getattr : string -> (attr, error) result;
  readdir : string -> (string list, error) result;
  readlink : string -> (string, error) result;
  openfile : string -> (int, error) result;
  read : int -> int -> int -> (string, error) result;      (* handle, offset, length *)
  release : int -> unit;
} [@@warning "-69"]

external fuse_run : string array -> string -> ops -> int = "lxr_fuse_run"

let arg_verbose = ref false
let arg_mountpoint = ref []
let arg_dbpath = ref ""
let arg_signer = ref ""
let arg_chunkpath = ref ""
let arg_myid = ref Cli.default_myid
let arg_sources = ref ""
let arg_insecure = ref false
let arg_snapshot = ref "latest"
let arg_subpath = ref ""
let arg_cached = ref 3

let usage_msg = "lxr_mount -x chunkpath -d dbpath [-i myid] [--snapshot latest|<name>] [--subpath dir] [--sources sinks.json [--insecure]] [--cache n] [-v] <mountpoint>"

let argspec =
  [
    Keysetup.signer_spec arg_signer;
    ("-v", Arg.Set arg_verbose, "verbose output");
    ("-x", Arg.Set_string arg_chunkpath, "sets path for encrypted chunks");
    ("-d", Arg.Set_string arg_dbpath, "sets database path");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("--snapshot", Arg.Set_string arg_snapshot, "the snapshot to mount (default: latest)");
    ("--subpath", Arg.Set_string arg_subpath, "mounts this directory of the snapshot only");
    ("--sources", Arg.Set_string arg_sources, "sets path of a sink configuration: the missing chunks of an assembly are fetched from the sinks into the chunk directory when it is read");
    ("--insecure", Arg.Set arg_insecure, "with --sources: allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others");
    ("--cache", Arg.Set_int arg_cached, "number of decrypted assemblies kept in memory (default 3)");
  ]

let anon_args_fun a = arg_mountpoint := a :: !arg_mountpoint

let die fmt = Printf.ksprintf (fun m -> prerr_endline m; exit 2) fmt

let report fmt = Printf.ksprintf (fun m -> Printf.eprintf "lxr_mount: %s\n%!" m) fmt

(* an exception must not get to the C code unreported *)
let guard what f =
  try f () with e -> report "%s: %s" what (Printexc.to_string e); Error Io

(* the file system of the directory [root] of the snapshot [view] *)
let filesystem view reader ~root =
  let join a b = if a = "" then b else if b = "" then a else a ^ "/" ^ b in
  (* a path of the file system starts with '/' *)
  let in_snapshot path = join root (String.sub path 1 (String.length path - 1)) in
  (* the snapshot does not change: a listing is read once *)
  let listings = Hashtbl.create 64 in
  let listing dir =
    match Hashtbl.find_opt listings dir with
    | Some l -> Some l
    | None ->
      Option.map (fun entries ->
          let l = Hashtbl.create 16 in
          List.iter (fun (e : Reldirs.entry) -> Hashtbl.replace l e.name e) entries;
          Hashtbl.replace listings dir l;
          l) (match Lwt_main.run (Reldirs.find dir view) with
              | l -> l
              | exception Metacrypt.Unreadable msg -> report "%s" msg; None) in
  let in_listing dir name =
    match listing dir with
    | None -> report "no listing of directory '%s'" dir; Error Io
    | Some l -> Option.to_result ~none:Noent (Hashtbl.find_opt l name) in
  let entry path =
    in_listing (in_snapshot (Filename.dirname path)) (Filename.basename path) in
  let attr (e : Reldirs.entry) =
    let size = match e.kind with
      | File -> e.size
      | Dir -> 4096
      | Symlink -> String.length e.target in
    { kind = e.kind; mode = e.mode; size; uid = e.uid; gid = e.gid; mtime_us = e.mtime_us } in
  (* the top directory has an entry only if it is below the top of the snapshot *)
  let top =
    let synthetic = { kind = Reldirs.Dir; mode = 0o555; size = 4096; uid = Unix.getuid ()
                    ; gid = Unix.getgid (); mtime_us = 0 } in
    if root = "" then synthetic else
      let parent = match Filename.dirname root with "." -> "" | p -> p in
      match in_listing parent (Filename.basename root) with
      | Ok e -> attr e
      | Error _ -> synthetic in
  let handles = Hashtbl.create 16 in
  let last = ref 0 in
  { getattr = (fun path -> guard path @@ fun () ->
        if path = "/" then Ok top else Result.map attr (entry path));
    readdir = (fun path -> guard path @@ fun () ->
        match listing (in_snapshot path) with
        | None -> report "no listing of directory '%s'" (in_snapshot path); Error Io
        | Some l -> Ok (Hashtbl.fold (fun name _ acc -> name :: acc) l []));
    readlink = (fun path -> guard path @@ fun () ->
        Result.bind (entry path) (fun e ->
            if e.kind = Symlink then Ok e.target else Error Io));
    openfile = (fun path -> guard path @@ fun () ->
        Result.bind (entry path) (fun e ->
            match e.kind with
            | Dir -> Error Isdir
            | Symlink -> Error Io
            | File ->
              match Lwt_main.run (Reader.open_file reader view e) with
              | Error msg -> report "%s" msg; Error Io
              | Ok file ->
                incr last;
                Hashtbl.replace handles !last file;
                Ok !last));
    read = (fun handle off len -> guard "read" @@ fun () ->
        match Hashtbl.find_opt handles handle with
        | None -> Error Io
        | Some file ->
          match Reader.read reader file ~off ~len with
          | Ok data -> Ok data
          | Error msg -> report "%s" msg; Error Io);
    release = (fun handle -> Hashtbl.remove handles handle);
  }

(* everything that needs Lwt is set up before libfuse takes over *)
let setup conf =
  let%lwt db = Relfiles.new_map conf in
  let%lwt view = match%lwt Relfiles.at_snapshot db !arg_snapshot with
    | Ok view -> Lwt.return view
    | Error msg -> die "%s" msg in
  let root = match Reldirs.norm !arg_subpath with
    | Some p -> p
    | None -> die "--subpath must not contain '..'" in
  let%lwt () = match%lwt (try%lwt Reldirs.find root view with Metacrypt.Unreadable msg -> die "%s" msg) with
    | Some _ -> Lwt.return ()
    | None when root = "" -> die "the snapshot has no directory listings: back up again"
    | None -> die "'%s' is not a directory of the snapshot" root in
  let%lwt announce =
    if !arg_sources = "" then Lwt.return None else
      (* no repository of measurements: a mount does not write *)
      match%lwt Sourcing.load ~insecure:!arg_insecure conf ~configpath:!arg_sources
                  ~metrics:"" Distribution.GET with
      | Ok src -> Lwt.return (Some (Sourcing.on_demand ~verbose:!arg_verbose ~retry:true src))
      | Error msg -> die "%s" msg in
  let%lwt keys = Relkeys.new_map conf in
  let reader = Reader.create ?announce ~cached:!arg_cached conf keys in
  Lwt.return (view, reader, root)

let main () =
  Arg.parse argspec anon_args_fun usage_msg;
  let mountpoint = match !arg_mountpoint with
    | [ m ] -> m
    | _ -> Cli.usage_error argspec usage_msg "exactly one mountpoint is needed" in
  Cli.require argspec usage_msg [("-x", !arg_chunkpath); ("-d", !arg_dbpath)];
  Cli.require_db !arg_dbpath;
  Cli.warn_default_myid !arg_myid;
  if !arg_cached < 1 then Cli.usage_error argspec usage_msg "--cache must be at least 1";
  (* the log is read while the process runs *)
  Out_channel.set_buffered stdout false;
  let conf : configuration = {
    (* reading takes the number of chunks from the key information *)
    config_nchunks = Nchunks.from_int Cli.min_nchunks;
    path_chunks = !arg_chunkpath;
    path_db     = !arg_dbpath;
    my_id       = !arg_myid;
    trace       = if !arg_verbose then Tracer.stdoutTracerDebug else Tracer.stdoutTracerWarning } in
  Lwt_main.run (Keysetup.unlock ~signer:!arg_signer ~db:!arg_dbpath ~my_id:!arg_myid);
  let (view, reader, root) = Lwt_main.run (setup conf) in
  (* outside of Lwt_main.run: the operations call it themselves *)
  let fs = filesystem view reader ~root in
  (* default_permissions: the kernel checks the permissions of the entries *)
  exit (fuse_run [| "lxr_mount"; "-o"; "ro,default_permissions,allow_other,fsname=lxr,subtype=lxr" |]
          mountpoint fs)

let () = main ()
