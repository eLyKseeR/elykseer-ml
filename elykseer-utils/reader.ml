
open Elykseer__Lxr

type t = {
  mutable cache : AssemblyCache.assemblycache;
  keys : Relkeys.t;
  announce : Relkeys.aid -> Assembly.keyinformation -> unit Lwt.t;
  known : (string, unit) Hashtbl.t;       (* assemblies with a key in the cache *)
}

let create ?(announce = fun _ _ -> Lwt.return ()) ~cached conf keys =
  { cache = AssemblyCache.prepare_assemblycache conf (Conversion.i2p cached) false
  ; keys; announce; known = Hashtbl.create 64 }

type file = {
  size : int;
  blocks : Assembly.blockinformation array;     (* by position, without gaps *)
}

let pos (b : Assembly.blockinformation) = Conversion.n2i b.filepos
let len_of (b : Assembly.blockinformation) = Conversion.n2i b.blocksize

(* a missing key is not an error here: reading its blocks fails, and the next
   open looks again *)
let add_key t aid =
  if Hashtbl.mem t.known aid then Lwt.return () else
    match%lwt Relkeys.find aid t.keys with
    | None -> Lwt.return ()
    | Some ki ->
      let%lwt () = t.announce aid ki in
      t.cache <- { t.cache with ackstore = Store.KeyListStore.add aid ki t.cache.ackstore };
      Hashtbl.replace t.known aid ();
      Lwt.return ()

let open_file t view (e : Reldirs.entry) =
  (* an empty file has no blocks, and may still have the relation of its former content *)
  if e.size = 0 then Lwt.return (Ok { size = 0; blocks = [||] }) else
    match%lwt Relfiles.find e.fhash view with
    | None -> Lwt.return (Error (e.name ^ ": no meta data found"))
    | Some r when r.rfi.fchecksum <> e.fchecksum || Conversion.n2i r.rfi.fsize <> e.size ->
      Lwt.return (Error (e.name ^ ": the meta data does not agree with the directory listing"))
    | Some r ->
      let blocks = Array.of_list r.rfbs in
      Array.sort (fun a b -> compare (pos a) (pos b)) blocks;
      let covered = Array.fold_left (fun at b -> if pos b = at then at + len_of b else -1) 0 blocks in
      if covered <> e.size then
        Lwt.return (Error (e.name ^ ": the blocks do not cover the file"))
      else
        let aids = List.sort_uniq compare (List.map (fun (b : Assembly.blockinformation) -> b.blockaid) r.rfbs) in
        let%lwt () = Lwt_list.iter_s (add_key t) aids in
        Lwt.return (Ok { size = e.size; blocks })

(* the index of the block that holds position [off] *)
let index file off =
  let rec search lo hi =
    if lo >= hi then lo else
      let mid = (lo + hi + 1) / 2 in
      if pos file.blocks.(mid) <= off then search mid hi else search lo (mid - 1) in
  search 0 (Array.length file.blocks - 1)

let block t (b : Assembly.blockinformation) =
  match AssemblyCache.ensure_assembly t.cache b.blockaid with
  | None -> Error (Printf.sprintf "assembly %s cannot be read" (Assembly.short_aid b.blockaid))
  | Some (env, cache) ->
    t.cache <- cache;
    match Assembly.restore env.cur_buffer b with
    | None -> Error (Printf.sprintf "damaged block in assembly %s" (Assembly.short_aid b.blockaid))
    | Some buf -> Ok (Mlcpp_cstdio.Cstdio.File.Buffer.to_string (Cstdio.BufferPlain.to_buffer buf))

let read t file ~off ~len =
  if off < 0 || len < 0 then Error "negative offset or length" else
    let len = max 0 (min len (file.size - off)) in
    let out = Bytes.create len in
    let rec copy i filled =
      if filled = len then Ok (Bytes.unsafe_to_string out) else
        let b = file.blocks.(i) in
        match block t b with
        | Error msg -> Error msg
        | Ok data ->
          let skip = off + filled - pos b in
          let n = min (len - filled) (len_of b - skip) in
          Bytes.blit_string data skip out filled n;
          copy (i + 1) (filled + n) in
    try if len = 0 then Ok "" else copy (index file off) 0
    with e -> Error (Printexc.to_string e)
