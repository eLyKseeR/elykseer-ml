(* how the meta data repository behaves with many entries in one directory
     dune exec --profile release qa/bench/irmin_dir_bench.exe [-- size ...]
   The relations are spread over 256 directories by two digits of their hash, so
   a directory of n entries stands for 256 n files (or assemblies) *)

open Elykseer__Lxr
open Elykseer_utils

let time f =
  let t0 = Unix.gettimeofday () in
  let%lwt r = f () in
  Lwt.return (r, Unix.gettimeofday () -. t0)

let seconds f = Lwt.map snd (time f)

let config dir : Configuration.configuration =
  { config_nchunks = Nchunks.from_int 16; path_chunks = Filename.concat dir "chunks"
  ; path_db = Filename.concat dir "db"; my_id = "bench"; trace = Tracer.nullTracer }

let remove dir = ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]))

(* every hash has the same digits 5 and 6: they all go into one directory *)
let fhash i = Printf.sprintf "0000aa%058d" i

let relation i version =
  let rfi : Filesupport.fileinformation =
    { fname = Printf.sprintf "some/directory/file%d" i; fhash = fhash i
    ; fsize = Conversion.i2n version; fowner = "1000"; fpermissions = Conversion.i2n 644
    ; fmodified = "2026-01-01 00:00:00"; fchecksum = String.make 64 'c' } in
  (fhash i, { Relfiles.rfi; rfbs = [] })

let add rels db =
  match%lwt Relfiles.add_all rels db with
  | Ok _ -> Lwt.return ()
  | Error msg -> failwith msg

let one_directory n =
  let dir = Filename.temp_dir "lxr_bench" "" in
  let c = config dir in
  let%lwt db = Relfiles.new_map c in
  let%lwt first = seconds (fun () -> add (List.init n (fun i -> relation i 1)) db) in
  let%lwt one = seconds (fun () -> add [ relation (n / 2) 2 ] db) in
  let k = min n 1000 in
  let%lwt many = seconds (fun () -> add (List.init k (fun i -> relation (i * (n / k)) 3)) db) in
  let%lwt () = Relfiles.close_map db in
  let%lwt db = Relfiles.new_map c in
  let finds = 100 in
  let%lwt find = seconds (fun () ->
      Lwt_list.iter_s (fun i ->
          match%lwt Relfiles.find (fhash (i * 7919 mod n)) db with
          | Some _ -> Lwt.return ()
          | None -> failwith "not found") (List.init finds Fun.id)) in
  let%lwt () = Relfiles.close_map db in
  remove dir;
  Printf.printf "%7d | %9.3f s | %9.3f s | %5d: %8.3f s | %8.2f ms\n%!"
    n first one k many (find /. float finds *. 1000.);
  Lwt.return ()

(* the cost of one sorted insert as irmin-git does it (sorts everything again),
   against a linear insert *)
let one_insert n =
  let entry i = Git.Tree.entry ~name:(fhash i) `Normal "" in
  let entries = Git.Tree.to_list (Git.Tree.of_list (List.init n (fun i -> entry (2 * i)))) in
  let extra = entry (n + 1) in
  let per f =
    let runs = 200 in
    let t0 = Unix.gettimeofday () in
    for _ = 1 to runs do ignore (Sys.opaque_identity (f ())) done;
    (Unix.gettimeofday () -. t0) /. float runs *. 1000. in
  let tree = Git.Tree.of_list entries in
  let sort = per (fun () -> Git.Tree.of_list (extra :: entries)) in
  let linear = per (fun () -> Git.Tree.add extra tree) in
  Printf.printf "%7d | %17.3f ms | %13.3f ms\n%!" n sort linear

(* a directory listing of lxr is one value: it is read once for all lookups *)
let listing n =
  let dir = Filename.temp_dir "lxr_bench" "" in
  let files = Filename.concat dir "files" in
  Sys.mkdir files 0o700;
  for i = 1 to n do close_out (open_out (Filename.concat files (Printf.sprintf "file%d" i))) done;
  Sys.chdir dir;
  let c = config dir in
  let%lwt db = Relfiles.new_map c in
  let scan = Reldirs.new_scan () in
  for i = 1 to n do
    Reldirs.saw_file scan (Printf.sprintf "files/file%d" i) ~size:0 ~fchecksum:(String.make 64 'c') ~fhash:(fhash i)
  done;
  let%lwt write = seconds (fun () ->
      let%lwt changes = Reldirs.changes scan db |> Lwt.map (function Ok c -> c | Error m -> failwith m) in
      match%lwt Relfiles.add_all ~changes [] db with
      | Ok _ -> Lwt.return ()
      | Error msg -> failwith msg) in
  let%lwt look = seconds (fun () ->
      let lookup = Reldirs.lookup db in
      Lwt_list.iter_s (fun i ->
          match%lwt lookup (Printf.sprintf "files/file%d" (i + 1)) with
          | Some _ -> Lwt.return ()
          | None -> failwith "not found") (List.init n Fun.id)) in
  let%lwt () = Relfiles.close_map db in
  Sys.chdir "/";
  remove dir;
  Printf.printf "%7d | %9.3f s | %9.3f s\n%!" n write look;
  Lwt.return ()

let () =
  let sizes = match List.tl (Array.to_list Sys.argv) with
    | [] -> [ 250; 1000; 4000; 16000 ]
    | l -> List.map int_of_string l in
  print_endline "relations in one directory of the repository";
  print_endline "entries |  first add |  change 1   |  change k          | one find";
  Lwt_main.run (Lwt_list.iter_s one_directory sizes);
  print_endline "\none insert into a git tree";
  print_endline "entries | sort all (irmin-git) | linear insert";
  List.iter one_insert sizes;
  print_endline "\ndirectory listing (one value per directory of the backup)";
  print_endline "  files |      write | look up all files";
  Lwt_main.run (Lwt_list.iter_s listing sizes)
