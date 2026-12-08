(* low-level access through the rclone program for the rclone sink in
   theories/Distribution.v (rclone_* axioms). One process per request, started with
   an argument vector (no shell). Every function returns the exit status; the
   decisions are made in Coq *)

type server = { config : string (* configuration file; "": the default of rclone *) }

let not_installed = 127
let io_error = 1
let not_found = 3

(* waits for the child; one that is cancelled is killed *)
let rec wait pid pause =
  match Unix.waitpid [Unix.WNOHANG] pid with
  | 0, _ ->
    if Curlio.cancelled () then (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
    Unix.sleepf pause;
    wait pid (min 0.05 (pause *. 2.))
  | _, Unix.WEXITED n -> n
  | _, (Unix.WSIGNALED _ | Unix.WSTOPPED _) -> io_error
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait pid pause

(* runs rclone and returns its exit status and output; the output goes through a
   file, so that a large one cannot block *)
let run s args =
  let out = Filename.temp_file "lxr_rclone" ".out" in
  Fun.protect ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ()) (fun () ->
      let argv = [ "rclone" ]
                 @ (if s.config = "" then [] else [ "--config"; s.config ])
                 (* retries are those of the scheduler *)
                 @ [ "--retries"; "1"; "--low-level-retries"; "1"; "--contimeout"; "30s"; "--timeout"; "60s";
                     "--log-level"; "ERROR" ]
                 @ args in
      let fin = Unix.openfile "/dev/null" [Unix.O_RDONLY; Unix.O_CLOEXEC] 0
      and fout = Unix.openfile out [Unix.O_WRONLY; Unix.O_CLOEXEC] 0 in
      let pid =
        match Unix.create_process "rclone" (Array.of_list argv) fin fout Unix.stderr with
        | pid -> Some pid
        | exception Unix.Unix_error (e, _, _) -> Printf.eprintf "cannot run rclone: %s\n%!" (Unix.error_message e); None in
      Unix.close fin; Unix.close fout;
      match pid with
      | None -> not_installed, ""
      | Some pid ->
        let code = wait pid 0.001 in
        code, In_channel.with_open_bin out In_channel.input_all)

let status s args = fst (run s args)

let delete s ~resource = status s [ "deletefile"; "--"; resource ]

(* copies to [part] and moves it to [resource] *)
let put s ~resource ~part ~file =
  match status s [ "copyto"; "--ignore-times"; "--"; file; part ] with
  | 0 ->
    let code = status s [ "moveto"; "--ignore-times"; "--"; part; resource ] in
    if code <> 0 then ignore (delete s ~resource:part);
    code
  | code -> code

let get s ~resource ~file = status s [ "copyto"; "--"; resource; file ]

(* the status and the size of the object; a directory there is no object *)
let head s ~resource =
  match run s [ "lsjson"; "--stat"; "--"; resource ] with
  | 0, out ->
    let open Yojson.Basic.Util in
    begin try
        let j = Yojson.Basic.from_string out in
        if member "IsDir" j |> to_bool then not_found, 0 else 0, member "Size" j |> to_int
      with Yojson.Json_error _ | Type_error _ ->
        Printf.eprintf "no size in the answer of rclone for %s\n%!" resource; io_error, 0
    end
  | code, _ -> code, 0

let range s ~resource ~key ~offset ~length =
  match run s [ "cat"; "--offset"; string_of_int offset; "--count"; string_of_int length; "--"; resource ] with
  | 0, data -> 0, String.length data, Curlio.digest ~key ~offset ~length data
  | code, _ -> code, 0, ""

(* the chunk keys below [base] ("remote:path") *)
let list s ~base =
  match run s [ "lsf"; "--recursive"; "--files-only"; "--"; base ] with
  | 0, out -> String.split_on_char '\n' out |> List.filter (fun k -> Filename.check_suffix k ".lxr")
  | _ -> []
