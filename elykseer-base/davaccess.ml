(* low-level WebDAV access for the WebDAV sink in theories/Distribution.v (dav_*
   axioms). Every function returns the HTTP status code, or a negated curl error
   code; the decisions are made in Coq *)

type server = { protocol : string; host : string; port : string; user : string; password : string }

let is_2xx code = code >= 200 && code < 300

let url s path =
  let path = if String.starts_with ~prefix:"/" path then path else "/" ^ path in
  Printf.sprintf "%s://%s:%s%s" s.protocol s.host s.port (Curlio.encode_path path)

let request s ?meth ?upload ?(headers = []) ?(setup = fun _ -> ()) path =
  Curlio.request ~kind:"dav" ?upload ~url:(url s path) (fun c ->
      Curl.set_username c s.user;
      Curl.set_password c s.password;
      Curl.set_httpauth c [Curl.CURLAUTH_BASIC];
      Option.iter (Curl.set_customrequest c) meth;
      if headers <> [] then Curl.set_httpheader c headers;
      setup c)

let status = function
  | Ok (code, _, _) -> code
  | Error code -> code

let report path code =
  if not (is_2xx code) && code > 0 then Printf.eprintf "error HTTP %d for %s\n%!" code path;
  code

let delete s ~resource = status (request s ~meth:"DELETE" resource)

(* the collections above a resource, outermost first; those that exist answer 405 *)
let make_collections s resource =
  match List.rev (List.filter (( <> ) "") (String.split_on_char '/' resource)) with
  | [] -> ()
  | _ :: above ->
    ignore (List.fold_left (fun path name ->
        let path = path ^ "/" ^ name in
        ignore (request s ~meth:"MKCOL" (path ^ "/"));
        path)
        "" (List.rev above))

(* uploads to [part] and moves it to [resource], so the chunk appears complete or
   not at all *)
let put s ~resource ~part ~file =
  match Curlio.read_file file with
  | None -> Curlio.local_io_error
  | Some data ->
    let send () = status (request s ~upload:data part) in
    let code = match send () with
      | 404 | 409 -> make_collections s part; send ()     (* a parent is missing *)
      | code -> code in
    if not (is_2xx code) then report part code else
      let moved = status (request s ~meth:"MOVE" ~headers:["Destination: " ^ url s resource; "Overwrite: T"] part) in
      if not (is_2xx moved) then ignore (delete s ~resource:part);
      report resource moved

(* writes the file only on an HTTP success *)
let get s ~resource ~file =
  match request s resource with
  | Error code -> code
  | Ok (code, _, _) when not (is_2xx code) -> report resource code
  | Ok (code, body, _) -> if Curlio.write_new file body then code else Curlio.local_io_error

(* the status and the size of the resource *)
let head s ~resource =
  match request s ~setup:(fun c -> Curl.set_nobody c true) resource with
  | Error code -> code, 0
  | Ok (code, _, _) when not (is_2xx code) -> code, 0
  | Ok (code, _, c) ->
    let n = int_of_float (Curl.get_contentlengthdownload c) in
    if n >= 0 then code, n
    else (Printf.eprintf "no size in the answer for %s\n%!" resource; Curlio.local_io_error, 0)

(* the status, the number of bytes received and their digest; nothing is written *)
let range s ~resource ~key ~offset ~length =
  match request s ~setup:(fun c -> Curl.set_range c (Printf.sprintf "%d-%d" offset (offset + length - 1))) resource with
  | Error code -> code, 0, ""
  | Ok (code, body, _) -> code, String.length body, Curlio.digest ~key ~offset ~length body

(* the names in a collection, from the href elements of a PROPFIND, whatever their
   namespace prefix *)
let entries s dir =
  let trim h = if String.ends_with ~suffix:"/" h then String.sub h 0 (String.length h - 1) else h in
  let self = trim ("/" ^ dir) in
  match request s ~meth:"PROPFIND" ~headers:["Depth: 1"] (self ^ "/") with
  | Ok (207, body, _) ->
    String.split_on_char '<' body
    |> List.filter_map (fun element ->
        match String.index_opt element '>' with
        | Some i when String.ends_with ~suffix:"href" (String.lowercase_ascii (String.sub element 0 i))
                   && element.[0] <> '/' ->
          let href = trim (String.sub element (i + 1) (String.length element - i - 1)) in
          let name = Filename.basename href in
          if String.ends_with ~suffix:(self ^ "/" ^ name) href then Some name else None
        | _ -> None)
  | _ -> []

(* the chunk keys below the collection [base] *)
let list s ~base =
  let base = if String.starts_with ~prefix:"/" base then String.sub base 1 (String.length base - 1) else base in
  Curlio.walk_keys (entries s) base
