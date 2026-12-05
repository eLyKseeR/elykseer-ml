(* running copies in parallel and measuring them, for theories/Distribution.v
   (parallel_map, timed) *)

(* one domain per element: the file copies run in parallel too, whether or not a
   binding releases the runtime lock. All are joined, then the first failure raised.
   shortcut: no limit on the number of domains (OCaml allows 128); batch them once
   there are that many sinks *)
let map f = function
  | ([] | [ _ ]) as l -> List.map f l
  | l ->
    let run x () = try Ok (f x) with e -> Error (e, Printexc.get_raw_backtrace ()) in
    List.map (fun x -> Domain.spawn (run x)) l
    |> List.map Domain.join
    |> List.map (function Ok y -> y | Error (e, bt) -> Printexc.raise_with_backtrace e bt)

(* the result of f with its duration and the time to the first byte, in
   microseconds; n converts to the numbers of the caller *)
let timed n f =
  ignore (S3access.take_latency ());
  let t0 = Clock.now_us () in
  let r = f () in
  let us = Clock.now_us () - t0 in
  (r, (n us, n (S3access.take_latency ())))
