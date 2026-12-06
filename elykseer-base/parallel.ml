(* running copies in parallel, racing them and measuring them, for
   theories/Distribution.v (parallel_map, race, timed) *)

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
  ignore (Curlio.take_latency ());
  let t0 = Clock.now_us () in
  let r = f () in
  let us = Clock.now_us () - t0 in
  (r, (n us, n (Curlio.take_latency ())))

(* runs f with the flag that cancels its transfers *)
let cancellable flag f =
  let slot = Domain.DLS.get Curlio.cancel in
  let before = !slot in
  slot := Some flag;
  Fun.protect ~finally:(fun () -> slot := before) f

(* true if nothing was written to [fd] within [seconds] *)
let rec timed_out fd seconds =
  match Unix.select [fd] [] [] seconds with
  | [], _, _ -> true
  | _ -> false
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> timed_out fd seconds

(* runs f in this domain, which keeps its connections. If it has not returned
   after [after] microseconds, g runs in a domain of its own. The first result
   that is [ok] cancels the transfer of the other; one that is cancelled and not
   ok becomes [cancelled us], with the time it had run. Both are finished when
   this returns.
   shortcut: only transfers through curl and rclone can be cancelled; a copy
   between file systems runs to its end *)
let race after ok cancelled f g =
  let stop_f = Atomic.make false and stop_g = Atomic.make false in
  let run stop stop_other h () =
    let t0 = Clock.now_us () in
    match cancellable stop h with
    | r ->
      if ok r then (Atomic.set stop_other true; Ok r)
      else if Atomic.get stop then Ok (cancelled (Clock.now_us () - t0))
      else Ok r
    | exception e -> Error (e, Printexc.get_raw_backtrace ()) in
  let finished, finish = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () -> Unix.close finished; Unix.close finish) (fun () ->
      let second = ref None in
      (* a thread only waits: the domain is started if the time runs out *)
      let timer = Thread.create (fun () ->
          if timed_out finished (float_of_int after /. 1e6) then
            second := Some (Domain.join (Domain.spawn (run stop_g stop_f g)))) () in
      let first = run stop_f stop_g f () in
      ignore (Unix.write finish (Bytes.make 1 '.') 0 1);
      Thread.join timer;
      let get = function Ok r -> r | Error (e, bt) -> Printexc.raise_with_backtrace e bt in
      let first = get first in
      (first, Option.map get !second))
