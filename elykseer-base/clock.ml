(* the clock for the retry scheduler in theories/Distribution.v *)

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let sleep_until due =
  let now = now_ms () in
  if due > now then Unix.sleepf (float_of_int (due - now) /. 1000.);
  now_ms ()
