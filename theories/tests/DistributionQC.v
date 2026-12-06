(**
      e L y K s e e R
*)

(**
 Property tests of the pure parts of Distribution.v (plan, delay, schedule,
 probe, selection).

 Each property states a theorem of Distribution.v on random inputs, so a wrongly
 stated theorem shows up before the proof work. The scheduler runs with a fake
 world (clock, scripted copy results), so no axiom is extracted.

 Not in _CoqProject: QuickChick extracts and runs OCaml while coqc runs.
 Run: theories/tests/quickchick.sh (after make)
 *)

From QuickChick Require Import QuickChick.
From Stdlib Require Import ZArith NArith Lists.List Bool.
From LXR Require Import Distribution DistributionReplicas.
Import ListNotations QcNotation.

Open Scope nat_scope.

(* QuickChick runs 10000 tests per property by default *)

(** * Generators *)

Definition genSmallNat (hi : nat) : G nat := choose (0, hi).

Definition genWeights : G (list nat) :=
    bindGen (choose (0, 4)) (fun n => vectorOf n (genSmallNat 12)).

Definition genKeys : G (list nat) :=
    bindGen (choose (0, 10)) (fun n => returnGen (seq 0 n)).

Definition genResult : G copy_result :=
    freq [ (3, returnGen Copied); (1, returnGen Present);
           (4, returnGen (Retry 503%Z)); (1, returnGen (Failed 403%Z)) ].

Definition genPolicy : G retrypolicy :=
    bindGen (choose (0, 5)) (fun a =>
    bindGen (choose (0, 20)) (fun b =>
    bindGen (choose (0, 100)) (fun m =>
    bindGen (choose (0, 300)) (fun d =>
    returnGen (mkretrypolicy a (N.of_nat b) (N.of_nat m) (N.of_nat d)))))).

Instance showResult : Show copy_result :=
    { show r := (match r with
                 | Copied => "Copied" | Present => "Present"
                 | Retry c => "Retry" | Failed c => "Failed" end)%string }.

Instance showPolicy : Show retrypolicy :=
    { show p := ("max_attempts=" ++ show p.(max_attempts) ++ " base=" ++ show (N.to_nat p.(base_delay_ms))
                 ++ " max=" ++ show (N.to_nat p.(max_delay_ms)) ++ " deadline=" ++ show (N.to_nat p.(deadline_ms)))%string }.

Definition sum (ls : list nat) : nat := fold_right Nat.add 0 ls.
Definition Ns (ws : list nat) : list N := List.map N.of_nat ws.

(** * Plan *)

(* plan_group_sizes *)
Definition prop_group_sizes :=
    forAll genKeys (fun ks => forAll genWeights (fun ws =>
        if List.list_eq_dec Nat.eq_dec (List.map (@length nat) (distribute_by_weight ks (Ns ws)))
                                       (List.map (fun w => Nat.min w (length ks)) ws)
        then true else false)).
QuickChick prop_group_sizes.

(* copies_exact *)
Definition prop_copies_exact :=
    forAll genKeys (fun ks => forAll genWeights (fun ws =>
        let gs := distribute_by_weight ks (Ns ws) in
        forallb (fun i =>
            Nat.eqb (length (filter (holds nat Nat.eq_dec i) gs))
                    (copies (length ks) (total_weight (length ks) (Ns ws)) i)) ks)).
QuickChick prop_copies_exact.

(* plan_covers and plan_only_chunks *)
Definition prop_plan_covers :=
    forAll genKeys (fun ks => forAll genWeights (fun ws =>
        let sinks := seq 0 (length ws) in
        match plan sinks (Ns ws) ks with
        | None => checker true
        | Some p =>
            checker (forallb (fun k => existsb (fun sg => existsb (Nat.eqb k) (snd sg)) p) ks
                     && forallb (fun sg => forallb (fun k => existsb (Nat.eqb k) ks) (snd sg)) p)
        end)).
QuickChick prop_plan_covers.

(** * Sourcing: sinks are their names "a" or "b" *)

Definition genHolders : G (list String.string) :=
    freq [ (1, returnGen []); (1, returnGen ["a"%string]); (1, returnGen ["b"%string]);
           (1, returnGen ["a"%string; "b"%string]); (1, returnGen ["c"%string]) ].

Definition genChunks : G (list (String.string * list String.string)) :=
    fmap (combine ["k1"; "k2"; "k3"; "k4"; "k5"; "k6"]%string) (vectorOf 6 genHolders).

(* a source as (samples, consecutive failures, age, bandwidth) *)
Definition genSource : G (nat * nat * nat * nat) :=
    bindGen (choose (0, 5)) (fun n => bindGen (choose (0, 4)) (fun c =>
    bindGen (elems_ 0 [0; 301]) (fun a => bindGen (choose (1, 9)) (fun b => returnGen (n, c, a, b))))).

Definition mk_source (nm : String.string) (x : nat * nat * nat * nat) : source :=
    let '(n, c, a, b) := x in
    mksource nm 100%N 1000000%N 0%N 0%N
             (mkstats 100%N (N.of_nat b * 1000000)%N (N.of_nat n) 0%N 0%N (N.of_nat c) []) (N.of_nat a).

Definition with_sources (f : list source -> list (String.string * list String.string) -> bool) :=
    forAll genSource (fun x => forAll genSource (fun y => forAll genChunks (fun cs =>
        f [mk_source "a" x; mk_source "b" y] cs))).

Definition known (n : String.string) : bool := String.eqb n "a" || String.eqb n "b".

(* assign_each_once, assign_only_holders, assign_covers, assign_breaker *)
Definition assign_ok (explore : bool) (lot : N) (srcs : list source) cs : bool :=
    let a := assign 3600%N explore (fun _ => lot) srcs cs in
    (length a =? length cs)
    && forallb (fun c => existsb (fun e => String.eqb (fst c) (fst (fst e))) a) cs
    && forallb (fun e =>
           let hs := snd (fst e) in
           match snd e with
           | None => negb (existsb known hs)
           | Some n =>
               existsb (String.eqb n) hs && known n
               && forallb (fun s =>
                      negb (String.eqb s.(src_name) n)
                      || match breaker s.(src_age_s) s.(src_stats) with
                         | Open => forallb (fun s' => negb (existsb (String.eqb s'.(src_name)) hs)
                                       || match breaker s'.(src_age_s) s'.(src_stats) with Closed => false | _ => true end) srcs
                         | _ => true
                         end) srcs
           end) a.

Definition prop_assign :=
    forAll (elems_ false [false; true]) (fun explore =>
    forAll (choose (0, 3)) (fun l =>
        with_sources (assign_ok explore (nth l [0; 49999; 50000; 3000000]%N 0%N)))).
QuickChick prop_assign.

(* fetch_complete: every chunk is fetched, or has failed on every known holder; bit i
   of the script says whether copy i succeeds *)
Definition works (script : list bool) (s k : String.string) : bool :=
    let i := match index 0 k "k1k2k3k4k5k6" with Some p => p | None => 0 end in
    nth (i + (if String.eqb s "a" then 0 else 1)) script false.

(* some runs ask a second sink as well: its results are added to those of the plan *)
Definition script_round (script : list bool) (second : bool) (_ : list hedge)
    (p : list (String.string * list String.string)) :=
    let result s k := mkfinal _ _ s k 1 (if works script s k then Copied else Failed 1%Z) in
    let planned := flat_map (fun sg => List.map (fun k => result (fst sg) k) (snd sg)) p in
    let extra := if second
                 then List.map (fun f => result (if String.eqb f.(f_sink) "a" then "b" else "a")%string f.(f_key)) planned
                 else [] in
    let fs := (planned ++ extra)%list in
    (fs, List.map (fun f => mkmeasurement f.(f_sink) f.(f_result) 1000%N 0%N) fs).

Definition prop_fetch :=
    forAll (elems_ false [false; true]) (fun second =>
    forAll (vectorOf 12 (elems_ false [false; true])) (fun script =>
        with_sources (fun srcs cs =>
            let fs := fst (fetch _ (fun s => s) (script_round script second) ["a"; "b"]%string 3600%N false
                                 (fun _ => 0%N) (S (weight cs)) srcs cs [] []) in
            forallb (fun c =>
                fetched _ fs (fst c)
                || forallb (fun n => negb (known n)
                       || existsb (fun f => String.eqb f.(f_key) (fst c) && String.eqb f.(f_sink) n
                                            && negb (is_ok f.(f_result))) fs) (snd c)) cs
            && forallb (fun f => negb (is_ok f.(f_result)) || works script f.(f_sink) f.(f_key)) fs))).
QuickChick prop_fetch.

(* backup_other: the second source is another holder of the chunk *)
Definition prop_backup :=
    with_sources (fun srcs cs =>
        let a := assign 3600%N false (fun _ => 0%N) srcs cs in
        forallb (fun e => match snd e with
            | None => true
            | Some n => match backup_of 3600%N srcs a (fst e) n with
                        | None => true
                        | Some m => negb (String.eqb m n) && existsb (String.eqb m) (snd (fst e)) && known m
                        end
            end) a).
QuickChick prop_backup.


(* a plan exists exactly for the weights the CLI accepts: one per sink, summing up to the chunks *)
Definition prop_valid_weights :=
    forAll genKeys (fun ks => forAll genWeights (fun ws => forAll (choose (0, 4)) (fun nsinks =>
        Bool.eqb (match plan (seq 0 nsinks) (Ns ws) ks with Some _ => true | None => false end)
                 ((length ws =? nsinks) && (length ks <=? sum ws))))).
QuickChick prop_valid_weights.

(* p95_measured, and: at least 95 % of the recent durations are not longer *)
Definition prop_p95 :=
    forAll (bindGen (choose (0, 20)) (fun n => vectorOf n (genSmallNat 9))) (fun ds =>
        match p95 (mkstats 0%N 0%N 0%N 0%N 0%N 0%N (Ns ds)) with
        | None => length ds <? 5
        | Some v => existsb (N.eqb v) (Ns ds)
                    && (95 * length ds <=? 100 * length (filter (fun d => (d <=? v)%N) (Ns ds)))
        end).
QuickChick prop_p95.

(** * Probe: answers and modes are generated as numbers *)

Definition answer {A : Set} (found other : A) (n : nat) : lookup A :=
    match n with 0 => Found found | 1 => Found other | 2 => Missing | _ => Unreachable 503%Z end.

Definition mode_of (n : nat) : probe_mode :=
    match n with 0 => ProbeExists | 1 => ProbeRange 3%N "h" | _ => ProbeFull "h" end.

(* probe_healthy, probe_damaged, probe_no_answer *)
Definition prop_probe :=
    forAll (choose (0, 3)) (fun s => forAll (choose (0, 3)) (fun d => forAll (choose (0, 2)) (fun m =>
        let size := answer chunk_size 10%N s in
        let data := answer "h"%string "x"%string d in
        match probe size (fun _ _ => data) (mode_of m) with
        | Healthy => (s =? 0) && ((m =? 0) || (d =? 0))
        | Damaged => (s =? 0) && negb (m =? 0) && (d =? 1)
        | WrongSize => s =? 1
        | Lost => (s =? 2) || ((s =? 0) && negb (m =? 0) && (d =? 2))
        | NoAnswer _ => (s =? 3) || ((s =? 0) && negb (m =? 0) && (d =? 3))
        end))).
QuickChick prop_probe.

(* not_at_risk_healthy and at_risk_not_healthy: a chunk is at risk iff no copy is healthy *)
Definition prop_at_risk :=
    forAll (vectorOf 4 (choose (0, 3))) (fun ns =>
        let results n := match n with 0 => [] | 1 => [Lost] | 2 => [Damaged; Healthy] | _ => [Healthy] end in
        let cs := combine ["k1"; "k2"; "k3"; "k4"]%string (List.map results ns) in
        forallb (fun e => Bool.eqb (existsb (String.eqb (fst e)) (at_risk cs))
                                   (negb (existsb is_healthy (snd e)))) cs).
QuickChick prop_at_risk.

(* holders_have_chunk, and all_answered *)
Definition prop_discovery :=
    forAll (vectorOf 6 (choose (0, 3))) (fun ns =>
        let at_ (s k : string) := (if String.eqb s "a" then 0 else 3)
                                  + (if String.eqb k "k1" then 0 else if String.eqb k "k2" then 1 else 2) in
        let size s k := answer chunk_size 10%N (nth (at_ s k) ns 0) in
        let a := ask _ size ["a"; "b"]%string ["k1"; "k2"; "k3"]%string in
        forallb (fun e => forallb (fun s =>
                    Bool.eqb (existsb (String.eqb s) (snd e)) (nth (at_ s (fst e)) ns 0 =? 0))
                    ["a"; "b"]%string) (holders _ (fun s => s) a)
        && Bool.eqb (all_answered _ a) (forallb (fun n => negb (n =? 3)) ns)).
QuickChick prop_discovery.

(** * Selection: a copy is (hashed, damaged, sampled, full, lot) as numbers *)

Definition genCopy : G (nat * nat * nat * nat * nat) :=
    bindGen (choose (0, 3)) (fun h => bindGen (choose (0, 3)) (fun d =>
    bindGen (genSmallNat 5) (fun s => bindGen (genSmallNat 5) (fun f =>
    bindGen (genSmallNat 1000) (fun l => returnGen (h, d, s, f, l)))))).

Definition candidates (cs : list (nat * nat * nat * nat * nat)) : list candidate :=
    List.map (fun ic => let '(i, (h, d, s, f, l)) := ic in
        mkcandidate (N.of_nat i) (negb (h =? 0)) (d =? 0) (N.of_nat s) (N.of_nat f) (N.of_nat l))
        (combine (seq 0 (length cs)) cs).

(* select_each_once, select_reads_hashed, select_damaged_full, select_all_full *)
Definition prop_select :=
    forAll (bindGen (choose (0, 30)) (fun n => vectorOf n genCopy)) (fun gs =>
    forAll (choose (0, 4)) (fun fp => forAll (choose (0, 4)) (fun rp =>
        let cs := candidates gs in
        let sel := select (N.of_nat fp * 250000) (N.of_nat rp * 250000) cs in
        (length sel =? length cs)
        && forallb (fun c => length (filter (fun cd => (c_id (fst cd) =? c_id c)%N) sel) =? 1) cs
        && forallb (fun cd =>
               let c := fst cd in
               match snd cd with
               | ByExists => negb (c_hashed c && (c_damaged c || (fp =? 4)))
               | ByRange => c_hashed c && negb (c_damaged c) && negb (fp =? 4)
               | ByFull => c_hashed c
               end) sel))).
QuickChick prop_select.

(** * Delay *)

Definition prop_delay :=
    forAll genPolicy (fun p => forAll (genSmallNat 30) (fun a =>
        (delay p a <=? max_delay_ms p)%N && (delay p a <=? delay p (S a))%N)).
QuickChick prop_delay.

(** * Schedule, in a fake world *)

(* the world: the clock in ms, and how often each (sink, key) was tried *)
Definition W := (N * list (nat * nat * nat))%type.

Fixpoint count (sk : nat * nat) (cs : list (nat * nat * nat)) : nat :=
    match cs with
    | [] => 0
    | (s, k, n) :: r => if (fst sk =? s) && (snd sk =? k) then n else count sk r
    end.

(* the result of attempt a (1-based) on (sink, key) *)
Definition scripted (script : list (list copy_result)) (sk : nat * nat) (a : nat) : copy_result :=
    nth (a - 1) (nth (fst sk * 16 + snd sk) script []) Copied.

(* every copy takes 1 ms *)
Definition fake_copy (script : list (list copy_result)) (w : W) (s : nat) (k : nat) : (W * copy_result) :=
    let a := S (count (s, k) (snd w)) in
    ((fst w + 1, (s, k, a) :: snd w)%N, scripted script (s, k) a).

Definition fake_now (w : W) : (W * N) := (w, fst w).
Definition fake_sleep (w : W) (due : N) : (W * N) := let t := N.max (fst w) due in ((t, snd w), t).

Definition fake_run (pol : retrypolicy) script p :=
    run_plan nat nat W (fun _ => pol) (fake_copy script) fake_now fake_sleep (0%N, []) p.

Definition genScript : G (list (list copy_result)) := vectorOf 64 (vectorOf 6 genResult).

Definition genPlan : G (list (nat * list nat)) :=
    bindGen genKeys (fun ks => bindGen genWeights (fun ws =>
        returnGen (match plan (seq 0 (length ws)) (Ns ws) ks with Some p => p | None => [] end))).

Definition with_run (f : retrypolicy -> list (list copy_result) -> list (nat * list nat) ->
                         list (final nat nat) -> list (event nat) -> bool) :=
    forAll genPolicy (fun pol => forAll genScript (fun script => forAll genPlan (fun p =>
        let '(_, fs, log) := fake_run pol script p in f pol script p fs log))).

(* run_length *)
Definition prop_run_length :=
    with_run (fun _ _ p fs _ => length fs =? sum (List.map (fun sg => length (snd sg)) p)).
QuickChick prop_run_length.

(* attempts_bounded *)
Definition prop_attempts_bounded :=
    with_run (fun pol _ _ fs _ => forallb (fun f => f.(f_attempts) <=? Nat.max 1 pol.(max_attempts)) fs).
QuickChick prop_attempts_bounded.

(* tried_at_least_once *)
Definition prop_tried_once :=
    with_run (fun _ _ _ fs _ => forallb (fun f => 1 <=? f.(f_attempts)) fs).
QuickChick prop_tried_once.

(* deadline_respected *)
Definition prop_deadline_respected :=
    with_run (fun pol _ _ _ log => forallb (fun v => (v.(v_start) <=? v.(v_first) + pol.(deadline_ms))%N) log).
QuickChick prop_deadline_respected.

(* no_retry_after_success, no_retry_permanent: every attempt before the last one was a Retry,
   and the last result is kept (a Retry that is given up on becomes Failed) *)
Definition is_retry r := match r with Retry _ => true | _ => false end.
Definition prop_no_retry :=
    with_run (fun _ script _ fs _ =>
        forallb (fun f =>
            let sk := (f.(f_sink), f.(f_key)) in
            forallb (fun a => is_retry (scripted script sk a)) (seq 1 (f.(f_attempts) - 1))
            && match f.(f_result) with
               | Copied | Present => (0 <? f.(f_attempts)) && negb (is_retry (scripted script sk f.(f_attempts)))
                                     && match scripted script sk f.(f_attempts), f.(f_result) with
                                        | Copied, Copied | Present, Present => true | _, _ => false end
               | Failed _ => true
               | Retry _ => false
               end) fs).
QuickChick prop_no_retry.

(* ok_plan_complete *)
Definition prop_ok_complete :=
    forAll genPolicy (fun pol => forAll genScript (fun script =>
    forAll genKeys (fun ks => forAll genWeights (fun ws =>
        match plan (seq 0 (length ws)) (Ns ws) ks with
        | None => true
        | Some p =>
            let '(_, fs, _) := fake_run pol script p in
            negb (distribution_ok nat nat fs)
            || forallb (fun k => existsb (fun f => (f.(f_key) =? k) && is_ok f.(f_result)) fs) ks
        end)))).
QuickChick prop_ok_complete.
