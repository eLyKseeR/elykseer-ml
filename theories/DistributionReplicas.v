(**
      e L y K s e e R
*)

(**
 How many sinks hold a chunk under the plan of Distribution.v.

 A file of its own so that nothing of it is extracted to OCaml: MakeML.v extracts
 whole modules, and nothing extracted depends on this one.
 *)

From Stdlib Require Import NArith Arith Lists.List Lia.

From LXR Require Import Utilities Distribution.

Import ListNotations.

Module Export DistributionReplicas.

Section Replicas.
Open Scope nat_scope.
Open Scope list_scope.
Variable A : Set.
Variable dec : forall x y : A, {x = y} + {x <> y}.

Definition copies (n S i : nat) : nat := S / n + (if Nat.ltb i (S mod n) then 1 else 0).

Definition holds (x : A) (g : list A) : bool := if List.in_dec dec x g then true else false.

Lemma count_firstn_nodup : forall (ks : list A) x i p,
    NoDup ks -> nth_error ks i = Some x -> count_occ dec (firstn p ks) x = if Nat.ltb i p then 1 else 0.
Proof.
    induction ks as [|y r IH]; intros x i p Hn Hi; [destruct i; discriminate|].
    inversion Hn as [|? ? Hy Hr]; subst.
    destruct p; [reflexivity|]. destruct i; simpl in Hi.
    - injection Hi as ->. simpl. destruct (dec x x); [|congruence].
      f_equal. apply count_occ_not_In. intro H; apply Hy.
      rewrite <- (firstn_skipn p r). apply in_or_app; auto.
    - simpl. destruct (dec y x) as [->|_]; [exfalso; apply Hy; eapply nth_error_In; eauto|].
      rewrite (IH x i p Hr Hi). reflexivity.
Qed.

Lemma copies_period : forall n p i, n <> 0 -> copies n (p + n) i = S (copies n p i).
Proof.
    intros n p i Hn. unfold copies.
    replace (p + n) with (p + 1 * n) by lia.
    rewrite Nat.div_add, Nat.Div0.mod_add by auto. lia.
Qed.

Lemma copies_small : forall n p i, p < n -> copies n p i = if Nat.ltb i p then 1 else 0.
Proof. intros. unfold copies. rewrite Nat.div_small, Nat.mod_small by auto. reflexivity. Qed.

Lemma copies_mono : forall n p q i, n <> 0 -> p <= q -> copies n p i <= copies n q i.
Proof.
    intros n p q i Hn H. unfold copies.
    pose proof (Nat.Div0.div_le_mono p q n H) as Hd.
    pose proof (Nat.div_mod p n Hn). pose proof (Nat.div_mod q n Hn).
    destruct (Nat.ltb_spec i (p mod n)), (Nat.ltb_spec i (q mod n)); try lia.
    destruct (Nat.eq_dec (p / n) (q / n)) as [E|E]; [rewrite E in *|]; nia.
Qed.

Lemma count_repeat : forall (ks : list A) x i m p,
    NoDup ks -> nth_error ks i = Some x -> p <= m * List.length ks ->
    count_occ dec (firstn p (List.concat (List.repeat ks m))) x = copies (List.length ks) p i.
Proof.
    intros ks x i m p Hn Hi.
    assert (Hil : i < List.length ks) by (apply nth_error_Some; congruence).
    revert p. induction m as [|m IH]; intros p Hp.
    - replace p with 0 by lia. rewrite copies_small by lia. reflexivity.
    - simpl List.repeat. simpl List.concat. rewrite firstn_app, count_occ_app.
      rewrite (count_firstn_nodup ks x i p Hn Hi).
      destruct (lt_dec p (List.length ks)) as [Hlt|Hge].
      + replace (p - List.length ks) with 0 by lia. rewrite copies_small by auto. simpl. lia.
      + rewrite IH by (simpl in Hp; lia).
        replace (copies (List.length ks) p i) with (copies (List.length ks) (p - List.length ks + List.length ks) i) by (f_equal; lia).
        rewrite copies_period by lia.
        destruct (Nat.ltb_spec i p); lia.
Qed.

(* a group is a window of at most n keys: it holds a key at most once *)
Lemma group_once : forall (ks : list A) x i m ws p g,
    NoDup ks -> nth_error ks i = Some x ->
    (forall w, List.In w ws -> w <= List.length ks) -> p + list_sum ws <= m * List.length ks ->
    List.In g (distribute_aux (drop_list p (List.concat (List.repeat ks m))) ws) -> count_occ dec g x <= 1.
Proof.
    intros ks x i m ws p g Hn Hi. revert p.
    assert (Hl : List.length ks <> 0) by (destruct ks; [destruct i; discriminate | discriminate]).
    induction ws as [|w ws IH]; intros p Hw Hs Hg; simpl in Hg; [contradiction|].
    simpl in Hs. destruct Hg as [<-|Hg].
    - assert (Hww : w <= List.length ks) by (apply Hw; left; auto).
      pose proof (take_list_add p w (List.concat (List.repeat ks m))) as E.
      apply (f_equal (fun l => count_occ dec l x)) in E.
      rewrite count_occ_app in E.
      rewrite (take_list_firstn (p + w)), (take_list_firstn p (List.concat (List.repeat ks m))) in E.
      rewrite !(count_repeat ks x i m) in E by (auto; lia).
      pose proof (copies_mono (List.length ks) (p + w) (p + List.length ks) i Hl) as M.
      rewrite copies_period in M by auto. lia.
    - apply (IH (p + w)).
      + intros; apply Hw; right; auto.
      + lia.
      + rewrite drop_drop in Hg. exact Hg.
Qed.

Lemma count_holders : forall x (gs : list (list A)),
    (forall g, List.In g gs -> count_occ dec g x <= 1) ->
    List.length (List.filter (holds x) gs) = count_occ dec (List.concat gs) x.
Proof.
    induction gs as [|g gs IH]; intros H; simpl; auto.
    rewrite count_occ_app, <- IH by (intros; apply H; right; auto).
    unfold holds at 1. pose proof (H g (or_introl eq_refl)).
    destruct (List.in_dec dec x g) as [Hin|Hin].
    - apply (count_occ_In dec) in Hin. simpl. lia.
    - apply (count_occ_not_In dec) in Hin. simpl. lia.
Qed.

Definition total_weight (n : nat) (ws : list N) : nat :=
    list_sum (List.map (fun w => Nat.min (N.to_nat w) n) ws).

Lemma total_weight_le : forall n ws, total_weight n ws <= List.length ws * n.
Proof. intros n ws; unfold total_weight; induction ws; simpl; lia. Qed.

(* the number of sinks that hold the i-th chunk *)
Theorem copies_exact : forall (ks : list A) ws x i,
    NoDup ks -> nth_error ks i = Some x ->
    List.length (List.filter (holds x) (distribute_by_weight ks ws))
    = copies (List.length ks) (total_weight (List.length ks) ws) i.
Proof.
    intros ks ws x i Hn Hi.
    pose proof (total_weight_le (List.length ks) ws) as Hs. unfold total_weight in *.
    unfold distribute_by_weight.
    set (c := List.map (fun w => Nat.min (N.to_nat w) (List.length ks)) ws) in *.
    (* distribute_by_weight repeats the keys once per clipped weight *)
    assert (Hc : list_sum c <= List.length c * List.length ks) by (unfold c at 2; rewrite length_map; exact Hs).
    rewrite count_holders.
    { rewrite distribute_aux_concat, take_list_firstn. apply count_repeat; auto. }
    intros g Hg. apply (group_once ks x i (List.length c) c 0 g); auto.
    - intros w H. apply in_map_iff in H. destruct H as [w' [<- _]]. lia.
    - destruct (List.concat (List.repeat ks (List.length c))); exact Hg.
Qed.

(* the replication guarantee: weights that add up to at least k times the number
   of chunks (each weight counts at most once per chunk, see total_weight) put
   every chunk x into at least k groups, one group per sink entry. So any k - 1
   sinks may be lost and every chunk is still planned for one of the others.
   NoDup: the chunk keys differ, which for real keys rests on SHA3.
   It says nothing about two sink entries that point to the same storage,
   nor whether the copies succeeded. *)
Theorem distribute_replicas : forall (ks : list A) ws x k,
    NoDup ks -> List.In x ks -> k * List.length ks <= total_weight (List.length ks) ws ->
    k <= List.length (List.filter (holds x) (distribute_by_weight ks ws)).
Proof.
    intros ks ws x k Hn Hx Hk. destruct (In_nth_error _ _ Hx) as [i Hi].
    rewrite (copies_exact ks ws x i Hn Hi). unfold copies.
    assert (Hl : List.length ks <> 0) by (destruct ks; [contradiction | discriminate]).
    assert (k <= total_weight (List.length ks) ws / List.length ks).
    { apply Nat.div_le_lower_bound; [exact Hl | lia]. }
    lia.
Qed.

(* 4 chunks, weights 4 2 2 add up to 2 * 4: the first sink holds all chunks, the
   other two half each, so every chunk is on 2 sinks *)
Example replicas_twice :
    let gs := distribute_by_weight [0; 1; 2; 3] [4; 2; 2]%N in
    gs = [[0; 1; 2; 3]; [0; 1]; [2; 3]]
    /\ List.map (fun x => List.length (List.filter (List.existsb (Nat.eqb x)) gs)) [0; 1; 2; 3]
       = [2; 2; 2; 2].
Proof. split; reflexivity. Qed.

(* weights 4 2 add up to 6: 6 / 4 = 1 copy of every chunk, and one more of the
   first 6 mod 4 = 2 chunks (copies_exact) *)
Example replicas_partly :
    let gs := distribute_by_weight [0; 1; 2; 3] [4; 2]%N in
    List.map (fun x => List.length (List.filter (List.existsb (Nat.eqb x)) gs)) [0; 1; 2; 3]
    = [2; 2; 1; 1].
Proof. reflexivity. Qed.

(* distribute_replicas for what is actually run: in an accepted plan, at least k
   of the (sink, keys) pairs hold chunk x.
   plan itself only checks that the weights reach every chunk once (valid_weights);
   the premise for k copies is not checked by it, nor by lxr_distribute.
   The pairs are counted by position: a sink listed twice counts twice. *)
Theorem plan_replicas : forall (T : Type) (sinks : list T) ws (ks : list A) p x k,
    plan sinks ws ks = Some p -> NoDup ks -> List.In x ks -> k * List.length ks <= total_weight (List.length ks) ws ->
    k <= List.length (List.filter (fun sg => holds x (snd sg)) p).
Proof.
    intros T sinks ws ks p x k H Hn Hx Hk.
    destruct (plan_lengths _ _ _ _ _ _ H) as [Hl [_ ->]].
    assert (E : forall (s : list T) (g : list (list A)), List.length s = List.length g ->
              List.length (List.filter (fun sg => holds x (snd sg)) (List.combine s g)) = List.length (List.filter (holds x) g)).
    { induction s as [|s0 s IH]; destruct g as [|g0 g]; simpl; intro L; try discriminate; auto.
      destruct (holds x g0); simpl; rewrite IH by lia; reflexivity. }
    rewrite E by auto. apply distribute_replicas; auto.
Qed.

(* sinks 10, 20, 30 and chunks 0 .. 3:
   weights 4 2 2 plan two copies of every chunk;
   weights 2 2 are accepted too, but plan only one copy: losing a sink loses chunks;
   weights 2 1 do not reach every chunk: no plan *)
Example plan_copies :
    plan [10; 20; 30] [4; 2; 2]%N [0; 1; 2; 3]
      = Some [(10, [0; 1; 2; 3]); (20, [0; 1]); (30, [2; 3])]
    /\ plan [10; 20] [2; 2]%N [0; 1; 2; 3] = Some [(10, [0; 1]); (20, [2; 3])]
    /\ plan [10; 20] [2; 1]%N [0; 1; 2; 3] = None.
Proof. repeat split. Qed.

End Replicas.

End DistributionReplicas.
