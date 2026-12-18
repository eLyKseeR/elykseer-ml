(**
      e L y K s e e R
*)

From Stdlib Require Import Strings.String Lists.List Bool.Bool ZArith Lia.
From Stdlib Require Import Sorting.Permutation Sorting.Sorted.

Import ListNotations.

Module Export RelchunksRules.

(**
 Module: RelchunksRules
 Description: the decisions of elykseer-utils/relchunks.ml that depend on data
 alone: merging the record of an assembly with a fresh description of its
 chunks, and the bookkeeping of challenges. Reading and writing the relation
 and the hashing of chunk files stay in OCaml, which converts its records to
 these and back.
 (The module is not named Relchunks: the OCaml module of that name wraps it.)
 *)

Open Scope string_scope.

Record copy : Set := mkcopy { csink : string; cstored : string }.

Record challenge : Set := mkchallenge { cnumber : Z; cexpected : string }.

Record chunk : Set := mkchunk
  { ccid : Z
  ; ckey : string
  ; csha3 : string                (* of the encrypted chunk; "" if unknown *)
  ; csegments : list string
  ; ccopies : list copy
  ; clast : Z                     (* the highest number ever made; 0: none *)
  ; cchallenges : list challenge  (* the unused ones *)
  }.

(** * Merging *)

Definition has_sink (s : string) (l : list copy) : bool :=
  existsb (fun d => String.eqb (csink d) s) l.

(** [merge_chunk o f]: [o] is the old entry, [f] the fresh one. Copies add up; the
    first hashes and segments are kept; hashes that are both known and differ are
    a conflict ([None]) *)
Definition merge_chunk (o f : chunk) : option chunk :=
  let ho := csha3 o in
  let hf := csha3 f in
  if negb (String.eqb ho "") && negb (String.eqb hf "") && negb (String.eqb ho hf) then None
  else
    let hs := if String.eqb ho "" then (hf, csegments f) else (ho, csegments o) in
    let added := filter (fun c => negb (has_sink (csink c) (ccopies o))) (ccopies f) in
    Some {| ccid := ccid o; ckey := ckey o; csha3 := fst hs; csegments := snd hs
          ; ccopies := ccopies o ++ added; clast := clast o; cchallenges := cchallenges o |}.

Definition find_key (k : string) (l : list chunk) : option chunk :=
  find (fun o => String.eqb (ckey o) k) l.

Definition merge_step (old : list chunk) (st : list chunk * list string) (f : chunk)
    : list chunk * list string :=
  match find_key (ckey f) old with
  | None => (f :: fst st, snd st)
  | Some o =>
      match merge_chunk o f with
      | Some c => (c :: fst st, snd st)
      | None => (o :: fst st, ckey o :: snd st)
      end
  end.

(** insertion sort by [cid]: stable, a chunk that comes later stays behind one with
    the same [cid]; a record has at most 256 chunks *)
Fixpoint insert_cid (c : chunk) (l : list chunk) : list chunk :=
  match l with
  | [] => [c]
  | h :: t => if Z.ltb (ccid c) (ccid h) then c :: l else h :: insert_cid c t
  end.

Definition sort_cid (l : list chunk) : list chunk :=
  fold_left (fun acc c => insert_cid c acc) l [].

(** [merge old fresh]: the chunks, sorted by cid, and the keys of the chunks
    whose hashes conflict (they keep their old entry) *)
Definition merge (old fresh : list chunk) : list chunk * list string :=
  let st := fold_left (merge_step old) fresh ([], []) in
  let kept := filter (fun o => negb (existsb (fun f => String.eqb (ckey f) (ckey o)) fresh)) old in
  (sort_cid (kept ++ fst st), rev (snd st)).

Theorem merge_chunk_conflict : forall o f,
    merge_chunk o f = None <->
    csha3 o <> "" /\ csha3 f <> "" /\ csha3 o <> csha3 f.
Proof.
  intros o f. unfold merge_chunk.
  destruct (String.eqb (csha3 o) "") eqn:E1; destruct (String.eqb (csha3 f) "") eqn:E2;
    destruct (String.eqb (csha3 o) (csha3 f)) eqn:E3; simpl;
    rewrite ?String.eqb_eq, ?String.eqb_neq in *; split; intros H; try discriminate; try tauto;
    destruct H as [H1 [H2 H3]]; congruence.
Qed.

(** the first hashes and segments are kept; if there were none, the fresh ones are taken *)
Theorem merge_chunk_first : forall o f c,
    merge_chunk o f = Some c ->
    (csha3 o <> "" -> csha3 c = csha3 o /\ csegments c = csegments o) /\
    (csha3 o = "" -> csha3 c = csha3 f /\ csegments c = csegments f).
Proof.
  intros o f c H. unfold merge_chunk in H.
  destruct (negb (String.eqb (csha3 o) "") && negb (String.eqb (csha3 f) "")
            && negb (String.eqb (csha3 o) (csha3 f))); [discriminate|].
  injection H as <-. simpl. split; intros Hs.
  - apply String.eqb_neq in Hs. rewrite Hs. auto.
  - rewrite Hs. rewrite String.eqb_refl. auto.
Qed.

Lemma has_sink_spec : forall s l, has_sink s l = true <-> exists d, In d l /\ csink d = s.
Proof.
  intros s l. unfold has_sink. rewrite existsb_exists. split; intros [d [Hd H]]; exists d; split; auto;
    [apply String.eqb_eq in H; exact H|apply String.eqb_eq; exact H].
Qed.

(** no copy is lost: the sinks of both entries are in the merged one *)
Theorem merge_chunk_copies : forall o f c s,
    merge_chunk o f = Some c ->
    (has_sink s (ccopies o) = true \/ has_sink s (ccopies f) = true) ->
    has_sink s (ccopies c) = true.
Proof.
  intros o f c s H Hs. unfold merge_chunk in H.
  destruct (negb (String.eqb (csha3 o) "") && negb (String.eqb (csha3 f) "")
            && negb (String.eqb (csha3 o) (csha3 f))); [discriminate|].
  injection H as <-. simpl. apply has_sink_spec.
  destruct (has_sink s (ccopies o)) eqn:Ho.
  - apply has_sink_spec in Ho as [d [Hd Hds]]. exists d. split; [apply in_or_app; left; exact Hd|exact Hds].
  - destruct Hs as [Hs|Hs]; [congruence|].
    apply has_sink_spec in Hs as [d [Hd Hds]]. exists d. split; [|exact Hds].
    apply in_or_app. right. apply filter_In. split; [exact Hd|].
    rewrite Hds, Ho. reflexivity.
Qed.

Lemma insert_cid_perm : forall c l, Permutation (insert_cid c l) (c :: l).
Proof.
  intros c l. induction l as [|h t IH]; simpl; [reflexivity|].
  destruct (Z.ltb (ccid c) (ccid h)); [reflexivity|].
  rewrite IH. apply perm_swap.
Qed.

Lemma sort_cid_perm_gen : forall l acc, Permutation (fold_left (fun a c => insert_cid c a) l acc) (l ++ acc).
Proof.
  induction l as [|x l IH]; intros acc; simpl; [reflexivity|].
  rewrite IH, (insert_cid_perm x acc). symmetry. apply Permutation_middle.
Qed.

Theorem sort_cid_perm : forall l, Permutation (sort_cid l) l.
Proof. intros l. unfold sort_cid. rewrite sort_cid_perm_gen. rewrite app_nil_r. reflexivity. Qed.

Definition cid_le (a b : chunk) : Prop := (ccid a <= ccid b)%Z.

Lemma insert_cid_sorted : forall c l,
    StronglySorted cid_le l -> StronglySorted cid_le (insert_cid c l).
Proof.
  intros c l H. induction H as [|h t Hs IH Hf]; simpl.
  - constructor; constructor.
  - destruct (Z.ltb (ccid c) (ccid h)) eqn:E.
    + apply Z.ltb_lt in E. constructor; [constructor; assumption|].
      constructor; [unfold cid_le; lia|].
      eapply Forall_impl; [|exact Hf]. intros w Hw. unfold cid_le in *. lia.
    + apply Z.ltb_ge in E. constructor; [exact IH|].
      apply Forall_forall. intros w Hw.
      apply (Permutation_in _ (insert_cid_perm c t)) in Hw. destruct Hw as [<-|Hw].
      * unfold cid_le. lia.
      * rewrite Forall_forall in Hf. exact (Hf w Hw).
Qed.

Lemma sort_cid_sorted_gen : forall l acc,
    StronglySorted cid_le acc -> StronglySorted cid_le (fold_left (fun a c => insert_cid c a) l acc).
Proof.
  induction l as [|x l IH]; intros acc H; simpl; [exact H|].
  apply IH, insert_cid_sorted, H.
Qed.

(** the result is sorted by cid *)
Theorem sort_cid_sorted : forall l, StronglySorted cid_le (sort_cid l).
Proof. intros l. apply sort_cid_sorted_gen. constructor. Qed.

Theorem merge_sorted : forall old fresh, StronglySorted cid_le (fst (merge old fresh)).
Proof. intros. apply sort_cid_sorted. Qed.

(** the keys of the result: those of the old chunks that are not in the fresh
    record, and those of the fresh ones; so they stay unique if they were *)
Lemma merge_step_key : forall old st f,
    map ckey (fst (merge_step old st f)) = ckey f :: map ckey (fst st).
Proof.
  intros old st f. unfold merge_step. destruct (find_key (ckey f) old) as [o|] eqn:Ef; [|reflexivity].
  unfold find_key in Ef. apply find_some in Ef as [_ Hk]. apply String.eqb_eq in Hk.
  destruct (merge_chunk o f) as [c|] eqn:Em; simpl.
  - unfold merge_chunk in Em.
    destruct (negb (String.eqb (csha3 o) "") && negb (String.eqb (csha3 f) "")
              && negb (String.eqb (csha3 o) (csha3 f))); [discriminate|].
    injection Em as <-. simpl. congruence.
  - congruence.
Qed.

Lemma merge_step_keys : forall old fresh st,
    map ckey (fst (fold_left (merge_step old) fresh st))
    = (rev (map ckey fresh) ++ map ckey (fst st))%list.
Proof.
  intros old fresh. induction fresh as [|f t IH]; intros st; simpl; [reflexivity|].
  rewrite IH, merge_step_key. simpl. rewrite <- app_assoc. reflexivity.
Qed.

Lemma nodup_map_filter : forall (A B : Type) (f : A -> B) (p : A -> bool) (l : list A),
    NoDup (map f l) -> NoDup (map f (filter p l)).
Proof.
  intros A B f p. induction l as [|x t IH]; intros H; simpl; [constructor|].
  inversion H as [|? ? Hx Ht]; subst.
  destruct (p x); simpl.
  - constructor; [|apply IH, Ht].
    intro Hin. apply Hx. apply in_map_iff in Hin as [y [Hy Hyin]].
    apply filter_In in Hyin as [Hyin _]. apply in_map_iff. exists y. auto.
  - apply IH, Ht.
Qed.

Theorem merge_keys_nodup : forall old fresh,
    NoDup (map ckey old) -> NoDup (map ckey fresh) ->
    NoDup (map ckey (fst (merge old fresh))).
Proof.
  intros old fresh Ho Hf. unfold merge. simpl.
  apply (Permutation_NoDup (Permutation_map ckey (Permutation_sym (sort_cid_perm _)))).
  rewrite map_app, merge_step_keys. simpl. rewrite app_nil_r.
  apply NoDup_app.
  - apply nodup_map_filter, Ho.
  - apply (Permutation_NoDup (Permutation_rev _)), Hf.
  - intros k Hk Hk'. apply in_map_iff in Hk as [o [<- Ho']].
    apply filter_In in Ho' as [_ Hp]. apply negb_true_iff in Hp.
    apply in_rev in Hk'. apply in_map_iff in Hk' as [f [Hfk Hfin]].
    assert (existsb (fun f0 => String.eqb (ckey f0) (ckey o)) fresh = true).
    { apply existsb_exists. exists f. split; [exact Hfin|]. rewrite Hfk. apply String.eqb_refl. }
    congruence.
Qed.

(** what one fresh chunk becomes, and whether it conflicts *)
Definition step_result (old : list chunk) (f : chunk) : chunk :=
  match find_key (ckey f) old with
  | None => f
  | Some o => match merge_chunk o f with Some c => c | None => o end
  end.

Definition step_conflict (old : list chunk) (f : chunk) : list string :=
  match find_key (ckey f) old with
  | None => []
  | Some o => match merge_chunk o f with Some _ => [] | None => [ckey o] end
  end.

Lemma merge_step_eq : forall old st f,
    merge_step old st f = (step_result old f :: fst st, (step_conflict old f ++ snd st)%list).
Proof.
  intros old st f. unfold merge_step, step_result, step_conflict.
  destruct (find_key (ckey f) old) as [o|]; [destruct (merge_chunk o f)|]; destruct st; reflexivity.
Qed.

Lemma step_conflict_rev : forall old f, rev (step_conflict old f) = step_conflict old f.
Proof.
  intros old f. unfold step_conflict.
  destruct (find_key (ckey f) old); [destruct (merge_chunk _ f)|]; reflexivity.
Qed.

Lemma merge_fold : forall old fresh st,
    fold_left (merge_step old) fresh st
    = ((rev (map (step_result old) fresh) ++ fst st)%list,
       (rev (flat_map (step_conflict old) fresh) ++ snd st)%list).
Proof.
  intros old fresh. induction fresh as [|f t IH]; intros st; simpl.
  - destruct st; reflexivity.
  - rewrite IH, merge_step_eq. simpl. rewrite !rev_app_distr, step_conflict_rev. simpl.
    rewrite <- !app_assoc. simpl. reflexivity.
Qed.

Lemma merge_eq : forall old fresh,
    merge old fresh =
    (sort_cid ((filter (fun o => negb (existsb (fun f => String.eqb (ckey f) (ckey o)) fresh)) old
                ++ rev (map (step_result old) fresh))%list),
     flat_map (step_conflict old) fresh).
Proof.
  intros old fresh. unfold merge. rewrite merge_fold. simpl. rewrite !app_nil_r, rev_involutive. reflexivity.
Qed.

(** a conflict is reported only for a key whose old and fresh hashes are known and differ *)
Theorem merge_conflicts : forall old fresh k,
    In k (snd (merge old fresh)) ->
    exists o f, In o old /\ In f fresh /\ ckey o = k /\ ckey f = k /\
                csha3 o <> "" /\ csha3 f <> "" /\ csha3 o <> csha3 f.
Proof.
  intros old fresh k H. rewrite merge_eq in H. simpl in H.
  apply in_flat_map in H as [f [Hf Hk]].
  unfold step_conflict in Hk.
  destruct (find_key (ckey f) old) as [o|] eqn:Eo; [|destruct Hk].
  destruct (merge_chunk o f) eqn:Em; [destruct Hk|].
  destruct Hk as [<-|[]]. unfold find_key in Eo. apply find_some in Eo as [Ho Hk].
  apply String.eqb_eq in Hk. apply merge_chunk_conflict in Em as [H1 [H2 H3]].
  exists o, f. repeat split; auto.
Qed.

Lemma find_key_self : forall r f,
    NoDup (map ckey r) -> In f r -> find_key (ckey f) r = Some f.
Proof.
  induction r as [|x t IH]; intros f Hn Hin; [destruct Hin|].
  inversion Hn as [|? ? Hx Ht]; subst. unfold find_key. simpl.
  destruct (String.eqb (ckey x) (ckey f)) eqn:E.
  - apply String.eqb_eq in E. destruct Hin as [->|Hin]; [reflexivity|].
    exfalso. apply Hx. rewrite E. apply in_map_iff. exists f. auto.
  - destruct Hin as [->|Hin]; [rewrite String.eqb_refl in E; discriminate|].
    exact (IH f Ht Hin).
Qed.

Lemma filter_known_sinks : forall cp l,
    (forall c, In c l -> has_sink (csink c) cp = true) ->
    filter (fun c => negb (has_sink (csink c) cp)) l = [].
Proof.
  intros cp. induction l as [|c t IH]; intros H; [reflexivity|]. simpl.
  rewrite (H c (or_introl eq_refl)). simpl. apply IH. intros d Hd. apply H. right. exact Hd.
Qed.

Lemma merge_chunk_self : forall f, merge_chunk f f = Some f.
Proof.
  intros [a b h sg cp l ch]. unfold merge_chunk. simpl.
  rewrite String.eqb_refl, andb_false_r.
  rewrite (filter_known_sinks cp cp)
    by (intros c Hc; apply has_sink_spec; exists c; split; [exact Hc|reflexivity]).
  rewrite app_nil_r. destruct (String.eqb h ""); reflexivity.
Qed.

(** [r] merged with itself changes nothing: if its chunks are sorted by cid and have different keys *)
Lemma sort_cid_rev : forall r acc,
    StronglySorted (fun a b => (ccid a < ccid b)%Z) (r ++ acc) ->
    fold_left (fun a c => insert_cid c a) (rev r) acc = (r ++ acc)%list.
Proof.
  induction r as [|x r IH]; intros acc H; [reflexivity|].
  simpl. rewrite fold_left_app. simpl.
  inversion H as [|? ? Hs Hf]; subst.
  rewrite (IH acc Hs).
  destruct ((r ++ acc)%list) as [|h t] eqn:E; [reflexivity|].
  inversion Hf as [|? ? Hxh]; subst. simpl. rewrite (proj2 (Z.ltb_lt _ _) Hxh). reflexivity.
Qed.

Lemma filter_all_false : forall (A : Type) (p : A -> bool) l,
    (forall x, In x l -> p x = false) -> filter p l = [].
Proof.
  intros A p. induction l as [|x t IH]; intros H; [reflexivity|]. simpl.
  rewrite (H x (or_introl eq_refl)). apply IH. intros y Hy. apply H. right. exact Hy.
Qed.

Theorem merge_idempotent : forall r,
    StronglySorted (fun a b => (ccid a < ccid b)%Z) r -> NoDup (map ckey r) ->
    merge r r = (r, []).
Proof.
  intros r Hs Hn. rewrite merge_eq.
  assert (Hres : forall f, In f r -> step_result r f = f).
  { intros f Hf. unfold step_result. rewrite (find_key_self r f Hn Hf), merge_chunk_self. reflexivity. }
  assert (Hconf : forall f, In f r -> step_conflict r f = []).
  { intros f Hf. unfold step_conflict. rewrite (find_key_self r f Hn Hf), merge_chunk_self. reflexivity. }
  rewrite (filter_all_false _ _ r).
  - rewrite (map_ext_in _ id r Hres), map_id. simpl.
    assert (Hc : flat_map (step_conflict r) r = []).
    { assert (Hall : forall l, (forall f, In f l -> step_conflict r f = []) -> flat_map (step_conflict r) l = []).
      { induction l as [|x t IH]; [reflexivity|]. intros H. simpl.
        rewrite (H x (or_introl eq_refl)). apply IH. intros f Hf. apply H. right. exact Hf. }
      apply Hall, Hconf. }
    rewrite Hc. unfold sort_cid. rewrite (sort_cid_rev r []).
    + rewrite app_nil_r. reflexivity.
    + rewrite app_nil_r. exact Hs.
  - intros o Ho. apply negb_false_iff. apply existsb_exists. exists o. split; [exact Ho|apply String.eqb_refl].
Qed.

(** no copy is lost in a merge: the sinks of the old chunks (their keys are different)
    stay with their chunk, and so do those of fresh chunks without a conflict *)
Theorem merge_keeps_sinks_old : forall old fresh o s,
    NoDup (map ckey old) -> In o old -> has_sink s (ccopies o) = true ->
    exists c, In c (fst (merge old fresh)) /\ ckey c = ckey o /\ has_sink s (ccopies c) = true.
Proof.
  intros old fresh o s Hn Ho Hs. rewrite merge_eq. simpl.
  destruct (existsb (fun f => String.eqb (ckey f) (ckey o)) fresh) eqn:Ex.
  - apply existsb_exists in Ex as [f [Hf Hk]]. apply String.eqb_eq in Hk.
    exists (step_result old f). unfold step_result. rewrite Hk, (find_key_self old o Hn Ho).
    destruct (merge_chunk o f) as [c|] eqn:Em.
    + assert (Hk' : ckey c = ckey o).
      { unfold merge_chunk in Em.
        destruct (negb (String.eqb (csha3 o) "") && negb (String.eqb (csha3 f) "")
                  && negb (String.eqb (csha3 o) (csha3 f))); [discriminate|].
        injection Em as <-. reflexivity. }
      split; [|split; [exact Hk'|]].
      * apply (Permutation_in _ (Permutation_sym (sort_cid_perm _))). apply in_or_app. right.
        apply (proj1 (in_rev _ _)). apply in_map_iff. exists f. split; [unfold step_result; rewrite Hk, (find_key_self old o Hn Ho), Em; reflexivity|exact Hf].
      * apply (merge_chunk_copies o f c s Em). left. exact Hs.
    + split; [|split; [reflexivity|exact Hs]].
      apply (Permutation_in _ (Permutation_sym (sort_cid_perm _))). apply in_or_app. right.
      apply (proj1 (in_rev _ _)). apply in_map_iff. exists f. split; [unfold step_result; rewrite Hk, (find_key_self old o Hn Ho), Em; reflexivity|exact Hf].
  - exists o. split; [|split; [reflexivity|exact Hs]].
    apply (Permutation_in _ (Permutation_sym (sort_cid_perm _))). apply in_or_app. left.
    apply filter_In. split; [exact Ho|]. rewrite Ex. reflexivity.
Qed.

Theorem merge_keeps_sinks_fresh : forall old fresh f s,
    NoDup (map ckey old) -> In f fresh -> ~ In (ckey f) (snd (merge old fresh)) ->
    has_sink s (ccopies f) = true ->
    exists c, In c (fst (merge old fresh)) /\ ckey c = ckey f /\ has_sink s (ccopies c) = true.
Proof.
  intros old fresh f s Hn Hf Hnc Hs.
  assert (Hnc' : ~ In (ckey f) (flat_map (step_conflict old) fresh))
    by (rewrite merge_eq in Hnc; exact Hnc).
  exists (step_result old f).
  assert (Hin : In (step_result old f) (fst (merge old fresh))).
  { rewrite merge_eq. simpl. apply (Permutation_in _ (Permutation_sym (sort_cid_perm _))).
    apply in_or_app. right. apply (proj1 (in_rev _ _)). apply in_map_iff. exists f. auto. }
  refine (conj Hin _).
  unfold step_result.
  destruct (find_key (ckey f) old) as [o|] eqn:Eo; [|split; [reflexivity|exact Hs]].
  pose proof Eo as Eo0. unfold find_key in Eo. apply find_some in Eo as [_ Hk]. apply String.eqb_eq in Hk.
  destruct (merge_chunk o f) as [c|] eqn:Em.
  - split.
    + unfold merge_chunk in Em.
      destruct (negb (String.eqb (csha3 o) "") && negb (String.eqb (csha3 f) "")
                && negb (String.eqb (csha3 o) (csha3 f))); [discriminate|].
      injection Em as <-. simpl. exact Hk.
    + exact (merge_chunk_copies o f c s Em (or_intror Hs)).
  - exfalso. apply Hnc'. apply in_flat_map. exists f. split; [exact Hf|].
    unfold step_conflict. rewrite Eo0, Em. left. exact Hk.
Qed.

(** * Challenges *)

(** takes the first unused challenge of the first chunk with the key out of the
    record (nothing if that chunk has none); other chunks are not touched, even if a
    key were used twice *)
Fixpoint take_challenge (key : string) (l : list chunk) : option (challenge * list chunk) :=
  match l with
  | [] => None
  | c :: t =>
      if String.eqb (ckey c) key then
        match cchallenges c with
        | first :: rest =>
            Some (first, {| ccid := ccid c; ckey := ckey c; csha3 := csha3 c; csegments := csegments c
                          ; ccopies := ccopies c; clast := clast c; cchallenges := rest |} :: t)
        | [] => None
        end
      else
        match take_challenge key t with
        | Some (ch, t') => Some (ch, c :: t')
        | None => None
        end
  end.

(** exactly one challenge of exactly that chunk is gone, and the rest is as it was *)
Theorem take_challenge_spec : forall key l ch l',
    take_challenge key l = Some (ch, l') ->
    exists pre c rest post,
      l = (pre ++ c :: post)%list /\ (forall d, In d pre -> ckey d <> key) /\
      ckey c = key /\ cchallenges c = ch :: rest /\
      l' = (pre ++ {| ccid := ccid c; ckey := ckey c; csha3 := csha3 c; csegments := csegments c
                    ; ccopies := ccopies c; clast := clast c; cchallenges := rest |} :: post)%list.
Proof.
  intros key. induction l as [|c t IH]; intros ch l' H; [discriminate|]. simpl in H.
  destruct (String.eqb (ckey c) key) eqn:E.
  - apply String.eqb_eq in E. destruct (cchallenges c) as [|first rest] eqn:Ec; [discriminate|].
    injection H as <- <-. exists [], c, rest, t. simpl.
    refine (conj eq_refl (conj _ (conj E (conj Ec eq_refl)))). intros d Hd. destruct Hd.
  - destruct (take_challenge key t) as [[ch' t']|] eqn:Et; [|discriminate].
    injection H as <- <-. destruct (IH ch' t' eq_refl) as (pre & c' & rest & post & H1 & H2 & H3 & H4 & H5).
    exists (c :: pre), c', rest, post. simpl. subst. repeat split; auto.
    intros d [<-|Hd]; [apply String.eqb_neq in E; exact E|apply H2, Hd].
Qed.

(** a challenge that is taken was in the record, and is not given out twice *)
Corollary take_challenge_was_unused : forall key l ch l',
    take_challenge key l = Some (ch, l') ->
    exists c, In c l /\ ckey c = key /\ In ch (cchallenges c).
Proof.
  intros key l ch l' H. destruct (take_challenge_spec key l ch l' H) as (pre & c & rest & post & H1 & _ & H3 & H4 & _).
  exists c. subst l. split; [apply in_or_app; right; left; reflexivity|]. split; [exact H3|]. rewrite H4. left. reflexivity.
Qed.

(** the unused challenges that are made: appended, and the highest number ever made grows *)
Definition extend_challenges (c : chunk) (made : list challenge) : chunk :=
  {| ccid := ccid c; ckey := ckey c; csha3 := csha3 c; csegments := csegments c
   ; ccopies := ccopies c
   ; clast := fold_left (fun m x => Z.max m (cnumber x)) made (clast c)
   ; cchallenges := (cchallenges c ++ made)%list |}.

Lemma fold_max_ge : forall made m, (m <= fold_left (fun m x => Z.max m (cnumber x)) made m)%Z.
Proof.
  induction made as [|x t IH]; intros m; simpl; [lia|].
  eapply Z.le_trans; [|apply IH]. lia.
Qed.

Lemma fold_max_ge_in : forall made m x, In x made ->
    (cnumber x <= fold_left (fun m x => Z.max m (cnumber x)) made m)%Z.
Proof.
  induction made as [|y t IH]; intros m x Hx; [destruct Hx|]. simpl.
  destruct Hx as [<-|Hx].
  - eapply Z.le_trans; [|apply fold_max_ge]. lia.
  - apply IH, Hx.
Qed.

Theorem extend_challenges_last : forall c made,
    (clast c <= clast (extend_challenges c made))%Z /\
    (forall x, In x made -> (cnumber x <= clast (extend_challenges c made))%Z).
Proof.
  intros c made. split; [apply fold_max_ge|]. intros x Hx. apply fold_max_ge_in, Hx.
Qed.

(** the names of the sinks that hold the chunk [key] *)
Definition sinks_of (key : string) (l : list chunk) : list string :=
  flat_map (fun c => if String.eqb (ckey c) key then map csink (ccopies c) else []) l.

Theorem sinks_of_spec : forall key l s,
    In s (sinks_of key l) <-> exists c, In c l /\ ckey c = key /\ has_sink s (ccopies c) = true.
Proof.
  intros key l s. unfold sinks_of. rewrite in_flat_map. split.
  - intros [c [Hc H]]. destruct (String.eqb (ckey c) key) eqn:E; [|destruct H].
    apply String.eqb_eq in E. exists c. repeat split; auto.
    apply has_sink_spec. apply in_map_iff in H as [d [Hd Hdin]]. exists d. auto.
  - intros [c [Hc [E H]]]. exists c. split; [exact Hc|]. rewrite (proj2 (String.eqb_eq _ _) E).
    apply has_sink_spec in H as [d [Hd Hds]]. apply in_map_iff. exists d. auto.
Qed.

End RelchunksRules.
