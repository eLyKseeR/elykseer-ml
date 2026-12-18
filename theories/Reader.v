(**
      e L y K s e e R
*)

From Stdlib Require Import Lists.List ZArith Lia Bool.Bool.

Import ListNotations.

Module Export ReaderRules.

(**
 Module: ReaderRules
 Description: the arithmetic of elykseer-utils/reader.ml, which reads byte ranges
 of backed up files block by block. A block is (position in the file, length).
 Coverage of a file by its blocks, the block that holds a position (binary search),
 the number of bytes a read returns, and the plan of a read: which ranges of which
 blocks are copied. Decrypting the assemblies and the cache stay in OCaml.
 (The module is not named Reader: the OCaml module of that name wraps it.)
 *)

Open Scope Z_scope.

(** * Coverage *)

(** the blocks, in the order of their positions, follow each other from [at] on *)
Fixpoint cover (at_ : Z) (l : list (Z * Z)) : option Z :=
  match l with
  | [] => Some at_
  | (p, n) :: t => if Z.eqb p at_ then cover (at_ + n) t else None
  end.

Definition positive_lengths (l : list (Z * Z)) : bool :=
  forallb (fun b => Z.ltb 0 (snd b)) l.

(** the blocks of a file of [size] bytes: no gap, no overlap, no empty block, and
    they end where the file ends *)
Definition covers (size : Z) (l : list (Z * Z)) : bool :=
  positive_lengths l &&
  match cover 0 l with Some e => Z.eqb e size | None => false end.

Fixpoint total (l : list (Z * Z)) : Z :=
  match l with [] => 0 | (_, n) :: t => n + total t end.

Lemma cover_total : forall l a e, cover a l = Some e -> e = a + total l.
Proof.
  induction l as [|[p n] t IH]; intros a e H; simpl in H.
  - injection H as <-. simpl. lia.
  - destruct (Z.eqb p a) eqn:E; [|discriminate]. apply IH in H. simpl. lia.
Qed.

(** blocks that cover a file add up to its size, and the first one starts at 0 *)
Theorem covers_total : forall size l, covers size l = true -> total l = size /\ forallb (fun b => 0 <? snd b) l = true.
Proof.
  intros size l H. unfold covers in H. apply andb_true_iff in H as [Hp H].
  destruct (cover 0 l) as [e|] eqn:Ec; [|discriminate]. apply Z.eqb_eq in H. subst e.
  apply cover_total in Ec. split; [lia|exact Hp].
Qed.

Lemma cover_head : forall p n t a e, cover a ((p, n) :: t) = Some e -> p = a /\ cover (a + n) t = Some e.
Proof.
  intros p n t a e H. simpl in H. destruct (Z.eqb p a) eqn:E; [|discriminate].
  apply Z.eqb_eq in E. auto.
Qed.

(** * How much a read returns *)

(** at most [len] bytes from [off], less only at the end of the file *)
Definition read_len (size off len : Z) : Z := Z.max 0 (Z.min len (size - off)).

Theorem read_len_spec : forall size off len,
    0 <= off -> 0 <= len -> off <= size ->
    read_len size off len = Z.min len (size - off) /\ 0 <= read_len size off len <= len
    /\ off + read_len size off len <= size.
Proof. intros. unfold read_len. repeat split; lia. Qed.

(** * The plan of a read *)

(** from the block list [bs] (the first block holds position [off + filled]): the
    ranges (start, count) that are copied, until [len] bytes are filled *)
Fixpoint plan (bs : list (Z * Z)) (off len filled : Z) : list (Z * Z) :=
  match bs with
  | [] => []
  | (p, n) :: t =>
      if Z.eqb filled len then []
      else
        let skip := off + filled - p in
        let k := Z.min (len - filled) (n - skip) in
        (p + skip, k) :: plan t off len (filled + k)
  end.

(** the ranges follow each other without gap from [cur] to [stop] *)
Inductive tiles : Z -> list (Z * Z) -> Z -> Prop :=
  | tiles_nil : forall e, tiles e [] e
  | tiles_cons : forall cur k t e, 0 < k -> tiles (cur + k) t e -> tiles cur ((cur, k) :: t) e.

Definition in_blocks (bs : list (Z * Z)) (r : Z * Z) : Prop :=
  exists p n, In (p, n) bs /\ p <= fst r /\ fst r + snd r <= p + n.

Lemma plan_ok : forall bs a e off len filled,
    cover a bs = Some e ->
    forallb (fun b => 0 <? snd b) bs = true ->
    0 <= filled <= len -> (filled = len \/ a <= off + filled) -> off + len <= e ->
    (forall n t, bs = (a, n) :: t -> filled < len -> off + filled < a + n) ->
    tiles (off + filled) (plan bs off len filled) (off + len) /\
    Forall (in_blocks bs) (plan bs off len filled).
Proof.
  induction bs as [|[p n] t IH]; intros a e off len filled Hc Hpos Hf Ha He Hfirst.
  - simpl. simpl in Hc. injection Hc as <-.
    destruct Ha as [->|Ha]; [split; constructor|].
    (* the blocks end at a, where the read ends *)
    assert (filled = len) by lia. subst filled. split; constructor.
  - apply cover_head in Hc as [-> Hc]. simpl in Hpos. apply andb_true_iff in Hpos as [Hn Hpos].
    apply Z.ltb_lt in Hn. simpl.
    destruct (Z.eqb filled len) eqn:Efl.
    + apply Z.eqb_eq in Efl. subst filled. split; constructor.
    + apply Z.eqb_neq in Efl.
      assert (Hlt : filled < len) by lia.
      destruct Ha as [Ha|Ha]; [lia|].
      pose proof (Hfirst n t eq_refl Hlt) as Hin.
      set (k := Z.min (len - filled) (n - (off + filled - a))).
      assert (Hk : 0 < k) by (subst k; lia).
      assert (Hkn : off + filled + k <= a + n) by (subst k; lia).
      assert (Hkl : filled + k <= len) by (subst k; lia).
      assert (Hrec : tiles (off + (filled + k)) (plan t off len (filled + k)) (off + len) /\
                     Forall (in_blocks t) (plan t off len (filled + k))).
      { refine (IH (a + n) e off len (filled + k) Hc Hpos _ _ _ _); [lia|subst k; lia|lia|].
        intros n' t' Ht' Hlt'. subst t. simpl in Hpos. apply andb_true_iff in Hpos as [Hn' _].
        apply Z.ltb_lt in Hn'. subst k. lia. }
      destruct Hrec as [Ht Hf2]. split.
      * replace (a + (off + filled - a)) with (off + filled) by lia.
        constructor; [exact Hk|]. replace (off + filled + k) with (off + (filled + k)) by lia. exact Ht.
      * constructor.
        -- exists a, n. split; [left; reflexivity|]. simpl. subst k. lia.
        -- eapply Forall_impl; [|exact Hf2]. intros r [a' [n' [Hin' Hr]]].
           exists a', n'. split; [right; exact Hin'|exact Hr].
Qed.

(** The plan of a read of [read_len size off len] bytes at [off], starting in the
    block that holds [off], is a slice of the file: ranges without gap from [off]
    to [off + read_len], each inside a block *)
Theorem plan_is_slice : forall bs size off len a,
    covers size bs = true ->
    0 <= off -> 0 <= len -> off < size ->
    (* [bs] is the list from the block that holds [off] on, which starts at [a] *)
    cover a bs = Some size -> a <= off ->
    (forall n t, bs = (a, n) :: t -> off < a + n) ->
    tiles off (plan bs off (read_len size off len) 0) (off + read_len size off len) /\
    Forall (in_blocks bs) (plan bs off (read_len size off len) 0).
Proof.
  intros bs size off len a Hcov Hoff Hlen Hsz Hc Ha Hfirst.
  apply covers_total in Hcov as [_ Hpos].
  pose proof (plan_ok bs a size off (read_len size off len) 0 Hc Hpos) as H.
  unfold read_len in *.
  replace (off + 0) with off in H by lia.
  apply H; try lia.
  intros n t Hbs Hlt. exact (Hfirst n t Hbs).
Qed.

(** * The block that holds a position *)

(** binary search in the positions of the blocks (the same as in reader.ml): the
    highest index whose position is not above [off], within [lo, hi] *)
Fixpoint search (pos : nat -> Z) (off : Z) (fuel lo hi : nat) : nat :=
  match fuel with
  | O => lo
  | S f =>
      if Nat.leb hi lo then lo
      else
        let mid := ((lo + hi + 1) / 2)%nat in
        if Z.leb (pos mid) off then search pos off f mid hi else search pos off f lo (mid - 1)
  end.

(** with enough fuel (the search of reader.ml ends because hi - lo shrinks): the
    result lies in [lo, hi], its position is not above [off], and the next one
    (if the result is not the last) is above it. So it is the block that holds
    [off] when the positions ascend and [off] is below the end of the last block *)
Theorem search_spec : forall pos off fuel lo hi,
    (lo <= hi)%nat -> (hi - lo <= fuel)%nat -> pos lo <= off ->
    let r := search pos off fuel lo hi in
    (lo <= r <= hi)%nat /\ pos r <= off /\ (r = hi \/ off < pos (S r)).
Proof.
  intros pos off fuel. induction fuel as [|f IH]; intros lo hi Hlh Hf Hp; cbv zeta; cbn [search].
  - assert (lo = hi) by lia. subst. repeat split; auto.
  - destruct (Nat.leb hi lo) eqn:E.
    + apply Nat.leb_le in E. assert (lo = hi) by lia. subst. repeat split; auto.
    + apply Nat.leb_gt in E.
      set (mid := ((lo + hi + 1) / 2)%nat).
      assert (Hm1 : (lo < mid)%nat) by (subst mid; apply Nat.div_le_lower_bound; lia).
      assert (Hm2 : (mid <= hi)%nat) by (subst mid; apply Nat.Div0.div_le_upper_bound; lia).
      destruct (Z.leb (pos mid) off) eqn:Em.
      * apply Z.leb_le in Em. destruct (IH mid hi Hm2 ltac:(lia) Em) as (H1 & H2 & H3).
        split; [lia|exact (conj H2 H3)].
      * apply Z.leb_gt in Em. destruct (IH lo (mid - 1)%nat ltac:(lia) ltac:(lia) Hp) as (H1 & H2 & H3).
        split; [lia|split; [exact H2|]].
        destruct H3 as [H3|H3]; [right; replace (S (search pos off f lo (mid - 1))) with mid by lia; exact Em|right; exact H3].
Qed.

End ReaderRules.
