(**
      e L y K s e e R
*)

From Stdlib Require Import Strings.String Strings.Ascii Lists.List Bool.Bool.
Import ListNotations.

Module Export Paths.

(**
 Module: Paths
 Description: path names as lists of components, split at '/'.
 Replaces elykseer-utils/pathutils.ml and the path half of
 elykseer-utils/reldirs.ml (norm, split). The OCaml modules are wrappers.

 A path is a string. Its components are what lies between '/' characters.
 [restore_relpath] turns a file name that is given for a restore into a relative
 path (like tar: empty and "." components are dropped, ".." is rejected).
 [is_below] is the lexical test that a path lies below a directory.
 *)

Open Scope string_scope.

(** * Splitting at '/' *)

Fixpoint contains (c : ascii) (s : string) : bool :=
  match s with
  | EmptyString => false
  | String c' s' => Ascii.eqb c' c || contains c s'
  end.

(** "a//b" is ["a"; ""; "b"]; "" is [""]; "/" is [""; ""] *)
Fixpoint split (s : string) : list string :=
  match s with
  | EmptyString => [EmptyString]
  | String c s' =>
      let r := split s' in
      if Ascii.eqb c "/"%char then EmptyString :: r
      else match r with
           | h :: t => String c h :: t
           | [] => [String c EmptyString]
           end
  end.

Definition join (l : list string) : string := String.concat "/" l.

Lemma split_not_nil : forall s, split s <> [].
Proof.
  induction s as [|c s IH]; simpl; [discriminate|].
  destruct (Ascii.eqb c "/"%char); [discriminate|].
  destruct (split s); discriminate.
Qed.

Lemma join_cons : forall x l, l <> [] -> join (x :: l) = x ++ "/" ++ join l.
Proof. unfold join. intros x [|y l] H; [contradiction|reflexivity]. Qed.

Lemma join_head : forall c h t, join (String c h :: t) = String c (join (h :: t)).
Proof. unfold join. intros c h [|y t]; reflexivity. Qed.

(** splitting and joining again gives back the string *)
Theorem split_join : forall s, join (split s) = s.
Proof.
  induction s as [|c s IH]; [reflexivity|]. simpl.
  destruct (Ascii.eqb c "/"%char) eqn:E.
  - apply Ascii.eqb_eq in E. subst c.
    rewrite join_cons by apply split_not_nil. simpl. rewrite IH. reflexivity.
  - destruct (split s) as [|h t] eqn:Hs.
    + exfalso. apply (split_not_nil s). exact Hs.
    + try rewrite Hs in IH. rewrite join_head, IH. reflexivity.
Qed.

(** no component holds a '/' *)
Theorem split_no_slash : forall s p, In p (split s) -> contains "/"%char p = false.
Proof.
  induction s as [|c s IH]; intros p H; simpl in H.
  - destruct H as [<-|[]]. reflexivity.
  - destruct (Ascii.eqb c "/"%char) eqn:E.
    + destruct H as [<-|H]; [reflexivity|]. apply IH, H.
    + destruct (split s) as [|h t] eqn:Hs.
      * destruct H as [<-|[]]. simpl. rewrite E. reflexivity.
      * destruct H as [<-|H].
        -- simpl. rewrite E. simpl. apply IH. left. reflexivity.
        -- apply IH. right. exact H.
Qed.

(** the converse: components without '/' that are joined split into the same components *)
Theorem split_join_components : forall l,
    l <> [] -> (forall p, In p l -> contains "/"%char p = false) -> split (join l) = l.
Proof.
  unfold join.
  (* a string that holds no '/' is one component *)
  assert (Hone : forall p, contains "/"%char p = false -> split p = [p]).
  { induction p as [|c p IH]; intros H; [reflexivity|]. simpl in H.
    apply orb_false_iff in H as [H1 H2]. simpl.
    rewrite H1. rewrite (IH H2). reflexivity. }
  (* appending in front of a join *)
  assert (Hpre : forall p r, contains "/"%char p = false -> split (p ++ "/" ++ r) = p :: split r).
  { induction p as [|c p IH]; intros r H; [reflexivity|].
    simpl in H. apply orb_false_iff in H as [H1 H2].
    change (split (String c (p ++ "/" ++ r)) = String c p :: split r). cbn [split].
    rewrite H1. rewrite (IH r H2). reflexivity. }
  induction l as [|x l IH]; intros Hne Hall; [contradiction|].
  destruct l as [|y l'].
  - simpl. apply Hone. apply Hall. left. reflexivity.
  - rewrite join_cons by discriminate.
    rewrite Hpre by (apply Hall; left; reflexivity).
    change (join (y :: l')) with (String.concat "/" (y :: l')). rewrite IH; [reflexivity|discriminate|].
    intros p Hp. apply Hall. right. exact Hp.
Qed.

(** * Restoring a file name *)

Definition keep_component (p : string) : bool :=
  negb (String.eqb p "") && negb (String.eqb p ".").

Definition components (s : string) : list string :=
  filter keep_component (split s).

Inductive relpath : Set :=
  | RelOk (p : string)
  | RelDotDot
  | RelEmpty.

(** like tar: leading '/' and '.' components are dropped, '..' components are rejected *)
Definition restore_relpath (fname : string) : relpath :=
  let parts := components fname in
  if existsb (String.eqb "..") parts then RelDotDot
  else match parts with
       | [] => RelEmpty
       | _ => RelOk (join parts)
       end.

Lemma filter_id : forall (A : Type) (f : A -> bool) l,
    (forall x, In x l -> f x = true) -> filter f l = l.
Proof.
  intros A f. induction l as [|x l IH]; intros H; [reflexivity|]. simpl.
  rewrite (H x (or_introl eq_refl)). f_equal. apply IH. intros y Hy. apply H. right. exact Hy.
Qed.

Lemma keep_component_spec : forall p,
    keep_component p = true <-> p <> "" /\ p <> ".".
Proof.
  intros p. unfold keep_component. rewrite andb_true_iff, !negb_true_iff.
  rewrite String.eqb_neq, String.eqb_neq. tauto.
Qed.

Lemma components_slash_free : forall s p, In p (components s) -> contains "/"%char p = false.
Proof.
  intros s p H. unfold components in H. apply filter_In in H as [H _].
  eapply split_no_slash, H.
Qed.

(** the result is a plain relative path: no component is empty, "." or ".." *)
Theorem restore_relpath_no_dotdot : forall fname p,
    restore_relpath fname = RelOk p ->
    forall c, In c (split p) -> c <> ".." /\ c <> "" /\ c <> ".".
Proof.
  intros fname p H c Hc. unfold restore_relpath in H.
  destruct (existsb (String.eqb "..") (components fname)) eqn:Ex; [discriminate|].
  destruct (components fname) as [|h t] eqn:Hcomp; [discriminate|].
  injection H as <-.
  rewrite <- Hcomp in *.
  rewrite split_join_components in Hc.
  - assert (Hin : In c (components fname)) by exact Hc.
    unfold components in Hin. apply filter_In in Hin as [_ Hk].
    apply keep_component_spec in Hk as [Hk1 Hk2].
    split; [|split; assumption].
    intro E. subst c.
    assert (existsb (String.eqb "..") (components fname) = true).
    { apply existsb_exists. exists ".."; split; [exact Hc|apply String.eqb_refl]. }
    congruence.
  - rewrite Hcomp. discriminate.
  - apply components_slash_free.
Qed.

(** already restored: nothing changes anymore *)
Theorem restore_relpath_idempotent : forall fname p,
    restore_relpath fname = RelOk p -> restore_relpath p = RelOk p.
Proof.
  intros fname p H.
  pose proof (restore_relpath_no_dotdot fname p H) as Hno.
  unfold restore_relpath in H |- *.
  destruct (existsb (String.eqb "..") (components fname)) eqn:Ex; [discriminate|].
  destruct (components fname) as [|h t] eqn:Hcomp; [discriminate|].
  injection H as <-.
  assert (Hs : split (join (h :: t)) = h :: t).
  { apply split_join_components; [discriminate|].
    intros q Hq. apply (components_slash_free fname). rewrite Hcomp. exact Hq. }
  assert (Hc : components (join (h :: t)) = h :: t).
  { unfold components at 1. rewrite Hs. apply filter_id.
    intros q Hq. apply keep_component_spec.
    pose proof (Hno q) as Hq'. rewrite Hs in Hq'. specialize (Hq' Hq). tauto. }
  rewrite Hc.
  rewrite Ex. reflexivity.
Qed.

Lemma prefix_char_neq : forall c d s, c <> d ->
    String.prefix (String c EmptyString) (String d s) = false.
Proof.
  intros c d s H. cbn [String.prefix]. destruct (ascii_dec c d); [contradiction|reflexivity].
Qed.

(** a restored path is relative: it does not start with '/' *)
Theorem restore_relpath_relative : forall fname p,
    restore_relpath fname = RelOk p -> String.prefix "/" p = false.
Proof.
  intros fname p H. unfold restore_relpath in H.
  destruct (existsb (String.eqb "..") (components fname)); [discriminate|].
  destruct (components fname) as [|h t] eqn:Hcomp; [discriminate|].
  injection H as <-.
  assert (Hh : keep_component h = true).
  { assert (In h (components fname)) by (rewrite Hcomp; left; reflexivity).
    unfold components in H. apply filter_In in H as [_ H]. exact H. }
  assert (Hs : contains "/"%char h = false).
  { apply (components_slash_free fname). rewrite Hcomp. left. reflexivity. }
  apply keep_component_spec in Hh as [Hh _].
  destruct h as [|c h']; [contradiction|].
  simpl in Hs. apply orb_false_iff in Hs as [Hs _].
  rewrite join_head.
  assert (N : "/"%char <> c).
  { intros E. subst. rewrite Ascii.eqb_refl in Hs. discriminate. }
  destruct t, h'; (apply prefix_char_neq; exact N) || (cbn [join String.concat]; apply prefix_char_neq; exact N).
Qed.

(** * Below a directory *)

Fixpoint ends_slash (s : string) : bool :=
  match s with
  | EmptyString => false
  | String c EmptyString => Ascii.eqb c "/"%char
  | String _ s' => ends_slash s'
  end.

Definition with_slash (base : string) : string :=
  if ends_slash base then base else base ++ "/".

(** [p] equals or lies below the directory [base]; both are compared
    lexically and must be normalised already *)
Definition is_below (base p : string) : bool :=
  String.eqb p base || String.prefix (with_slash base) p.

Lemma str_app_assoc : forall a b c : string, (a ++ b) ++ c = a ++ (b ++ c).
Proof. induction a as [|x a IH]; intros b c; [reflexivity|]. simpl. rewrite IH. reflexivity. Qed.

Lemma prefix_nil : forall p, String.prefix EmptyString p = true.
Proof. intros [|c p]; reflexivity. Qed.

Lemma prefix_iff : forall a p, String.prefix a p = true <-> exists r, p = a ++ r.
Proof.
  induction a as [|c a IH]; intros p.
  - rewrite prefix_nil. split; [intros _; exists p; reflexivity|intros _; reflexivity].
  - destruct p as [|d p]; cbn [String.prefix].
    + split; [discriminate|intros [r Hr]; discriminate].
    + destruct (ascii_dec c d) as [E|N].
      * subst d. rewrite IH. split; intros [r Hr]; exists r.
        -- rewrite Hr. reflexivity.
        -- injection Hr as Hr. exact Hr.
      * split; [discriminate|intros [r Hr]; injection Hr as Hr1 _; congruence].
Qed.

Lemma is_below_iff : forall base p,
    is_below base p = true <-> p = base \/ exists r, p = with_slash base ++ r.
Proof.
  intros base p. unfold is_below. rewrite orb_true_iff, String.eqb_eq, prefix_iff. tauto.
Qed.

Theorem is_below_refl : forall p, is_below p p = true.
Proof. intros p. unfold is_below. rewrite String.eqb_refl. reflexivity. Qed.

Theorem is_below_trans : forall a b c,
    is_below a b = true -> is_below b c = true -> is_below a c = true.
Proof.
  intros a b c Hab Hbc. rewrite is_below_iff in *.
  destruct Hab as [->|[r1 ->]]; [exact Hbc|].
  destruct Hbc as [->|[r2 ->]].
  - right. exists r1. reflexivity.
  - right.
    assert (Hw : with_slash (with_slash a ++ r1) =
                 if ends_slash (with_slash a ++ r1) then with_slash a ++ r1 else (with_slash a ++ r1) ++ "/")
      by reflexivity.
    rewrite Hw. destruct (ends_slash (with_slash a ++ r1)).
    + exists (r1 ++ r2). rewrite str_app_assoc. reflexivity.
    + exists (r1 ++ "/" ++ r2). rewrite !str_app_assoc. reflexivity.
Qed.

(** a directory without trailing '/' holds exactly what is named "base/..." (or itself):
    the match respects component boundaries *)
Theorem is_below_boundary : forall base p,
    ends_slash base = false ->
    is_below base p = true <-> p = base \/ exists r, p = base ++ "/" ++ r.
Proof.
  intros base p H. rewrite is_below_iff. unfold with_slash. rewrite H.
  setoid_rewrite str_app_assoc. reflexivity.
Qed.

(** "a/b" is not above "a/bc" *)
Example is_below_look_alike : is_below "a/b" "a/bc" = false.
Proof. reflexivity. Qed.

Example is_below_sub : is_below "/tmp/out" "/tmp/out/a/b" = true.
Proof. reflexivity. Qed.

(** * Directories of a listing *)

(** a path as it appears in the listings: "" is the top directory, "." and "/" too;
    a ".." anywhere makes it invalid *)
Definition norm_dir (path : string) : option string :=
  match restore_relpath path with
  | RelOk p => Some p
  | RelEmpty => Some EmptyString
  | RelDotDot => None
  end.

(** parent and name: "a/b/c" is ("a/b", "c"), "c" is ("", "c") *)
Definition split_dir (p : string) : string * string :=
  let l := split p in (join (removelast l), last l EmptyString).

Lemma join_snoc : forall l x, l <> [] -> join (l ++ [x]) = join l ++ "/" ++ x.
Proof.
  unfold join. induction l as [|a l IH]; intros x Hne; [contradiction|].
  destruct l as [|b l'].
  - reflexivity.
  - simpl in *. rewrite (IH x) by discriminate. rewrite !str_app_assoc. reflexivity.
Qed.

Lemma split_no_slash_single : forall p, contains "/"%char p = false -> split p = [p].
Proof.
  induction p as [|c p IH]; intros H; [reflexivity|]. simpl in H.
  apply orb_false_iff in H as [H1 H2]. simpl.
  rewrite H1. rewrite (IH H2). reflexivity.
Qed.

Theorem split_dir_no_slash : forall p,
    contains "/"%char p = false -> split_dir p = (EmptyString, p).
Proof.
  intros p H. unfold split_dir. rewrite (split_no_slash_single p H). reflexivity.
Qed.

(** a path with a '/' is its parent, a '/', and its name *)
Theorem split_dir_join : forall p parent name,
    contains "/"%char p = true -> split_dir p = (parent, name) ->
    p = parent ++ "/" ++ name.
Proof.
  intros p parent name Hc H. unfold split_dir in H. injection H as <- <-.
  pose proof (split_join p) as Hj. pose proof (split_no_slash p) as Hs.
  destruct (split p) as [|x l] eqn:Hl; [exfalso; apply (split_not_nil p); exact Hl|].
  destruct l as [|y l'].
  - exfalso. unfold join in Hj. simpl in Hj. subst p.
    rewrite (Hs x (or_introl eq_refl)) in Hc. discriminate.
  - assert (Hne : removelast (x :: y :: l') <> []) by (simpl; discriminate).
    rewrite <- (join_snoc _ (last (x :: y :: l') EmptyString) Hne).
    rewrite <- (app_removelast_last EmptyString (l := x :: y :: l') (ltac:(discriminate))) at 1.
    exact (eq_sym Hj).
Qed.

End Paths.
