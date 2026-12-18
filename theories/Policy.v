(**
      e L y K s e e R
*)

From Stdlib Require Import Strings.String Strings.Ascii Lists.List Bool.Bool Arith.PeanoNat.
From LXR Require Import Paths SinkRules.

Import ListNotations.

Module Export PolicyRules.

(**
 Module: PolicyRules
 Description: the access check of the CSI plugin (csi/policy.go, written in Go):
 may a namespace mount a snapshot and sub path of a repository?
 Rocq does not extract to Go. The Go code is checked against test vectors that a
 small OCaml program writes from this file (test/policyvectors.ml,
 csi/testdata/policy_vectors.json); a difference fails csi/policy_test.go, and a
 stale file fails the OCaml tests.

 Written so that it can be extracted into a program of its own (a "lxr_policy"
 helper), for when the policy gains rules per identity, time windows or state.

 Decision: the patterns for snapshots allow one wildcard, "*" (any sequence of
 characters but '/'). A pattern with '?', '[' or '\' is invalid, and a policy
 with an invalid pattern grants nothing.
 *)

Open Scope string_scope.

(** * Sub paths: filepath.Clean("/" + p)[1:] *)

(** the components that are left: "" and "." are dropped, ".." removes the previous
    one (at the top nothing), as Go cleans a rooted path *)
Fixpoint clean_aux (comps : list string) (stack : list string) : list string :=
  match comps with
  | [] => rev stack
  | c :: t =>
      if String.eqb c "" || String.eqb c "." then clean_aux t stack
      else if String.eqb c ".." then clean_aux t (tl stack)
      else clean_aux t (c :: stack)
  end.

Definition clean_stack (p : string) : list string := clean_aux (split p) [].

(** "" for the whole repository *)
Definition clean_sub (p : string) : string := join (clean_stack p).

Definition good_component (c : string) : Prop :=
  c <> "" /\ c <> "." /\ c <> ".." /\ contains "/"%char c = false.

Lemma clean_aux_good : forall comps stack,
    (forall c, In c comps -> contains "/"%char c = false) ->
    (forall c, In c stack -> good_component c) ->
    forall c, In c (clean_aux comps stack) -> good_component c.
Proof.
  induction comps as [|x t IH]; intros stack Hc Hs c Hin; simpl in Hin.
  - apply in_rev in Hin. apply Hs, Hin.
  - assert (Ht : forall c, In c t -> contains "/"%char c = false) by (intros; apply Hc; right; assumption).
    destruct (String.eqb x "" || String.eqb x ".") eqn:E1.
    + exact (IH stack Ht Hs c Hin).
    + destruct (String.eqb x "..") eqn:E2.
      * refine (IH (tl stack) Ht _ c Hin). intros d Hd. apply Hs. destruct stack; [destruct Hd|right; exact Hd].
      * refine (IH (x :: stack) Ht _ c Hin). intros d [<-|Hd].
        -- apply orb_false_iff in E1 as [E1 E1']. apply String.eqb_neq in E1, E1', E2.
           split; [exact E1|split; [exact E1'|split; [exact E2|apply Hc; left; reflexivity]]].
        -- apply Hs, Hd.
Qed.

(** the cleaned sub path has no empty, "." or ".." component *)
Theorem clean_stack_good : forall p c, In c (clean_stack p) -> good_component c.
Proof.
  intros p c H. unfold clean_stack in H.
  refine (clean_aux_good (split p) [] _ _ c H); [exact (split_no_slash p)|intros d []].
Qed.

(** so it does not leave the repository: no ".." component *)
Theorem clean_sub_no_dotdot : forall p,
    clean_sub p = "" \/ forall c, In c (split (clean_sub p)) -> c <> ".." /\ c <> "" /\ c <> ".".
Proof.
  intros p. unfold clean_sub. destruct (clean_stack p) as [|x l] eqn:E.
  - left. reflexivity.
  - right. intros c Hc. rewrite split_join_components in Hc.
    + assert (Hc' : In c (clean_stack p)) by (rewrite E; exact Hc).
      destruct (clean_stack_good p c Hc') as (H1 & H2 & H3 & _). auto.
    + discriminate.
    + intros d Hd. assert (Hd' : In d (clean_stack p)) by (rewrite E; exact Hd).
      exact (proj2 (proj2 (proj2 (clean_stack_good p d Hd')))).
Qed.

Lemma clean_aux_id : forall l stack, (forall c, In c l -> good_component c) ->
    clean_aux l stack = (rev stack ++ l)%list.
Proof.
  induction l as [|x t IH]; intros stack H; simpl; [rewrite app_nil_r; reflexivity|].
  destruct (H x (or_introl eq_refl)) as (H1 & H2 & H3 & _).
  apply String.eqb_neq in H1, H2, H3. rewrite H1, H2, H3. simpl.
  rewrite IH by (intros c Hc; apply H; right; exact Hc).
  simpl. rewrite <- app_assoc. reflexivity.
Qed.

(** cleaning twice is cleaning once *)
Theorem clean_sub_idempotent : forall p, clean_sub (clean_sub p) = clean_sub p.
Proof.
  intros p. destruct (clean_stack p) as [|x l] eqn:E.
  - assert (Hp : clean_sub p = "") by (unfold clean_sub; rewrite E; reflexivity).
    rewrite Hp. reflexivity.
  - assert (Hp : clean_sub p = join (x :: l)) by (unfold clean_sub; rewrite E; reflexivity).
    rewrite Hp.
    assert (Hs : split (join (x :: l)) = x :: l).
    { apply split_join_components; [discriminate|].
      intros d Hd. assert (Hd' : In d (clean_stack p)) by (rewrite E; exact Hd).
      exact (proj2 (proj2 (proj2 (clean_stack_good p d Hd')))). }
    unfold clean_sub, clean_stack. rewrite Hs.
    rewrite clean_aux_id; [|intros c Hc; apply (clean_stack_good p); rewrite E; exact Hc].
    reflexivity.
Qed.

(** * Patterns for snapshots *)

(** only '*' is special: '?', '[' and '\' are not allowed *)
Definition valid_glob (g : string) : bool :=
  str_forall (fun c => negb (Ascii.eqb c "?"%char) && negb (Ascii.eqb c "["%char)
                       && negb (Ascii.eqb c (ascii_of_nat 92))) g.

(** '*' matches any sequence of characters but '/' (path.Match) *)
Fixpoint glob_match (p s : string) : bool :=
  match p with
  | EmptyString => String.eqb s EmptyString
  | String c p' =>
      if Ascii.eqb c "*"%char then
        (fix star (s : string) : bool :=
           glob_match p' s ||
           match s with
           | EmptyString => false
           | String d s' => negb (Ascii.eqb d "/"%char) && star s'
           end) s
      else
        match s with
        | EmptyString => false
        | String d s' => Ascii.eqb c d && glob_match p' s'
        end
  end.

Example glob_match_ex1 : glob_match "2026-*" "2026-12-01" = true.
Proof. reflexivity. Qed.
Example glob_match_ex2 : glob_match "latest" "latest2" = false.
Proof. reflexivity. Qed.
Example glob_match_ex3 : glob_match "a*" "a/b" = false.
Proof. reflexivity. Qed.
Example glob_match_ex4 : glob_match "*" "" = true.
Proof. reflexivity. Qed.

(** * The check *)

Record policy : Set := mkpolicy
  { pol_repository : string
  ; pol_namespaces : list string      (* "*": all *)
  ; pol_snapshots : list string       (* patterns; none: all *)
  ; pol_subpaths : list string }.     (* prefixes; none: the whole repository *)

Definition ns_ok (nss : list string) (ns : string) : bool :=
  existsb (fun n => String.eqb n ns || String.eqb n "*") nss.

Definition snapshot_ok (globs : list string) (snapshot : string) : bool :=
  match globs with
  | [] => true
  | _ => existsb (fun g => glob_match g snapshot) globs
  end.

(** [sub] is cleaned: it is a prefix directory of an allowed one, or the same *)
Definition subpath_ok (prefixes : list string) (sub : string) : bool :=
  match prefixes with
  | [] => true
  | _ => existsb (fun p0 =>
                    let p := clean_sub p0 in
                    String.eqb p "" || String.eqb sub p || String.prefix (p ++ "/") sub) prefixes
  end.

Definition policy_valid (p : policy) : bool := forallb valid_glob (pol_snapshots p).

(** the default is no. A valid policy of the repository has to name the namespace and
    to cover the snapshot and the sub path *)
Definition allowed (policies : list policy) (repository namespace snapshot subpath : string) : bool :=
  let sub := clean_sub subpath in
  existsb (fun p =>
             policy_valid p && String.eqb (pol_repository p) repository
             && ns_ok (pol_namespaces p) namespace
             && snapshot_ok (pol_snapshots p) snapshot
             && subpath_ok (pol_subpaths p) sub) policies.

Theorem default_deny : forall repository namespace snapshot subpath,
    allowed [] repository namespace snapshot subpath = false.
Proof. reflexivity. Qed.

(** more policies never take access away *)
Theorem allowed_monotone : forall ps qs r n s sub,
    allowed ps r n s sub = true -> allowed (ps ++ qs) r n s sub = true.
Proof.
  intros ps qs r n s sub H. unfold allowed in *. apply existsb_exists in H as [p [Hp Hv]].
  apply existsb_exists. exists p. split; [apply in_or_app; left; exact Hp|exact Hv].
Qed.

Corollary allowed_cons : forall p ps r n s sub,
    allowed ps r n s sub = true -> allowed (p :: ps) r n s sub = true.
Proof.
  intros p ps r n s sub H. unfold allowed in *. apply existsb_exists in H as [q [Hq Hv]].
  apply existsb_exists. exists q. split; [right; exact Hq|exact Hv].
Qed.

(** access comes from a valid policy of that repository, for that namespace *)
Theorem allowed_from_policy : forall ps r n s sub,
    allowed ps r n s sub = true ->
    exists p, In p ps /\ policy_valid p = true /\ pol_repository p = r /\ ns_ok (pol_namespaces p) n = true
           /\ snapshot_ok (pol_snapshots p) s = true /\ subpath_ok (pol_subpaths p) (clean_sub sub) = true.
Proof.
  intros ps r n s sub H. unfold allowed in H. apply existsb_exists in H as [p [Hp Hv]].
  apply andb_true_iff in Hv as [Hv H5]. apply andb_true_iff in Hv as [Hv H4].
  apply andb_true_iff in Hv as [Hv H3]. apply andb_true_iff in Hv as [H1 H2].
  apply String.eqb_eq in H2. exists p. repeat split; auto.
Qed.

(** policies of other repositories grant nothing *)
Theorem other_repository_grants_nothing : forall ps r n s sub,
    (forall p, In p ps -> pol_repository p <> r) -> allowed ps r n s sub = false.
Proof.
  intros ps r n s sub H. destruct (allowed ps r n s sub) eqn:E; [|reflexivity].
  destruct (allowed_from_policy _ _ _ _ _ E) as (p & Hp & _ & Hr & _). exfalso. exact (H p Hp Hr).
Qed.

(** a policy with a pattern that is not allowed grants nothing *)
Theorem invalid_policy_grants_nothing : forall p r n s sub,
    policy_valid p = false -> allowed [p] r n s sub = false.
Proof. intros p r n s sub H. unfold allowed. simpl. rewrite H. reflexivity. Qed.

(** the sub path that is allowed is the one granted, or below it at a '/': never a
    look-alike ("data" does not grant "data2"), and cleaned, so without ".." *)
Theorem subpath_below_granted : forall prefixes sub,
    subpath_ok prefixes sub = true ->
    prefixes = [] \/
    exists p0, In p0 prefixes /\
      (clean_sub p0 = "" \/ sub = clean_sub p0 \/ exists rest, sub = clean_sub p0 ++ "/" ++ rest).
Proof.
  intros prefixes sub H. unfold subpath_ok in H. destruct prefixes as [|q qs]; [left; reflexivity|].
  right. apply existsb_exists in H as [p0 [Hp Hv]]. exists p0. split; [exact Hp|].
  apply orb_true_iff in Hv as [Hv|Hv].
  - apply orb_true_iff in Hv as [Hv|Hv].
    + left. apply String.eqb_eq in Hv. exact Hv.
    + right. left. apply String.eqb_eq in Hv. exact Hv.
  - right. right. apply prefix_iff in Hv as [r Hr]. exists r. rewrite Hr. apply str_app_assoc.
Qed.

Example subpath_lookalike : subpath_ok ["data"] "data2" = false.
Proof. reflexivity. Qed.
Example subpath_below : subpath_ok ["data"] "data/x" = true.
Proof. reflexivity. Qed.
Example dotdot_cleaned : clean_sub "docs/../secret" = "secret".
Proof. reflexivity. Qed.
Example dotdot_at_top : clean_sub "../../etc" = "etc".
Proof. reflexivity. Qed.

End PolicyRules.
