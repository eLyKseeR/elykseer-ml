(**
      e L y K s e e R
*)

From Stdlib Require Import Lists.List Bool.Bool.

Import ListNotations.

Module Export ListingRules.

(**
 Module: ListingRules
 Description: the decisions of elykseer-utils/reldirs.ml that depend on data
 alone. A backup run sees some names of a directory, and the listing of the
 directory that is in the meta data (the previous one) may be there, missing, or
 unreadable. For every name this decides which entry the new listing has, and
 whether the listing is written. Reading and writing the values, the walk of the
 file system and the sorting of the entries stay in OCaml.
 The entries and their kinds are abstract: OCaml passes its own records.
 (The module is not named Listing: it would shadow nothing today, but the
 other rule modules carry the suffix Rules, too.)
 *)

Section Rules.

Variables E K : Type.
Variable ekind : E -> K.
Variable keq : K -> K -> bool.
Hypothesis keq_spec : forall a b, keq a b = true <-> a = b.

(** what one run knows about one name: its new entry, or only that there is
    still something of this kind (a file that could not be read, a directory that
    was not walked) *)
Inductive seen : Type := Seen (e : E) | Keep (k : K).

(** the entry of a name in the new listing. [walked]: the run read the whole
    directory, so what it did not see is gone *)
Definition decide (walked : bool) (prev : option E) (s : option seen) : option E :=
  let unseen := if walked then None else prev in
  match s with
  | Some (Seen e) => Some e
  | Some (Keep k) =>
      match prev with
      | Some p => if keq (ekind p) k then Some p else unseen
      | None => unseen
      end
  | None => unseen
  end.

(** what is seen is listed as it was seen *)
Theorem decide_seen : forall walked prev e, decide walked prev (Some (Seen e)) = Some e.
Proof. reflexivity. Qed.

(** something that is still there, of the kind that was listed, keeps its previous entry *)
Theorem decide_keep : forall walked p k,
    ekind p = k -> decide walked (Some p) (Some (Keep k)) = Some p.
Proof.
  intros walked p k H. unfold decide. destruct (keq (ekind p) k) eqn:Hk.
  - reflexivity.
  - rewrite <- keq_spec in H. congruence.
Qed.

(** a directory that was walked lists exactly what was seen: a name that was not seen is gone,
    and a [Keep] of another kind than listed does not bring the old entry back *)
Theorem decide_walked_unseen : forall prev, decide true prev None = None.
Proof. reflexivity. Qed.

Theorem decide_walked_keep_other : forall p k,
    ekind p <> k -> decide true (Some p) (Some (Keep k)) = None.
Proof.
  intros p k H. unfold decide. destruct (keq (ekind p) k) eqn:Hk.
  - apply keq_spec in Hk. contradiction.
  - reflexivity.
Qed.

Theorem decide_walked_keep_new : forall k, decide true None (Some (Keep k)) = None.
Proof. reflexivity. Qed.

(** a directory that was not walked keeps the entries of the names it did not see *)
Theorem decide_unwalked_unseen : forall prev, decide false prev None = prev.
Proof. reflexivity. Qed.

(** and the previous entry of a [Keep] of another kind (as the code was before) *)
Theorem decide_unwalked_keep : forall prev k,
    decide false prev (Some (Keep k)) = prev.
Proof.
  intros [p|] k; unfold decide.
  - destruct (keq (ekind p) k); reflexivity.
  - reflexivity.
Qed.

(** nothing is invented: the entry is the seen one or the previous one *)
Theorem decide_from : forall walked prev s r,
    decide walked prev s = Some r -> s = Some (Seen r) \/ prev = Some r.
Proof.
  intros walked prev [[e|k]|] r H; unfold decide in H.
  - left. congruence.
  - destruct prev as [p|]; [|destruct walked; discriminate].
    destruct (keq (ekind p) k); [|destruct walked; inversion H; auto].
    inversion H; auto.
  - destruct walked; [discriminate|auto].
Qed.

(** a listing of a directory that is below one that is gone has to go too: a name that was a
    directory and is not one now (missing, or another kind) takes its listing with it *)
Variable is_dir : E -> bool.

Definition dir_gone (old : E) (now : option E) : bool :=
  is_dir old && match now with Some e => negb (is_dir e) | None => true end.

Theorem dir_gone_spec : forall old now,
    dir_gone old now = true <->
    is_dir old = true /\ (now = None \/ exists e, now = Some e /\ is_dir e = false).
Proof.
  intros old [e|]; unfold dir_gone; simpl.
  - rewrite andb_true_iff, negb_true_iff. split.
    + intros [? ?]. split; [assumption|]. right. eauto.
    + intros [? [[=]|[e' [[= <-] ?]]]]; auto.
  - rewrite andb_true_r. split.
    + intros ?. split; [assumption|auto].
    + intros [? _]. assumption.
Qed.

End Rules.

(** * The listing of a directory in the repository *)

Inductive state (A : Type) : Type :=
  | Absent                (* no listing *)
  | Listed (l : A)        (* a readable listing *)
  | Damaged.              (* there is a value that cannot be read *)

Arguments Absent {A}.
Arguments Listed {A} l.
Arguments Damaged {A}.

Inductive action : Type :=
  | NoWrite               (* the repository has it already *)
  | Write                 (* a new value *)
  | Refuse.               (* the old value cannot be read, and it is not replaced *)

(** [same]: the new listing is the one that is there. An unreadable value is replaced only
    when asked to ([repair]) *)
Definition plan {A : Type} (repair : bool) (same : A -> bool) (prev : state A) : action :=
  match prev with
  | Absent => Write
  | Listed l => if same l then NoWrite else Write
  | Damaged => if repair then Write else Refuse
  end.

Theorem plan_damaged_not_overwritten : forall (A : Type) (same : A -> bool),
    plan false same Damaged = Refuse.
Proof. reflexivity. Qed.

Theorem plan_refuse_only_damaged : forall (A : Type) repair (same : A -> bool) prev,
    plan repair same prev = Refuse -> prev = Damaged /\ repair = false.
Proof.
  intros A repair same [|l|] H; simpl in H; try discriminate.
  - destruct (same l); discriminate.
  - destruct repair; [discriminate|auto].
Qed.

Theorem plan_unchanged_no_write : forall (A : Type) repair (same : A -> bool) l,
    same l = true -> plan repair same (Listed l) = NoWrite.
Proof. intros A repair same l H. simpl. rewrite H. reflexivity. Qed.

Theorem plan_changed_write : forall (A : Type) repair (same : A -> bool) l,
    same l = false -> plan repair same (Listed l) = Write.
Proof. intros A repair same l H. simpl. rewrite H. reflexivity. Qed.

Theorem plan_repair_writes : forall (A : Type) (same : A -> bool),
    plan true same Damaged = Write.
Proof. reflexivity. Qed.

End ListingRules.
