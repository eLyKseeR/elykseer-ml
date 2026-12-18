(**
      e L y K s e e R
*)

From Stdlib Require Import Strings.String Strings.Ascii Lists.List Bool.Bool.
From Stdlib Require Import NArith Arith.PeanoNat Sorting.Sorted.
From LXR Require Import Paths SinkRules.

Import ListNotations.

Module Export KeyringRules.

(**
 Module: KeyringRules
 Description: the decisions of elykseer-utils/keyring.ml that depend on data alone:
 what a fingerprint is, what a list of recipients must look like, and when the
 plain text of a keyring is accepted. Reading and writing the repository, JSON
 and GnuPG stay in OCaml.
 *)

Open Scope string_scope.

(** * Fingerprints *)

Definition in_range (lo hi : nat) (c : ascii) : bool :=
  Nat.leb lo (code c) && Nat.leb (code c) hi.

Definition is_hex (c : ascii) : bool :=
  is_digit c || in_range 65 70 c || in_range 97 102 c.

Definition upper (c : ascii) : ascii :=
  if in_range 97 122 c then ascii_of_nat (code c - 32) else c.

Fixpoint uppercase (s : string) : string :=
  match s with
  | EmptyString => EmptyString
  | String c s' => String (upper c) (uppercase s')
  end.

(** what OCaml's String.trim strips: space, form feed, newline, return, tab *)
Definition is_blank (c : ascii) : bool :=
  match code c with 32 | 12 | 10 | 13 | 9 => true | _ => false end%nat.

Fixpoint drop_blanks (s : string) : string :=
  match s with
  | EmptyString => EmptyString
  | String c s' => if is_blank c then drop_blanks s' else s
  end.

(** the blanks at the end *)
Fixpoint trim_right (s : string) : string :=
  match s with
  | EmptyString => EmptyString
  | String c s' =>
      let r := trim_right s' in
      if String.eqb r EmptyString && is_blank c then EmptyString else String c r
  end.

Definition trim (s : string) : string := trim_right (drop_blanks s).

Fixpoint remove_spaces (s : string) : string :=
  match s with
  | EmptyString => EmptyString
  | String c s' => if Ascii.eqb c " "%char then remove_spaces s' else String c (remove_spaces s')
  end.

(** the text without surrounding blanks and without spaces inside *)
Definition fingerprint_clean (s : string) : string := remove_spaces (trim s).

Definition is_hex_string (s : string) : bool := str_forall is_hex s.

(** the full fingerprint of a primary key, in upper case: 40 or 64 hexadecimal digits *)
Definition fingerprint (s : string) : option string :=
  let c := fingerprint_clean s in
  if is_hex_string c && (Nat.eqb (String.length c) 40 || Nat.eqb (String.length c) 64)
  then Some (uppercase c) else None.

Definition is_upper_hex (c : ascii) : bool :=
  is_digit c || in_range 65 70 c.

Lemma upper_hex : forall c, is_hex c = true ->
    is_hex (upper c) = true /\ upper (upper c) = upper c /\ is_upper_hex (upper c) = true.
Proof.
  intros [b0 b1 b2 b3 b4 b5 b6 b7].
  destruct b0, b1, b2, b3, b4, b5, b6, b7; vm_compute; intros; try discriminate; repeat split.
Qed.

Lemma blank_not_hex : forall c, is_hex c = true -> is_blank c = false.
Proof.
  intros [b0 b1 b2 b3 b4 b5 b6 b7].
  destruct b0, b1, b2, b3, b4, b5, b6, b7; vm_compute; intros; first [discriminate|reflexivity].
Qed.

Lemma space_not_hex : forall c, is_hex c = true -> Ascii.eqb c " "%char = false.
Proof.
  intros [b0 b1 b2 b3 b4 b5 b6 b7].
  destruct b0, b1, b2, b3, b4, b5, b6, b7; vm_compute; intros; first [discriminate|reflexivity].
Qed.

Lemma hex_cons : forall c s, is_hex_string (String c s) = true -> is_hex c = true /\ is_hex_string s = true.
Proof. intros c s H. unfold is_hex_string in *. simpl in H. apply andb_true_iff in H. exact H. Qed.

Lemma drop_blanks_hex : forall s, is_hex_string s = true -> drop_blanks s = s.
Proof.
  intros [|c s]; [reflexivity|]. intros H. apply hex_cons in H as [H _].
  simpl. rewrite (blank_not_hex c H). reflexivity.
Qed.

Lemma trim_right_hex : forall s, is_hex_string s = true -> trim_right s = s.
Proof.
  induction s as [|c s IH]; [reflexivity|]. intros H.
  apply hex_cons in H as [Hc Hs]. simpl. rewrite (IH Hs), (blank_not_hex c Hc).
  rewrite andb_false_r. reflexivity.
Qed.

Lemma remove_spaces_hex : forall s, is_hex_string s = true -> remove_spaces s = s.
Proof.
  induction s as [|c s IH]; [reflexivity|]. intros H.
  apply hex_cons in H as [Hc Hs]. simpl. rewrite (space_not_hex c Hc), (IH Hs). reflexivity.
Qed.

Lemma clean_hex : forall s, is_hex_string s = true -> fingerprint_clean s = s.
Proof.
  intros s H. unfold fingerprint_clean, trim.
  rewrite (drop_blanks_hex s H), (trim_right_hex s H), (remove_spaces_hex s H). reflexivity.
Qed.

Lemma uppercase_hex : forall s, is_hex_string s = true ->
    is_hex_string (uppercase s) = true /\ uppercase (uppercase s) = uppercase s
    /\ str_forall is_upper_hex (uppercase s) = true.
Proof.
  induction s as [|c s IH]; [repeat split; reflexivity|]. intros H.
  apply hex_cons in H as [Hc Hs]. destruct (upper_hex c Hc) as [H1 [H2 H5]].
  destruct (IH Hs) as [H3 [H4 H6]]. simpl. repeat split.
  - unfold is_hex_string. simpl. rewrite H1. exact H3.
  - rewrite H2, H4. reflexivity.
  - simpl. rewrite H5. exact H6.
Qed.

Lemma uppercase_length : forall s, String.length (uppercase s) = String.length s.
Proof. induction s as [|c s IH]; [reflexivity|]. simpl. rewrite IH. reflexivity. Qed.

(** a fingerprint is 40 or 64 hexadecimal digits in upper case *)
Theorem fingerprint_spec : forall s f,
    fingerprint s = Some f ->
    (String.length f = 40 \/ String.length f = 64)%nat /\
    forall c, contains c f = true -> is_upper_hex c = true.
Proof.
  intros s f H. unfold fingerprint in H.
  destruct (is_hex_string (fingerprint_clean s) &&
            (Nat.eqb (String.length (fingerprint_clean s)) 40 || Nat.eqb (String.length (fingerprint_clean s)) 64)) eqn:E;
    [|discriminate].
  injection H as <-. apply andb_true_iff in E as [Hh Hl].
  destruct (uppercase_hex _ Hh) as [Hu [Hu2 Hu3]]. split.
  - rewrite uppercase_length. apply orb_true_iff in Hl as [Hl|Hl]; [left|right]; apply Nat.eqb_eq; exact Hl.
  - exact (proj1 (str_forall_spec _ _) Hu3).
Qed.

(** a fingerprint is normalised: normalising it again changes nothing *)
Theorem fingerprint_idempotent : forall s f, fingerprint s = Some f -> fingerprint f = Some f.
Proof.
  intros s f H. unfold fingerprint in H |- *.
  destruct (is_hex_string (fingerprint_clean s) &&
            (Nat.eqb (String.length (fingerprint_clean s)) 40 || Nat.eqb (String.length (fingerprint_clean s)) 64)) eqn:E;
    [|discriminate].
  injection H as <-. apply andb_true_iff in E as [Hh Hl].
  destruct (uppercase_hex _ Hh) as [Hu [Hu2 _]].
  rewrite (clean_hex _ Hu), Hu, uppercase_length, Hu2. simpl. rewrite Hl. reflexivity.
Qed.

(** blanks around and spaces inside do not matter: fingerprints are copied from output of gpg *)
Example fingerprint_spaces :
  fingerprint (" 0123 4567 89ab cdef 0123 4567 89ab cdef 0123 4567 " ++ String (ascii_of_nat 10) EmptyString) =
  Some "0123456789ABCDEF0123456789ABCDEF01234567".
Proof. vm_compute. reflexivity. Qed.

(** * Recipients *)

Lemma ascii_cmp_refl : forall x, Ascii.compare x x = Eq.
Proof. intros x. apply N.compare_refl. Qed.

Lemma string_lt_trans : forall a b c,
    String.compare a b = Lt -> String.compare b c = Lt -> String.compare a c = Lt.
Proof.
  induction a as [|x a IH]; intros [|y b] [|z c] H1 H2; simpl in *; try discriminate; try reflexivity.
  destruct (Ascii.compare x y) eqn:Exy; destruct (Ascii.compare y z) eqn:Eyz;
    rewrite ?Exy in H1; rewrite ?Eyz in H2; try discriminate.
  - apply Ascii.compare_eq_iff in Exy. apply Ascii.compare_eq_iff in Eyz. subst.
    rewrite ascii_cmp_refl. exact (IH _ _ H1 H2).
  - apply Ascii.compare_eq_iff in Exy. subst. rewrite Eyz. reflexivity.
  - apply Ascii.compare_eq_iff in Eyz. subst. rewrite Exy. reflexivity.
  - assert (Hxz : Ascii.compare x z = Lt).
    { unfold Ascii.compare in *. rewrite N.compare_lt_iff in *. eapply N.lt_trans; eassumption. }
    rewrite Hxz. reflexivity.
Qed.

Definition lt (a b : string) : Prop := String.compare a b = Lt.

Lemma lt_irrefl : forall a, ~ lt a a.
Proof.
  unfold lt. induction a as [|c a IH]; simpl; [discriminate|].
  rewrite ascii_cmp_refl. exact IH.
Qed.

(** a strictly sorted list has no duplicates *)
Lemma sorted_nodup : forall l, StronglySorted lt l -> NoDup l.
Proof.
  intros l H. induction H; constructor; [|assumption].
  intro Hin. rewrite Forall_forall in H0. exact (lt_irrefl a (H0 a Hin)).
Qed.

(** like List.sort_uniq of OCaml: ascending, each element once *)
Fixpoint insert_uniq (x : string) (l : list string) : list string :=
  match l with
  | [] => [x]
  | y :: t => match String.compare x y with
              | Lt => x :: l
              | Eq => l
              | Gt => y :: insert_uniq x t
              end
  end.

Definition sort_uniq (l : list string) : list string := fold_right insert_uniq [] l.

Lemma insert_uniq_in : forall x l y, In y (insert_uniq x l) <-> x = y \/ In y l.
Proof.
  intros x l y. induction l as [|z t IH]; simpl.
  - tauto.
  - destruct (String.compare x z) eqn:E.
    + apply String.compare_eq_iff in E. subst z. simpl.
      split; intros H; [right; exact H|].
      destruct H as [->|H]; [left; reflexivity|exact H].
    + simpl. tauto.
    + simpl. rewrite IH. tauto.
Qed.

Lemma insert_uniq_sorted : forall x l, StronglySorted lt l -> StronglySorted lt (insert_uniq x l).
Proof.
  intros x l H. induction H as [|z t Hs IH Hf]; simpl.
  - constructor; constructor.
  - destruct (String.compare x z) eqn:E.
    + constructor; assumption.
    + constructor; [constructor; assumption|]. constructor.
      * exact E.
      * eapply Forall_impl; [|exact Hf]. intros w Hw. exact (string_lt_trans _ _ _ E Hw).
    + constructor; [exact IH|].
      rewrite Forall_forall in *. intros w Hw. apply insert_uniq_in in Hw as [<-|Hw].
      * unfold lt. rewrite String.compare_antisym, E. reflexivity.
      * apply Hf, Hw.
Qed.

Theorem sort_uniq_sorted : forall l, StronglySorted lt (sort_uniq l).
Proof.
  induction l as [|x l IH]; simpl; [constructor|]. apply insert_uniq_sorted, IH.
Qed.

Theorem sort_uniq_in : forall l y, In y (sort_uniq l) <-> In y l.
Proof.
  induction l as [|x l IH]; intros y; simpl; [tauto|].
  rewrite insert_uniq_in, IH. tauto.
Qed.

Inductive recipients_result : Set :=
  | RecOk (fingerprints : list string)
  | RecBad (input : string)     (* the first entry that is not a full fingerprint *)
  | RecFew.                     (* fewer than two different recipients *)

Fixpoint first_bad (l : list string) : option string :=
  match l with
  | [] => None
  | s :: t => match fingerprint s with None => Some s | Some _ => first_bad t end
  end.

Definition fingerprints_of (l : list string) : list string :=
  flat_map (fun s => match fingerprint s with Some f => [f] | None => [] end) l.

(** the recipients of a keyring: at least two different ones, because the second is
    for recovery and kept offline; normalised, sorted, each once *)
Definition recipient_list (l : list string) : recipients_result :=
  match first_bad l with
  | Some s => RecBad s
  | None =>
      let fprs := sort_uniq (fingerprints_of l) in
      if Nat.ltb (List.length fprs) 2 then RecFew else RecOk fprs
  end.

Lemma first_bad_none : forall l, first_bad l = None ->
    forall s, In s l -> exists f, fingerprint s = Some f.
Proof.
  induction l as [|x t IH]; intros H s Hs; [destruct Hs|].
  simpl in H. destruct (fingerprint x) as [f|] eqn:E; [|discriminate].
  destruct Hs as [<-|Hs]; [exists f; exact E|]. exact (IH H s Hs).
Qed.

Theorem recipient_list_ok : forall l fprs,
    recipient_list l = RecOk fprs ->
    (2 <= List.length fprs)%nat /\ StronglySorted lt fprs /\ NoDup fprs /\
    (forall f, In f fprs -> fingerprint f = Some f /\ exists s, In s l /\ fingerprint s = Some f).
Proof.
  intros l fprs H. unfold recipient_list in H.
  destruct (first_bad l) eqn:Eb; [discriminate|].
  destruct (Nat.ltb (List.length (sort_uniq (fingerprints_of l))) 2) eqn:El; [discriminate|].
  injection H as <-. apply Nat.ltb_ge in El. split; [|split; [|split]].
  - exact El.
  - apply sort_uniq_sorted.
  - apply sorted_nodup, sort_uniq_sorted.
  - intros f0 Hf. apply (proj1 (sort_uniq_in _ _)) in Hf. unfold fingerprints_of in Hf.
    apply in_flat_map in Hf as [s [Hs Hf]].
    destruct (fingerprint s) as [g|] eqn:E; [|destruct Hf].
    destruct Hf as [<-|[]]. split; [exact (fingerprint_idempotent _ _ E)|]. exists s. auto.
Qed.

(** * The plain text of a keyring *)

Record payload : Set := mkpayload
  { p_version : string
  ; p_my_id : string
  ; p_kid : string
  ; p_data_key : string
  ; p_name_key : string
  ; p_recipients : list string }.

Inductive kr_result : Set :=
  | KrOk (data_key name_key : string) (recipients : list string)
  | KrErr (msg : string).

Definition keyring_version : string := "1".

Definition hex_key (what s : string) : option string :=
  if Nat.eqb (String.length s) 64 && is_hex_string s then None else Some (what ++ " is damaged").

(** what is signed and encrypted binds the keys to their place: my_id and kid. A
    copy under another identity or another key id is refused *)
Definition check_payload (my_id kid : string) (p : payload) : kr_result :=
  if negb (String.eqb (p_version p) keyring_version) then KrErr "unknown version of the keyring"
  else if negb (String.eqb (p_my_id p) my_id) then KrErr "the keyring belongs to another identity"
  else if negb (String.eqb (p_kid p) kid) then KrErr "the keyring does not match its key id"
  else match hex_key "the data key" (p_data_key p), hex_key "the name key" (p_name_key p) with
       | None, None => KrOk (p_data_key p) (p_name_key p) (p_recipients p)
       | Some e, _ => KrErr e
       | None, Some e => KrErr e
       end.

Theorem check_payload_ok : forall my_id kid p d n r,
    check_payload my_id kid p = KrOk d n r ->
    p_version p = keyring_version /\ p_my_id p = my_id /\ p_kid p = kid /\
    d = p_data_key p /\ n = p_name_key p /\ r = p_recipients p /\
    String.length d = 64%nat /\ is_hex_string d = true /\
    String.length n = 64%nat /\ is_hex_string n = true.
Proof.
  intros my_id kid p d n r H. unfold check_payload in H.
  destruct (String.eqb (p_version p) keyring_version) eqn:E1; simpl in H; [|discriminate].
  destruct (String.eqb (p_my_id p) my_id) eqn:E2; simpl in H; [|discriminate].
  destruct (String.eqb (p_kid p) kid) eqn:E3; simpl in H; [|discriminate].
  unfold hex_key in H.
  destruct (Nat.eqb (String.length (p_data_key p)) 64 && is_hex_string (p_data_key p)) eqn:E4; [|discriminate].
  destruct (Nat.eqb (String.length (p_name_key p)) 64 && is_hex_string (p_name_key p)) eqn:E5; [|discriminate].
  injection H as <- <- <-.
  apply andb_true_iff in E4 as [E4 E4']. apply andb_true_iff in E5 as [E5 E5'].
  apply Nat.eqb_eq in E4. apply Nat.eqb_eq in E5.
  apply String.eqb_eq in E1, E2, E3.
  repeat split; auto.
Qed.

(** Loading: [verify signer message] is what GnuPG makes of the message: the plain
    text, if the message is decrypted and signed by the key with the fingerprint
    [signer]. What GnuPG promises is the hypothesis [Hsig]: a message that verifies
    for a signer was signed by that signer. Then what [load_keyring] accepts is
    signed by the pinned signer, and made for this identity and key id *)
Section Load.
  Variable verify : string -> string -> option payload.
  Variable signed_by : string -> string -> Prop.
  Hypothesis Hsig : forall signer message p, verify signer message = Some p -> signed_by signer message.

  Definition load_keyring (my_id kid signer message : string) : kr_result :=
    match verify signer message with
    | None => KrErr "cannot read the keyring"
    | Some p => check_payload my_id kid p
    end.

  Theorem load_keyring_signed : forall my_id kid signer message d n r,
      load_keyring my_id kid signer message = KrOk d n r ->
      signed_by signer message /\
      exists p, verify signer message = Some p /\ p_my_id p = my_id /\ p_kid p = kid.
  Proof.
    intros my_id kid signer message d n r H. unfold load_keyring in H.
    destruct (verify signer message) as [p|] eqn:E; [|discriminate].
    pose proof (check_payload_ok _ _ _ _ _ _ H) as (_ & H2 & H3 & _).
    split; [exact (Hsig _ _ _ E)|]. exists p. auto.
  Qed.
End Load.

End KeyringRules.
