(**
      e L y K s e e R
*)

From Stdlib Require Import Strings.String Strings.Ascii Lists.List Bool.Bool.
From Stdlib Require Import ZArith NArith Lia.
From LXR Require Import Paths.
From LXR Require Distribution.

Import ListNotations.

Module Export SinkRules.

(**
 Module: SinkRules
 Description: what the configuration of a sink may say.
 Replaces the decisions of elykseer-utils/sinkcheck.ml and the semantic part
 of elykseer-utils/sinkconfig.ml; the OCaml modules read JSON and the file
 system and call these functions.
 *)

Open Scope string_scope.

(** * Characters *)

Definition code (c : ascii) : nat := nat_of_ascii c.

Definition lower (c : ascii) : ascii :=
  if (65 <=? code c)%nat && (code c <=? 90)%nat then ascii_of_nat (code c + 32) else c.

Fixpoint lowercase (s : string) : string :=
  match s with
  | EmptyString => EmptyString
  | String c s' => String (lower c) (lowercase s')
  end.

(** no control characters (they would end a command) *)
Definition printable (c : ascii) : bool :=
  (32 <=? code c)%nat && negb (code c =? 127)%nat.

Fixpoint str_forall (f : ascii -> bool) (s : string) : bool :=
  match s with
  | EmptyString => true
  | String c s' => f c && str_forall f s'
  end.

Lemma str_forall_spec : forall f s,
    str_forall f s = true <-> forall c, contains c s = true -> f c = true.
Proof.
  intros f. induction s as [|d s IH]; simpl; split; intros H.
  - intros c Hc. discriminate.
  - reflexivity.
  - apply andb_true_iff in H as [Hd Hs]. intros c Hc.
    apply orb_true_iff in Hc as [Hc|Hc].
    + apply Ascii.eqb_eq in Hc. subst d. exact Hd.
    + apply IH; assumption.
  - apply andb_true_iff. split.
    + apply H. rewrite Ascii.eqb_refl. reflexivity.
    + apply IH. intros c Hc. apply H. rewrite Hc. apply orb_true_r.
Qed.

Definition is_digit (c : ascii) : bool := (48 <=? code c)%nat && (code c <=? 57)%nat.
Definition is_lower_letter (c : ascii) : bool := (97 <=? code c)%nat && (code c <=? 122)%nat.

(** * Hosts *)

(** true for localhost and loopback addresses *)
Definition is_local_host (host : string) : bool :=
  let h := lowercase host in
  String.eqb h "localhost" || String.eqb h "::1" || String.eqb h "[::1]"
  || String.prefix "127." h.

Inductive protocol_check : Set :=
  | ProtoOk
  | ProtoClear        (* credentials in clear to a remote host *)
  | ProtoUnsupported.

(** only [secure] is accepted, unless the host is local or [insecure] is set;
    then also [plain] *)
Definition check_protocol (secure plain : string) (insecure : bool)
    (host protocol : string) : protocol_check :=
  let p := lowercase protocol in
  if String.eqb p secure then ProtoOk
  else if String.eqb p plain then
    (if insecure || is_local_host host then ProtoOk else ProtoClear)
  else ProtoUnsupported.

Theorem check_protocol_secure : forall secure plain insecure host protocol,
    check_protocol secure plain insecure host protocol = ProtoOk ->
    lowercase protocol = secure
    \/ (lowercase protocol = plain /\ (insecure = true \/ is_local_host host = true)).
Proof.
  intros secure plain insecure host protocol H. unfold check_protocol in H.
  destruct (String.eqb (lowercase protocol) secure) eqn:E1.
  - left. apply String.eqb_eq. exact E1.
  - destruct (String.eqb (lowercase protocol) plain) eqn:E2; [|discriminate].
    right. split; [apply String.eqb_eq; exact E2|].
    destruct insecure; destruct (is_local_host host); simpl in H; auto; discriminate.
Qed.

(** a protocol that is not [secure] never sends credentials in clear to a remote host *)
Theorem check_protocol_no_clear : forall secure plain host protocol,
    secure <> plain ->
    lowercase protocol = plain -> is_local_host host = false ->
    check_protocol secure plain false host protocol <> ProtoOk.
Proof.
  intros secure plain host protocol Hne Hp Hl. unfold check_protocol.
  rewrite Hp. destruct (String.eqb plain secure) eqn:E.
  - apply String.eqb_eq in E. congruence.
  - rewrite String.eqb_refl, Hl. simpl. discriminate.
Qed.

(** * Values that end up in a URL, a command to a server or an argument of a program *)

Definition host_char (c : ascii) : bool :=
  is_lower_letter c || ((65 <=? code c)%nat && (code c <=? 90)%nat)
  || is_digit c || Ascii.eqb c "."%char || Ascii.eqb c "-"%char || Ascii.eqb c ":"%char
  || Ascii.eqb c "["%char || Ascii.eqb c "]"%char || Ascii.eqb c "_"%char.

Definition valid_host (h : string) : bool :=
  negb (String.eqb h "") && negb (String.prefix "-" h) && str_forall host_char h.

Definition valid_port (p : string) : bool :=
  negb (String.eqb p "") && (String.length p <=? 5)%nat && str_forall is_digit p.

(** no control characters, quotes or backslashes *)
Definition valid_path (p : string) : bool :=
  str_forall (fun c => printable c && negb (Ascii.eqb c """"%char) && negb (Ascii.eqb c "\"%char)) p.

Definition valid_remote (r : string) : bool :=
  negb (String.eqb r "") && negb (String.prefix "-" r) && str_forall printable r.

(** a prefix inside "[..]" in a search of a mailbox *)
Definition valid_prefix (p : string) : bool :=
  valid_path p
  && str_forall (fun c => (code c <? 128)%nat && negb (Ascii.eqb c "["%char) && negb (Ascii.eqb c "]"%char)) p.

Theorem valid_path_safe : forall p, valid_path p = true ->
    forall c, contains c p = true ->
      printable c = true /\ c <> """"%char /\ c <> "\"%char.
Proof.
  intros p H c Hc. unfold valid_path in H.
  pose proof (proj1 (str_forall_spec _ _) H c Hc) as H'. clear H. rename H' into H.
  apply andb_true_iff in H as [H H3]. apply andb_true_iff in H as [Hp H2].
  apply negb_true_iff in H2. apply negb_true_iff in H3.
  repeat split; [exact Hp| |];
    intro E; subst; [rewrite Ascii.eqb_refl in H2|rewrite Ascii.eqb_refl in H3]; discriminate.
Qed.

Theorem valid_remote_safe : forall r, valid_remote r = true ->
    r <> "" /\ String.prefix "-" r = false /\ (forall c, contains c r = true -> printable c = true).
Proof.
  intros r H. unfold valid_remote in H.
  apply andb_true_iff in H as [H Hf]. apply andb_true_iff in H as [H1 H2].
  apply negb_true_iff in H1. apply negb_true_iff in H2. apply String.eqb_neq in H1.
  repeat split; try assumption. exact (proj1 (str_forall_spec _ _) Hf).
Qed.

Theorem valid_host_safe : forall h, valid_host h = true ->
    h <> "" /\ String.prefix "-" h = false.
Proof.
  intros h H. unfold valid_host in H.
  apply andb_true_iff in H as [H _]. apply andb_true_iff in H as [H1 H2].
  apply negb_true_iff in H1. apply negb_true_iff in H2. apply String.eqb_neq in H1. auto.
Qed.

Theorem valid_port_digits : forall p, valid_port p = true ->
    p <> "" /\ (String.length p <= 5)%nat /\ (forall c, contains c p = true -> is_digit c = true).
Proof.
  intros p H. unfold valid_port in H.
  apply andb_true_iff in H as [H Hd]. apply andb_true_iff in H as [H1 H2].
  apply negb_true_iff in H1. apply String.eqb_neq in H1. apply Nat.leb_le in H2.
  repeat split; try assumption. exact (proj1 (str_forall_spec _ _) Hd).
Qed.

Theorem valid_prefix_ascii : forall p, valid_prefix p = true ->
    valid_path p = true /\ forall c, contains c p = true -> (code c < 128)%nat /\ c <> "["%char /\ c <> "]"%char.
Proof.
  intros p H. unfold valid_prefix in H. apply andb_true_iff in H as [Hp H]. split; [exact Hp|].
  intros c Hc. pose proof (proj1 (str_forall_spec _ _) H c Hc) as H'. clear H. rename H' into H.
  apply andb_true_iff in H as [H H3]. apply andb_true_iff in H as [Hl H2].
  apply negb_true_iff in H2. apply negb_true_iff in H3. apply Nat.ltb_lt in Hl.
  repeat split; [exact Hl| |]; intro E; subst; [rewrite Ascii.eqb_refl in H2|rewrite Ascii.eqb_refl in H3]; discriminate.
Qed.

(** * Secrets *)

(** [env_name] is the value of "<key>-env", [inline] the value of "<key>".
    "<key>-env" names an environment variable that holds the secret and takes
    precedence over the inline value: if the variable is not set there is no
    secret, and the inline value is not used *)
Definition resolve_secret (getenv : string -> option string)
    (env_name inline : option string) : option string :=
  match env_name with
  | Some var => getenv var
  | None => inline
  end.

Theorem resolve_secret_env_wins : forall getenv var inline,
    resolve_secret getenv (Some var) inline = getenv var.
Proof. reflexivity. Qed.

Definition has_inline_secret (env_name inline : option string) : bool :=
  match env_name, inline with
  | None, Some _ => true
  | _, _ => false
  end.

(** an inline secret is what is used, when it is the only one *)
Theorem inline_secret_resolved : forall getenv env_name inline,
    has_inline_secret env_name inline = true ->
    resolve_secret getenv env_name inline = inline.
Proof. intros getenv [e|] [i|]; simpl; try discriminate; reflexivity. Qed.

(** A configuration file with inline secrets must not be accessible by group or
    others (mode bits 077), unless [insecure] is set *)
Definition config_mode_ok (insecure inline_secrets : bool) (perm : N) : bool :=
  negb (inline_secrets && negb insecure && negb (N.eqb (N.land perm 63) 0)).

Theorem config_mode_refuses : forall insecure inline_secrets perm,
    config_mode_ok insecure inline_secrets perm = false ->
    inline_secrets = true /\ insecure = false /\ N.land perm 63 <> 0%N.
Proof.
  intros insecure inline_secrets perm H. unfold config_mode_ok in H.
  apply negb_false_iff in H. apply andb_true_iff in H as [H H3].
  apply andb_true_iff in H as [H1 H2].
  apply negb_true_iff in H2. apply negb_true_iff in H3. apply N.eqb_neq in H3.
  auto.
Qed.

(** * Retries *)

(** attempts are counted in unary (nat): keep them small *)
Definition max_max_attempts : Z := 100.

(** the value of a field of the "retry" object: not negative, and the attempts are capped *)
Definition retry_int_ok (is_attempts : bool) (i : Z) : bool :=
  (0 <=? i)%Z && (negb is_attempts || (i <=? max_max_attempts)%Z).

(** the optional "retry" object of a sink overrides the defaults of its type;
    a field that is not given keeps the default *)
Definition with_retry (p : Distribution.Distribution.retrypolicy)
    (attempts base_delay max_delay deadline : option Z) : Distribution.Distribution.retrypolicy :=
  let n o d := match o with Some i => Z.to_N i | None => d end in
  {| Distribution.Distribution.max_attempts := match attempts with Some i => Z.to_nat i | None => Distribution.Distribution.max_attempts p end
   ; Distribution.Distribution.base_delay_ms := n base_delay (Distribution.Distribution.base_delay_ms p)
   ; Distribution.Distribution.max_delay_ms := n max_delay (Distribution.Distribution.max_delay_ms p)
   ; Distribution.Distribution.deadline_ms := n deadline (Distribution.Distribution.deadline_ms p) |}.

(** valid fields on top of valid defaults keep the attempts at 100 or less *)
Theorem with_retry_bounded : forall p attempts b m d,
    (Distribution.Distribution.max_attempts p <= 100)%nat ->
    (match attempts with Some i => retry_int_ok true i = true | None => True end) ->
    (Distribution.Distribution.max_attempts (with_retry p attempts b m d) <= 100)%nat.
Proof.
  intros p [i|] b m d Hp H; simpl; [|exact Hp].
  unfold retry_int_ok in H. apply andb_true_iff in H as [H0 H1].
  simpl in H1. apply Z.leb_le in H0. apply Z.leb_le in H1.
  unfold max_max_attempts in H1. lia.
Qed.

(** a field that is given is what is used *)
Theorem with_retry_given : forall p attempts b m d i,
    attempts = Some i -> Distribution.Distribution.max_attempts (with_retry p attempts b m d) = Z.to_nat i.
Proof. intros. subst. reflexivity. Qed.

(** * Names *)

(** the record of a distribution refers to a sink by its name: a name used twice
    is invalid. The first sink with a name keeps it, a later one is dropped *)
Fixpoint unique_names_from {A : Type} (name : A -> string) (seen : list string)
    (l : list (option A)) : list (option A) :=
  match l with
  | [] => []
  | None :: t => None :: unique_names_from name seen t
  | Some s :: t =>
      if existsb (String.eqb (name s)) seen
      then None :: unique_names_from name seen t
      else Some s :: unique_names_from name (name s :: seen) t
  end.

Definition unique_names {A : Type} (name : A -> string) (l : list (option A)) : list (option A) :=
  unique_names_from name [] l.

Definition names_of {A : Type} (name : A -> string) (l : list (option A)) : list string :=
  flat_map (fun o => match o with Some s => [name s] | None => [] end) l.

Lemma unique_names_from_spec : forall {A : Type} (name : A -> string) l seen,
    NoDup (names_of name (unique_names_from name seen l))
    /\ forall n, In n (names_of name (unique_names_from name seen l)) -> ~ In n seen.
Proof.
  intros A name. induction l as [|o l IH]; intros seen.
  - simpl. split; [constructor|intros n []].
  - destruct o as [s|]; simpl.
    + destruct (existsb (String.eqb (name s)) seen) eqn:Ex.
      * apply IH.
      * destruct (IH (name s :: seen)) as [Hnd Hnot]. simpl. split.
        -- constructor; [|exact Hnd].
           intro Hin. apply (Hnot _ Hin). left. reflexivity.
        -- intros n [E|Hn].
           ++ subst n. intro Hin.
              assert (existsb (String.eqb (name s)) seen = true)
                by (apply existsb_exists; exists (name s); split; [exact Hin|apply String.eqb_refl]).
              congruence.
           ++ intro Hin. apply (Hnot n Hn). right. exact Hin.
    + apply IH.
Qed.

(** after [unique_names] no name is used twice *)
Theorem unique_names_nodup : forall {A : Type} (name : A -> string) l,
    NoDup (names_of name (unique_names name l)).
Proof. intros A name l. exact (proj1 (unique_names_from_spec name l [])). Qed.

Theorem unique_names_length : forall {A : Type} (name : A -> string) l seen,
    length (unique_names_from name seen l) = length l.
Proof.
  intros A name. induction l as [|[s|] l IH]; intros seen; simpl; [reflexivity| |].
  - destruct (existsb _ _); simpl; rewrite IH; reflexivity.
  - rewrite IH. reflexivity.
Qed.

(** a sink is kept as it is or dropped; none is changed or added *)
Theorem unique_names_keeps : forall {A : Type} (name : A -> string) l seen o,
    In o (unique_names_from name seen l) -> o = None \/ In o l.
Proof.
  intros A name. induction l as [|o' l IH]; intros seen o H; simpl in H; [contradiction|].
  destruct o' as [s|].
  - destruct (existsb _ _).
    + destruct H as [<-|H]; [left; reflexivity|].
      destruct (IH _ _ H) as [E|E]; [left; exact E|right; right; exact E].
    + destruct H as [<-|H]; [right; left; reflexivity|].
      destruct (IH _ _ H) as [E|E]; [left; exact E|right; right; exact E].
  - destruct H as [<-|H]; [left; reflexivity|].
    destruct (IH _ _ H) as [E|E]; [left; exact E|right; right; exact E].
Qed.

End SinkRules.
