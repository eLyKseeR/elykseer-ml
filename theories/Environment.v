(**
      e L y K s e e R
*)

From Stdlib Require Import NArith PArith.
From Stdlib Require Import NArith.BinNat Lists.List Strings.String Program.Basics.

From Stdlib Require Import Sorting.Mergesort Sorting.Permutation Orders Arith.PeanoNat.

From LXR Require Import Assembly.
From LXR Require Import Configuration.
From LXR Require Import Conversion.
From LXR Require Import Cstdio.
From LXR Require Import Nchunks.
From LXR Require Import Store.
From LXR Require Import Tracer.

Import ListNotations.

Module Export Environment.

Open Scope N_scope.


Definition RecordEnvironment := Type.
Record environment (AB : Type) : RecordEnvironment :=
    mkenvironment
        { cur_assembly : assemblyinformation
        ; cur_buffer : AB
        ; econfig : configuration
        }.

Axiom cpp_mk_key256 : unit -> string.
Axiom cpp_mk_key128 : unit -> string.

Module Type ENV.
    Parameter AB : Type.
    Definition E : RecordEnvironment := environment AB.
    Axiom initial_environment : configuration -> E.
End ENV.
(* Print ENV. *)

Module EnvironmentWritable <: ENV.
    Definition AB := AssemblyPlainWritable.B.
    Definition E : RecordEnvironment := environment AB.
    Definition initial_environment (c : configuration) : E :=
        let (a,b) := AssemblyPlainWritable.create c in
        {| cur_assembly := a
         ; cur_buffer := b
         ; econfig := c
        |}.
    Definition recreate_assembly (e : environment AB) : environment AB :=
        let (a,b) := AssemblyPlainWritable.create (e.(econfig AB)) in
        {| cur_assembly := a; cur_buffer := b
        ;  econfig := e.(econfig AB)
        |}.
    Definition finalise_assembly (e0 : environment AB) : option (aid_t * keyinformation) :=
        let a0 := e0.(cur_assembly AB) in
        let apos := Assembly.apos a0 in
        conditionalTrace e0.(econfig AB).(trace) (N.ltb 0 apos) (* apos > 0 *)
        (Tracer.info) (Some ("finalising assembly " ++ short_aid a0.(aid) ++ " with apos = " ++ i2s (n2i apos))%string)
        (fun _ =>
            let (a,b) := Assembly.finish a0 e0.(cur_buffer AB) in
            let ki := {| pkey := cpp_mk_key256 tt
                       ; ivec := cpp_mk_key128 tt
                       ; localnchunks := Nchunks.to_positive (e0.(econfig AB).(Configuration.config_nchunks)) |} in
            optionalTrace e0.(econfig AB).(trace) (Assembly.encrypt a b ki)
            (Tracer.warning) (Some ("failed to encrypt assembly: " ++ short_aid a.(aid))%string)
            (fun _ => None)
            (Tracer.info) (Some ("encrypted assembly: " ++ short_aid a.(aid))%string)
            (fun '(a',b') =>
                let n := Assembly.extract e0.(econfig AB) a' b' in
                (* every chunk must be written, else the assembly cannot be recalled *)
                conditionalTrace e0.(econfig AB).(trace) (N.eqb n (Assembly.assemblysize (nchunks a')))
                (Tracer.info) None
                (fun _ => Some (a.(aid), ki))
                (Tracer.warning) (Some ("failed to write all chunks of assembly " ++ short_aid a.(aid) ++ ": " ++ i2s (n2i n) ++ " bytes written")%string)
                (fun _ => None)
            )
        )
        (Tracer.info) (Some ("not finalising empty assembly " ++ short_aid a0.(aid) ++ " with apos = "  ++ i2s (n2i apos))%string)
        (fun _ => None).
    
    Definition finalise_and_recreate_assembly (e0 : environment AB) : option (environment AB * (aid_t * keyinformation)) :=
        match finalise_assembly e0 with
        | None => None
        | Some ki =>
            Some (EnvironmentWritable.recreate_assembly e0, ki)
        end.
    
    (* None: the full assembly could not be finalised. Its buffer may already be encrypted in
       place, so the environment must not be used any further. *)
    Program Definition backup (e0 : environment AB) (fp : string) (fpos : N) (content : BufferPlain.buffer_t) : option (environment AB * (blockinformation * option (aid_t * keyinformation))) :=
        (* data is striped over the chunks: logical position i is stored in chunk (i mod n) at
           offset (i / n); the GCM tag occupies the last tag_len bytes of the last chunk, hence
           the last tag_len rows (tag_len * n logical bytes) are not available for data *)
        let nch := Nchunks.to_N e0.(econfig AB).(Configuration.config_nchunks) in
        let afree := (Assembly.assemblysize e0.(econfig AB).(Configuration.config_nchunks)) - e0.(cur_assembly AB).(apos) - Cstdio.tag_len * nch in
        let blen := BufferPlain.buffer_len content in
        let room := if afree <? blen then
                        match finalise_and_recreate_assembly e0 with
                        | None => None
                        | Some (e0', ki') => Some (Some ki', e0')
                        end
                    else Some (None, e0) in
        match room with
        | None => None
        | Some (ki, e1) =>
            let (a', bi) := Assembly.backup e1.(cur_assembly AB) e1.(cur_buffer AB) fpos content in
            Some ({| cur_assembly := a'
                   ; cur_buffer := e1.(cur_buffer AB)
                   ; econfig := e1.(econfig AB)
                  |}, (bi, ki))
        end.

End EnvironmentWritable.
(* Print EnvironmentWritable. *)

Module EnvironmentReadable <: ENV.
    Definition AB := AssemblyPlainSealed.B.
    Definition E : RecordEnvironment := environment AB.
    Definition initial_environment (c : configuration) : E :=
        let (a,b) := AssemblyPlainSealed.create c in
        {| cur_assembly := a
         ; cur_buffer := b
         ; econfig := c
        |}.
    Definition restore_assembly (c : configuration) (aid : aid_t) (ki : keyinformation) : option (environment AB) :=
        (* the assembly size is the one stored with its key, not the one configured now *)
        match Assembly.recall c {| nchunks := Nchunks.from_positive ki.(localnchunks); aid := aid; apos := 0 |} with
        | None => None
        | Some (a1, b1) =>
            match Assembly.decrypt a1 b1 ki with
            | None => None
            | Some (a2, b2) =>
                Some {| cur_assembly := a2; cur_buffer := b2; econfig := c |}
            end
        end.

End EnvironmentReadable.
(* Print EnvironmentReadable. *)

(** * The blocks of the files of a backup

    The block store lists (file name, block) pairs. [consolidate_files] groups them
    by file: per file the blocks are sorted by position in the file, numbered from 1
    and returned in reverse order (the highest position first); the files come in
    reverse order of their names. Blocks of the same position keep their order of
    appearance. It sorts once (n log n): a file at a time would be quadratic. *)

Module BlockKey <: TotalLeBool.
    Definition t : Type := (nat * (string * blockinformation))%type.

    (* the order of the result: file name descending, position descending, and
       later appearance first (the reverse of a stable ascending sort) *)
    Definition lex (c1 c2 : comparison) : comparison := match c1 with Eq => c2 | _ => c1 end.

    Definition cmp (a b : t) : comparison :=
        lex (String.compare (fst (snd b)) (fst (snd a)))
            (lex (N.compare (filepos (snd (snd b))) (filepos (snd (snd a))))
                 (Nat.compare (fst b) (fst a))).

    Definition leb (a b : t) : bool := match cmp a b with Gt => false | _ => true end.

    Lemma lex_opp : forall c1 c2, CompOpp (lex c1 c2) = lex (CompOpp c1) (CompOpp c2).
    Proof. intros [] c2; reflexivity. Qed.

    Lemma cmp_antisym : forall a b, cmp a b = CompOpp (cmp b a).
    Proof.
        intros a b. unfold cmp.
        rewrite (String.compare_antisym (fst (snd a)) (fst (snd b))),
                (N.compare_antisym (filepos (snd (snd a))) (filepos (snd (snd b)))),
                (Nat.compare_antisym (fst a) (fst b)).
        rewrite !lex_opp, !CompOpp_involutive. reflexivity.
    Qed.

    Lemma leb_total : forall a b, leb a b = true \/ leb b a = true.
    Proof.
        intros a b. unfold leb. rewrite (cmp_antisym a b).
        destruct (cmp b a); simpl; auto.
    Qed.
End BlockKey.

Module BlockSort := Mergesort.Sort BlockKey.

(** consecutive entries of the same file make one group *)
Fixpoint group_runs (l : list (string * blockinformation)) : list (string * list blockinformation) :=
    match l with
    | [] => []
    | (f, b) :: t =>
        match group_runs t with
        | (f', bs) :: gs => if String.eqb f f' then (f, b :: bs) :: gs else (f, [b]) :: (f', bs) :: gs
        | [] => [(f, [b])]
        end
    end.

(** the blocks get the numbers n, n-1, .., 1 *)
Fixpoint number_down (n : nat) (l : list blockinformation) : list blockinformation :=
    match l with
    | [] => []
    | b :: t =>
        {| blockid := Pos.of_nat n; bchecksum := bchecksum b; blocksize := blocksize b
         ; filepos := filepos b; blockaid := blockaid b; blockapos := blockapos b |}
        :: number_down (Nat.pred n) t
    end.

Definition consolidate_files (bis : list (string * blockinformation))
    : list (string * list blockinformation) :=
    let sorted := BlockSort.sort (List.combine (List.seq 0 (List.length bis)) bis) in
    List.map (fun g => (fst g, number_down (List.length (snd g)) (snd g)))
             (group_runs (List.map snd sorted)).

Lemma group_runs_blocks : forall l, List.flat_map snd (group_runs l) = List.map snd l.
Proof.
    induction l as [|[f b] t IH]; [reflexivity|]. simpl.
    destruct (group_runs t) as [|[f' bs] gs] eqn:E; simpl in *.
    - rewrite <- IH. reflexivity.
    - destruct (String.eqb f f'); simpl; rewrite <- IH; reflexivity.
Qed.

Lemma number_down_length : forall n l, List.length (number_down n l) = List.length l.
Proof. intros n l. revert n. induction l; simpl; auto. Qed.

Lemma number_down_ids : forall l n, List.length l = n ->
    List.map blockid (number_down n l) = List.map Pos.of_nat (List.rev (List.seq 1 n)).
Proof.
    induction l as [|b t IH]; intros n H; simpl in H; subst; [reflexivity|].
    rewrite List.seq_S, List.rev_app_distr. simpl. f_equal.
    exact (IH _ eq_refl).
Qed.

Lemma flat_map_number_len : forall G : list (string * list blockinformation),
    List.length (List.flat_map snd (List.map (fun g => (fst g, number_down (List.length (snd g)) (snd g))) G))
    = List.length (List.flat_map snd G).
Proof.
    induction G as [|g G IH]; simpl; [reflexivity|].
    rewrite !List.length_app, number_down_length, IH. reflexivity.
Qed.

(** no block is lost and none is added (they only get new numbers) *)
Theorem consolidate_files_blocks : forall bis,
    List.length (List.flat_map snd (consolidate_files bis)) = List.length bis.
Proof.
    intros bis. unfold consolidate_files. rewrite flat_map_number_len, group_runs_blocks.
    cbv zeta. rewrite !List.length_map.
    rewrite <- (Permutation_length (BlockSort.Permuted_sort (List.combine (List.seq 0 (List.length bis)) bis))).
    rewrite List.length_combine, List.length_seq. apply Nat.min_id.
Qed.

End Environment.