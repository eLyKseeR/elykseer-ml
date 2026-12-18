(**
      e L y K s e e R
*)

From Stdlib Require Import Program.
From Stdlib Require Import ZArith NArith PArith.
From Stdlib Require Import NArith.BinNat Lists.List Sorting.Permutation Strings.String Structures.OrderedTypeEx FSets.FMapList Lia.
From Stdlib Require Import Sorting.Mergesort Structures.Orders.

From Stdlib Require Strings.Ascii.
From LXR Require Import Cstdio Assembly Configuration Filesystem Nchunks Utilities.

Import ListNotations.

Module Export Distribution.

(*
            ┌───────────┐     ┌───────────┐   
            │           │     │           │   
            │   sink    ├─────┤   creds   │   
            │           │     │           │   
            └─────┬─────┘     └───────────┘   
                  │                           
                  │                           
     ┌────────────┴───┬───────────────┐       
     │                │               │       
┌────┴──────┐   ┌─────┴─────┐   ┌─────┴─────┐ 
│           │   │           │   │           │ 
│  s3sink   │   │  fssink   │   │ miniosink │ 
│           │   │           │   │           │ 
└───────────┘   └───────────┘   └───────────┘ 
                                              
*)

(*
  run: dune exec bin/lxr_distribute.exe -- -v -d PUT -n 16 -x ../elykseer.chunks -i $MYID -a $AID -c sinks.json 4 8

  the first sink receives the first 4 chunks, the second one the next 8 chunks

  layers:
  - per sink: the low-level access is axiomatic (Filesystem.v for FS, s3_* for S3);
    the decisions (already present, size checks, which codes are transient) are Coq code
  - plan: which chunk goes to which sink (pure, proved)
  - schedule: tries every planned chunk, retries transient failures with exponential
    backoff (pure, parameterised over the copy function and the clock, proved)
  - probe: what a sink still holds of a chunk, and which copies of a record to check
    how deeply (pure, proved); run by lxr_probe and lxr_audit
  - challenges: a program next to the data (lxr_respond) proves that it can read a
    chunk, without a download (pure, proved)
  - sourcing: which sink every chunk is fetched from, by measured time and cost, and
    what is tried when one fails (pure, proved); the sinks of a round run in parallel
*)

(* the configuration json

{
  "version": "1.0.0",
  "sinks": [
    {
        "type": "S3",
        "name": "s3_minio",
        "description": "minio storage cluster",
        "credentials": {
            "access-key": "01234-56789",
            "secret-key": "s3cr3t"
        },
        "access": {
            "bucket": "test",
            "prefix": "lxr",
            "host": "localhost",
            "port": "9000",
            "protocol": "https"
        }
    },
    {
        "type": "FS",
        "name": "fs_copy",
        "description": "filesystem copy",
        "credentials": {
            "user": "*",
            "group": "root",
            "permissions": "640"
        },
        "access": {
            "basepath": "/data/secure_stick"
        },
        "retry": { "max_attempts": 2, "base_delay_ms": 100, "max_delay_ms": 1000, "deadline_ms": 10000 }
    }
  ]
}

*)

Open Scope string_scope.
Open Scope nat_scope.
Open Scope bool_scope.

Module Export SMap := FMapList.Make String_as_OT.

(** * Results and retry policy *)

Inductive copy_result : Type :=
    | Copied                (* the chunk was copied *)
    | Present               (* the chunk was already at the target *)
    | Retry (code : Z)      (* transient failure, worth another attempt *)
    | Failed (code : Z).    (* permanent failure *)

Definition is_ok (r : copy_result) : bool :=
    match r with Copied | Present => true | _ => false end.

(* what a sink answers about a chunk *)
Inductive lookup (A : Type) : Type :=
    | Found (a : A)
    | Missing
    | Unreachable (code : Z).   (* no answer: nothing is known about the chunk *)
Arguments Found {A}.
Arguments Missing {A}.
Arguments Unreachable {A}.

Inductive direction : Type := PUT | GET.

Record retrypolicy : Type :=
    mkretrypolicy {
        max_attempts : nat;     (* at least one attempt is always made *)
        base_delay_ms : N;
        max_delay_ms : N;
        deadline_ms : N         (* time budget per chunk, from its first attempt *)
    }.

(* the size of a chunk file *)
Definition chunk_size : N := Assembly.chunksize_N.

(** * Sinks *)

Definition RecordSink := Type.
Record sink (CONN : Type) (CREDS : Type) : RecordSink :=
    mksink {
        name : string;
        creds : CREDS;
        connection : CONN;
        localchunks : string;   (* the local chunk directory; a key K resolves to localchunks/K *)
        retry : retrypolicy
    }.
Arguments name {CONN CREDS}.
Arguments creds {CONN CREDS}.
Arguments connection {CONN CREDS}.
Arguments localchunks {CONN CREDS}.
Arguments retry {CONN CREDS}.

Module Type SINK.
    (* chunk key relative to the chunk path: "ab/cd/<cid>.lxr" *)
    Definition K := string.
    Parameter CONN : Type.
    Parameter CREDS : Type.
    Definition Sink : RecordSink := sink CONN CREDS.
    Parameter init : configuration -> SMap.t string -> option Sink.
    (* local chunk -> sink *)
    Parameter put : K -> Sink -> (Sink * copy_result).
    (* sink -> local file *)
    Parameter get : K -> string (* local file *) -> Sink -> (Sink * copy_result).
    (* up to n randomly chosen chunks held by the sink *)
    Parameter list_n : N -> Sink -> (Sink * list K).
    (* the size of the chunk on the sink; nothing is transferred *)
    Parameter size : K -> Sink -> (Sink * lookup N).
    (* the digest of exactly length bytes of the chunk on the sink, from offset on:
       their SHA3, or with a tag key their tag (§ Tags); no local file is written *)
    Parameter hash_range : K -> string (* tag key; "": SHA3 *) -> N (* offset *) -> N (* length *) -> Sink -> (Sink * lookup string).
    (* removes the chunk from the sink; Present: there was none *)
    Parameter remove : K -> Sink -> (Sink * copy_result).
    (* a small object next to a chunk: local file -> sink *)
    Parameter put_side : K -> string (* local file *) -> Sink -> (Sink * copy_result).
    (* sink -> local file, only an object of that size: Found false is one of another *)
    Parameter get_side : K -> N (* size *) -> string (* local file *) -> Sink -> (Sink * lookup bool).
End SINK.

(* local failure codes; below the negated curl error codes (-1 .. -99) that S3 returns *)
Definition no_sink_dir : Z := (-1001)%Z.
Definition copy_failed : Z := (-1002)%Z.
Definition wrong_size : Z := (-1003)%Z.
Definition mkdir_failed : Z := (-1004)%Z.
Definition no_source : Z := (-1005)%Z.
Definition remove_failed : Z := (-1006)%Z.
(* -1007 is used by elykseer-base/s3access.ml *)
Definition read_failed : Z := (-1008)%Z.
Definition no_result : Z := (-1009)%Z.     (* a probe that did not report *)
Definition bad_hash : Z := (-1010)%Z.      (* a fetched chunk that differs from the record *)
Definition hedged_out : Z := (-1011)%Z.    (* a transfer given up: another sink was faster *)

(* note on the theorems per sink: file_exists, file_size, .. are pure functions here, so
   they state which checks guard a result, not how the disk changed between two calls *)

Definition local_path {C D : Type} (s : sink C D) (k : string) : string :=
    s.(localchunks) ++ "/" ++ k.

(* only check the size of an existing file: file_size of a missing one is undefined *)
Definition is_chunk_file (p : Filesystem.path) : bool :=
    Filesystem.Path.file_exists p && N.eqb (Filesystem.Path.file_size p) chunk_size.

(* a file of the wrong size (an interrupted copy) is in the way: remove it *)
Definition clear_partial (p : Filesystem.path) : bool :=
    negb (Filesystem.Path.file_exists p) || Filesystem.remove p.

Definition ensure_parent (p : Filesystem.path) : bool :=
    let dir := Filesystem.Path.parent p in
    Filesystem.Path.is_directory dir || Filesystem.create_directories dir.

(* closes the file and keeps the answer; a failed close is no answer *)
Definition close_with (f : Cstdio.fptr) (r : lookup string) : lookup string :=
    match Cstdio.fclose f with
    | Some _ => r
    | None => Unreachable read_failed
    end.

(* HMAC-SHA3-256 of a message, as hex (Elykseer_crypto) *)
Axiom hmac_sha3_256 : string (* key *) -> string (* message *) -> string.
(* HMAC-SHA3-256 over offset, length (8 bytes each, big endian) and the buffer
   (elykseer-base/curlio.ml) *)
Axiom buffer_mac : string (* key *) -> N (* offset *) -> N (* length *) -> BufferEncrypted.buffer_t -> string.

Definition buffer_digest (key : string) (offset len : N) (b : BufferEncrypted.buffer_t) : string :=
    if String.eqb key "" then BufferEncrypted.calc_checksum b else buffer_mac key offset len b.

(* the digest of exactly len bytes of a file; a short read is no answer *)
Definition digest_file_range (key p : string) (offset len : N) : lookup string :=
    match Cstdio.fopen p Cstdio.read_mode with
    | None => Unreachable read_failed
    | Some f =>
        match Cstdio.fseek f offset with
        | None => close_with f (Unreachable read_failed)
        | Some f' =>
            match Cstdio.fread f' len with
            | None => close_with f (Unreachable read_failed)
            | Some (n, b) =>
                close_with f (if N.eqb n len
                              then Found (buffer_digest key offset len (BufferEncrypted.from_buffer b))
                              else Unreachable read_failed)
            end
        end
    end.

(* the SHA3 *)
Definition hash_file_range (p : string) (offset len : N) : lookup string :=
    digest_file_range "" p offset len.

(* picks up to n elements of ls; rand i gives the i-th random number *)
Fixpoint sample {A : Set} (rand : N -> N) (n : nat) (ls : list A) : list A :=
    match n with
    | O => []
    | S n' =>
        match ls with
        | [] => []
        | x0 :: _ =>
            let i := N.to_nat (N.modulo (rand (N.of_nat n)) (N.of_nat (List.length ls))) in
            nth i ls x0 :: sample rand n' (take_list i ls ++ drop_list (S i) ls)
        end
    end.

Lemma sample_in : forall (A : Set) rand n (ls : list A) x,
    List.In x (sample rand n ls) -> List.In x ls.
Proof.
    intros A rand n; induction n; intros ls x H; simpl in H; [contradiction|].
    destruct ls as [|x0 r]; [contradiction|].
    destruct H as [H|H].
    - subst. apply nth_In.
      set (L := List.length (x0 :: r)).
      assert (HL : 0 < L) by (unfold L; simpl; lia).
      match goal with |- N.to_nat ?x < L =>
        assert (Hlt : (x < N.of_nat L)%N) by (apply N.mod_lt; lia);
        revert Hlt; generalize x; clearbody L; intros; lia end.
    - apply IHn in H. apply in_app_or in H. destruct H as [H|H].
      + eapply take_list_in; eauto.
      + eapply drop_list_in; eauto.
Qed.

(* tells a chunk from what is stored next to it *)
Definition is_chunk_name (n : string) : bool :=
    String.eqb (substring (String.length n - 4) 4 n) ".lxr".

(* Filesystem (local) Sink *)
Record fssink : Type :=
    mkfssink {
        fsbasepath: string;
    }.
Record fscredentials : Type :=
    mkfscredentials {
        fsuser: string;
    }.

Definition fs_default_retry : retrypolicy :=
    {| max_attempts := 2; base_delay_ms := 100; max_delay_ms := 1000; deadline_ms := 10000 |}.

Module FSSink <: SINK.
    Definition K := string.
    Definition CONN := fssink.
    Definition CREDS := fscredentials.
    Definition Sink : RecordSink := sink CONN CREDS.
    Definition init (c : configuration) (s : SMap.t string) : option Sink :=
        match SMap.find "basepath" s with
        | None => None
        | Some p => match SMap.find "user" s with
            | None => None
            | Some u =>
                let creds := {| fsuser := u |} in
                let conn := {| fsbasepath := p |} in
                match SMap.find "name" s with
                | None => None
                | Some n => Some {| name := n; creds := creds; connection := conn;
                                    localchunks := c.(path_chunks); retry := fs_default_retry |}
                end
            end
        end.

    Definition sink_path (s : Sink) (k : K) : string :=
        s.(connection).(fsbasepath) ++ "/" ++ k.

    (* two sink entries may share storage and are written in parallel: each writes its
       own temporary file and renames it, so a chunk appears complete or not at all *)
    Definition part_path (s : Sink) (k : K) : string :=
        sink_path s k ++ "." ++ Utilities.sha3_256 s.(name) ++ ".part".

    Definition atomic_copy (src tgt part : Filesystem.path) : copy_result :=
        if negb (ensure_parent tgt) then Retry mkdir_failed
        else if negb (clear_partial part) then Failed remove_failed
        else if negb (Filesystem.copy_file src part)
        then if clear_partial part then Retry copy_failed else Failed remove_failed
        else if Filesystem.rename part tgt then Copied
        else Retry copy_failed.

    (* a missing sink directory is not created: it may be an unmounted stick *)
    Definition put (k : K) (s : Sink) : (Sink * copy_result) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let src := Filesystem.Path.from_string (local_path s k) in
        let tgt := Filesystem.Path.from_string (sink_path s k) in
        let part := Filesystem.Path.from_string (part_path s k) in
        (s, if negb (Filesystem.Path.is_directory base) then Failed no_sink_dir
            else if is_chunk_file tgt then Present
            else if negb (is_chunk_file src) then Failed wrong_size
            (* replaces a file of the wrong size *)
            else atomic_copy src tgt part).

    Definition get (k : K) (file : string) (s : Sink) : (Sink * copy_result) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let src := Filesystem.Path.from_string (sink_path s k) in
        let tgt := Filesystem.Path.from_string file in
        (* a chunk that is already there needs no sink *)
        (s, if is_chunk_file tgt then Present
            else if negb (Filesystem.Path.is_directory base) then Failed no_sink_dir
            else if negb (Filesystem.Path.file_exists src) then Failed no_source
            else if negb (clear_partial tgt) then Failed remove_failed
            else if negb (ensure_parent tgt) then Retry mkdir_failed
            else if negb (Filesystem.copy_file src tgt) then Retry copy_failed
            else if N.eqb (Filesystem.Path.file_size tgt) chunk_size then Copied
            (* do not leave a copy of the wrong size behind *)
            else if Filesystem.remove tgt then Failed wrong_size
            else Failed remove_failed).

    (* the keys "ab/cd/<cid>.lxr" in the sink directory *)
    Definition list_keys (s : Sink) : list K :=
        let fname de := Filesystem.Path.to_string (Filesystem.Path.filename (Filesystem.Direntry.as_path de)) in
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        Filesystem.list_directory base [] (fun d1 acc1 =>
            if negb (Filesystem.Direntry.is_directory d1) then acc1 else
            Filesystem.list_directory (Filesystem.Direntry.as_path d1) acc1 (fun d2 acc2 =>
                if negb (Filesystem.Direntry.is_directory d2) then acc2 else
                Filesystem.list_directory (Filesystem.Direntry.as_path d2) acc2 (fun d3 acc3 =>
                    if Filesystem.Direntry.is_regular_file d3 && is_chunk_name (fname d3)
                    then (fname d1 ++ "/" ++ fname d2 ++ "/" ++ fname d3) :: acc3
                    else acc3))).

    Definition list_n (n : N) (s : Sink) : (Sink * list K) :=
        (s, sample Utilities.rnd (N.to_nat n) (list_keys s)).

    (* a missing sink directory says nothing about the chunk.
       shortcut: a chunk below a directory that cannot be read counts as Missing, as
       <filesystem> reports it; tell them apart once the bindings return the error *)
    Definition size (k : K) (s : Sink) : (Sink * lookup N) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let p := Filesystem.Path.from_string (sink_path s k) in
        (s, if negb (Filesystem.Path.is_directory base) then Unreachable no_sink_dir
            else if Filesystem.Path.is_regular_file p then Found (Filesystem.Path.file_size p)
            else Missing).

    Definition hash_range (k : K) (key : string) (offset len : N) (s : Sink) : (Sink * lookup string) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let p := Filesystem.Path.from_string (sink_path s k) in
        (s, if negb (Filesystem.Path.is_directory base) then Unreachable no_sink_dir
            else if Filesystem.Path.is_regular_file p then digest_file_range key (sink_path s k) offset len
            else Missing).

    Definition remove (k : K) (s : Sink) : (Sink * copy_result) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let p := Filesystem.Path.from_string (sink_path s k) in
        (s, if negb (Filesystem.Path.is_directory base) then Failed no_sink_dir
            else if negb (Filesystem.Path.file_exists p) then Present
            else if Filesystem.remove p then Copied
            else Failed remove_failed).

    Definition put_side (k : K) (file : string) (s : Sink) : (Sink * copy_result) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        (s, if negb (Filesystem.Path.is_directory base) then Failed no_sink_dir
            else atomic_copy (Filesystem.Path.from_string file) (Filesystem.Path.from_string (sink_path s k))
                             (Filesystem.Path.from_string (part_path s k))).

    Definition get_side (k : K) (len : N) (file : string) (s : Sink) : (Sink * lookup bool) :=
        let base := Filesystem.Path.from_string s.(connection).(fsbasepath) in
        let src := Filesystem.Path.from_string (sink_path s k) in
        let tgt := Filesystem.Path.from_string file in
        (s, if negb (Filesystem.Path.is_directory base) then Unreachable no_sink_dir
            else if negb (Filesystem.Path.is_regular_file src) then Missing
            else if negb (N.eqb (Filesystem.Path.file_size src) len) then Found false
            else if negb (clear_partial tgt) then Unreachable remove_failed
            else if negb (ensure_parent tgt) then Unreachable mkdir_failed
            else if Filesystem.copy_file src tgt then Found true
            else Unreachable copy_failed).

    Theorem put_copied_is_chunk : forall k s,
        snd (put k s) = Copied -> is_chunk_file (Filesystem.Path.from_string (local_path s k)) = true.
    Proof.
        intros k s; unfold put; simpl.
        repeat match goal with |- context [if ?b then _ else _] => destruct b eqn:? end;
          simpl; intro H; try discriminate; auto.
        all: match goal with H : negb ?b = false |- ?b = true => destruct b; [reflexivity | discriminate] end.
    Qed.

    (* only a full-size chunk on the sink counts as present *)
    Theorem put_present_is_chunk : forall k s,
        snd (put k s) = Present -> is_chunk_file (Filesystem.Path.from_string (sink_path s k)) = true.
    Proof.
        intros k s; unfold put, atomic_copy; simpl.
        repeat match goal with |- context [if ?b then _ else _] => destruct b eqn:? end;
          simpl; intro H; try discriminate; auto.
    Qed.

    Theorem get_copied_size : forall k file s,
        snd (get k file s) = Copied ->
        Filesystem.Path.file_size (Filesystem.Path.from_string file) = chunk_size.
    Proof.
        intros k file s; unfold get; simpl.
        repeat match goal with |- context [if ?b then _ else _] => destruct b eqn:? end;
          simpl; intro H; try discriminate.
        apply N.eqb_eq; assumption.
    Qed.

    Theorem get_present_is_chunk : forall k file s,
        snd (get k file s) = Present -> is_chunk_file (Filesystem.Path.from_string file) = true.
    Proof.
        intros k file s; unfold get; simpl.
        repeat match goal with |- context [if ?b then _ else _] => destruct b eqn:? end;
          simpl; intro H; try discriminate; auto.
    Qed.

    Theorem list_n_from_sink : forall n s k,
        List.In k (snd (list_n n s)) -> List.In k (list_keys s).
    Proof. intros n s k; apply sample_in. Qed.
End FSSink.

(** * Object sinks: a chunk is an object that a low-level transport reaches *)

Definition is_2xx (code : Z) : bool := (200 <=? code)%Z && (code <? 300)%Z.

(* HTTP (S3, WebDAV): curl errors, 5xx, 429 and 408 are transient; other codes
   outside 2xx are permanent *)
Definition s3_result (code : Z) : copy_result :=
    if is_2xx code then Copied
    else if (code <? 0)%Z || (500 <=? code)%Z || (code =? 429)%Z || (code =? 408)%Z then Retry code
    else Failed code.

Definition http_absent (code : Z) : bool := (code =? 404)%Z.

(* SFTP and IMAP through curl: 2xx on success (404: the message is not there), else a
   negated curl error code. A refused login or host key, a refused access, a missing
   object and an unusable URL do not go away by trying again *)
Definition curl_permanent : list Z := [(-1)%Z; (-3)%Z; (-9)%Z; (-51)%Z; (-60)%Z; (-67)%Z; (-78)%Z].
Definition curl_result (code : Z) : copy_result :=
    if List.existsb (Z.eqb code) curl_permanent then Failed code else s3_result code.
Definition curl_absent (code : Z) : bool := (code =? 404)%Z || (code =? -78)%Z.

(* the exit status of rclone: 3 and 4 are a missing directory or file; usage errors,
   fatal errors, exceeded limits and a missing program (127) are permanent *)
Definition rclone_permanent : list Z := [2%Z; 3%Z; 4%Z; 6%Z; 7%Z; 8%Z; 10%Z; 127%Z].
Definition rclone_result (code : Z) : copy_result :=
    if (code =? 0)%Z then Copied
    else if List.existsb (Z.eqb code) rclone_permanent then Failed code
    else Retry code.
Definition rclone_absent (code : Z) : bool := (code =? 3)%Z || (code =? 4)%Z.

(* what an answer says about an object *)
Definition object_lookup {A : Type} (result : Z -> copy_result) (absent : Z -> bool) (code : Z) (a : A) : lookup A :=
    if is_ok (result code) then Found a
    else if absent code then Missing
    else Unreachable code.

Definition s3_lookup {A : Type} (code : Z) (a : A) : lookup A := object_lookup s3_result http_absent code a.

Definition s3_default_retry : retrypolicy :=
    {| max_attempts := 5; base_delay_ms := 500; max_delay_ms := 30000; deadline_ms := 600000 |}.

Module Type TRANSPORT.
    Parameter CONN : Type.
    Parameter CREDS : Type.
    Parameter init : configuration -> SMap.t string -> option (sink CONN CREDS).
    (* the name of the object of a chunk key *)
    Parameter resource : CONN -> string (* key *) -> string.
    (* uploads the local file; atomic, through the temporary name where the protocol
       needs one *)
    Parameter put : CONN -> CREDS -> string (* resource *) -> string (* temporary *) -> string (* local file *) -> Z.
    (* writes the local file only on success *)
    Parameter get : CONN -> CREDS -> string -> string (* local file *) -> Z.
    (* the status and the size of the object *)
    Parameter head : CONN -> CREDS -> string -> Z * N.
    (* the status, the number of bytes received and their digest (SHA3, or the tag
       with a tag key); nothing is written *)
    Parameter range : CONN -> CREDS -> string -> string (* tag key *) -> N (* offset *) -> N (* length *) -> Z * (N * string).
    Parameter delete : CONN -> CREDS -> string -> Z.
    (* the chunk keys held *)
    Parameter list : CONN -> CREDS -> Datatypes.list string.
    Parameter result : Z -> copy_result.
    Parameter absent : Z -> bool.
    (* true: a put would add a second object, so a chunk of the right size stays *)
    Parameter skip_present : bool.
End TRANSPORT.

Module ObjectSink (T : TRANSPORT) <: SINK.
    Definition K := string.
    Definition CONN := T.CONN.
    Definition CREDS := T.CREDS.
    Definition Sink : RecordSink := sink CONN CREDS.
    Definition init := T.init.

    Definition resource (s : Sink) (k : K) : string := T.resource s.(connection) k.
    Definition part_resource (s : Sink) (k : K) : string :=
        resource s k ++ "." ++ Utilities.sha3_256 s.(name) ++ ".part".

    Definition size (k : K) (s : Sink) : (Sink * lookup N) :=
        let '(code, n) := T.head s.(connection) s.(creds) (resource s k) in
        (s, object_lookup T.result T.absent code n).

    Definition held (k : K) (s : Sink) : bool :=
        match snd (size k s) with Found n => N.eqb n chunk_size | _ => false end.

    Definition upload (k : K) (s : Sink) : copy_result :=
        T.result (T.put s.(connection) s.(creds) (resource s k) (part_resource s k) (local_path s k)).

    (* shortcut: without skip_present there is no check whether the object is already
       there (needs a request); a put overwrites it with the same content *)
    Definition put (k : K) (s : Sink) : (Sink * copy_result) :=
        (s, if negb (is_chunk_file (Filesystem.Path.from_string (local_path s k))) then Failed wrong_size
            else if T.skip_present then (if held k s then Present else upload k s)
            else upload k s).

    Definition get (k : K) (file : string) (s : Sink) : (Sink * copy_result) :=
        let p := Filesystem.Path.from_string file in
        (s, if is_chunk_file p then Present
            else if negb (clear_partial p) then Failed remove_failed
            else match T.result (T.get s.(connection) s.(creds) (resource s k) file) with
                 | Copied =>
                     if N.eqb (Filesystem.Path.file_size p) chunk_size then Copied
                     (* a short download is transient; do not leave it behind *)
                     else if Filesystem.remove p then Retry copy_failed
                     else Failed remove_failed
                 | r => r
                 end).

    Definition list_n (n : N) (s : Sink) : (Sink * Datatypes.list K) :=
        (s, sample Utilities.rnd (N.to_nat n) (T.list s.(connection) s.(creds))).

    (* a server that ignores the range, or a short answer, does not give len bytes *)
    Definition hash_range (k : K) (key : string) (offset len : N) (s : Sink) : (Sink * lookup string) :=
        let '(code, (n, h)) := T.range s.(connection) s.(creds) (resource s k) key offset len in
        (s, match object_lookup T.result T.absent code h with
            | Found h' => if N.eqb n len then Found h' else Unreachable read_failed
            | r => r
            end).

    Definition delete_result (code : Z) : copy_result :=
        if is_ok (T.result code) then Copied
        else if T.absent code then Present
        else T.result code.

    (* asks first: protocols do not agree on how removing a missing object fails *)
    Definition remove (k : K) (s : Sink) : (Sink * copy_result) :=
        (s, match snd (size k s) with
            | Missing => Present
            | Unreachable c => match T.result c with Retry x => Retry x | _ => Failed c end
            | Found _ => delete_result (T.delete s.(connection) s.(creds) (resource s k))
            end).

    (* where a put would add a second object, the old one is removed first. The upload
       is not bound with let: the extracted code would run it before the removal *)
    Definition send_side (k : K) (file : string) (s : Sink) : copy_result :=
        T.result (T.put s.(connection) s.(creds) (resource s k) (part_resource s k) file).

    Definition put_side (k : K) (file : string) (s : Sink) : (Sink * copy_result) :=
        (s, if negb T.skip_present then send_side k file s
            else match snd (remove k s) with
                 | Copied | Present => send_side k file s
                 | r => r
                 end).

    (* asks for the size first, so that a sink cannot send more than expected *)
    Definition get_side (k : K) (len : N) (file : string) (s : Sink) : (Sink * lookup bool) :=
        (s, match snd (size k s) with
            | Missing => Missing
            | Unreachable c => Unreachable c
            | Found n =>
                if negb (N.eqb n len) then Found false
                else if negb (clear_partial (Filesystem.Path.from_string file)) then Unreachable remove_failed
                else object_lookup T.result T.absent (T.get s.(connection) s.(creds) (resource s k) file) true
            end).

    Theorem put_copied_is_chunk : forall k s,
        snd (put k s) = Copied -> is_chunk_file (Filesystem.Path.from_string (local_path s k)) = true.
    Proof.
        intros k s; unfold put; simpl.
        destruct (is_chunk_file _); simpl; auto; discriminate.
    Qed.

    Theorem get_copied_size : forall k file s,
        snd (get k file s) = Copied ->
        Filesystem.Path.file_size (Filesystem.Path.from_string file) = chunk_size.
    Proof.
        intros k file s; unfold get; simpl.
        destruct (is_chunk_file _); [discriminate|].
        destruct (clear_partial _); simpl; [|discriminate].
        destruct (T.result _); try discriminate; auto.
        destruct (N.eqb _ _) eqn:E; [intros _; apply N.eqb_eq; assumption|].
        destruct (Filesystem.remove _); discriminate.
    Qed.

    (* an object is only reported as gone if the sink had none or took the removal *)
    Theorem remove_ok : forall k s,
        is_ok (snd (remove k s)) = true ->
        snd (size k s) = Missing
        \/ is_ok (delete_result (T.delete s.(connection) s.(creds) (resource s k))) = true.
    Proof.
        intros k s; unfold remove; simpl.
        destruct (snd (size k s)) as [n| |c]; auto.
        destruct (T.result c); discriminate.
    Qed.
End ObjectSink.

(* the region that signs an S3 request *)
Fixpoint split_on (sep : Ascii.ascii) (s : string) : list string :=
    match s with
    | EmptyString => [EmptyString]
    | String c s' =>
        let r := split_on sep s' in
        if Ascii.eqb c sep then EmptyString :: r
        else match r with
             | h :: t => String c h :: t
             | [] => [String c EmptyString]
             end
    end.

Definition all_chars (f : Ascii.ascii -> bool) : string -> bool :=
    fix go (s : string) : bool :=
        match s with EmptyString => true | String c s' => f c && go s' end.

Definition ch_dash : Ascii.ascii := Ascii.ascii_of_nat 45.
Definition ch_dot : Ascii.ascii := Ascii.ascii_of_nat 46.

(* "eu-west-3", "us-west-004": two letters, words, a number *)
Definition is_region (label : string) : bool :=
    match split_on ch_dash label with
    | cc :: rest =>
        let is_lower c := (97 <=? Ascii.nat_of_ascii c) && (Ascii.nat_of_ascii c <=? 122) in
        let is_digit c := (48 <=? Ascii.nat_of_ascii c) && (Ascii.nat_of_ascii c <=? 57) in
        (2 <=? List.length rest) && (String.length cc =? 2) && all_chars is_lower cc
        && (let digits := List.last rest EmptyString in
            negb (String.eqb digits EmptyString) && all_chars is_digit digits)
        && List.forallb (fun w => negb (String.eqb w EmptyString)) rest
    | [] => false
    end.

(* the region that signs a request: the label of the host that names one
   (s3.eu-west-3.amazonaws.com), else the default of S3 servers *)
Definition extract_s3_region (host : string) : string :=
    match List.find is_region (split_on ch_dot host) with
    | Some r => r
    | None => "us-east-1"
    end.

(* a region that is not the default is a label of the host that is_region accepts *)
Theorem extract_s3_region_label : forall host,
    extract_s3_region host = "us-east-1" \/
    (List.In (extract_s3_region host) (split_on ch_dot host) /\ is_region (extract_s3_region host) = true).
Proof.
    intros host. unfold extract_s3_region.
    destruct (List.find is_region (split_on ch_dot host)) as [r|] eqn:E; [|left; reflexivity].
    right. split.
    - apply List.find_some in E as [Hin _]. exact Hin.
    - apply List.find_some in E as [_ Hr]. exact Hr.
Qed.

Example extract_s3_region_aws : extract_s3_region "mybucket.s3.eu-west-3.amazonaws.com" = "eu-west-3".
Proof. reflexivity. Qed.
Example extract_s3_region_b2 : extract_s3_region "s3.us-west-004.backblazeb2.com" = "us-west-004".
Proof. reflexivity. Qed.
Example extract_s3_region_default : extract_s3_region "s3.example.com" = "us-east-1".
Proof. reflexivity. Qed.
Example extract_s3_region_ip : extract_s3_region "127.0.0.1" = "us-east-1".
Proof. reflexivity. Qed.

(* S3 Sink *)
Record s3sink : Type :=
    mks3sink {
        s3protocol: string;
        s3host: string;
        s3port: string;
        s3bucket : string;
        s3prefix : string;
    }.
Record s3credentials : Type :=
    mks3credentials {
        s3user: string;
        s3password: string;
    }.

(* low-level S3 access (elykseer-base/s3access.ml); return the HTTP status code,
   or a negated curl error code *)
Axiom s3_put_object : s3sink -> s3credentials -> string (* resource *) -> string (* local file *) -> Z.
(* writes the local file only on an HTTP success *)
Axiom s3_get_object : s3sink -> s3credentials -> string (* resource *) -> string (* local file *) -> Z.
(* the object names below the prefix *)
Axiom s3_list_objects : s3sink -> s3credentials -> string (* prefix *) -> list string.
(* HEAD: the status and the size of the object *)
Axiom s3_head_object : s3sink -> s3credentials -> string (* resource *) -> Z * N.
(* GET with a Range header: the status, the number of bytes received and their SHA3 *)
Axiom s3_get_range : s3sink -> s3credentials -> string (* resource *) -> string (* tag key *) -> N (* offset *) -> N (* length *) -> Z * (N * string).
Axiom s3_delete_object : s3sink -> s3credentials -> string (* resource *) -> Z.

(* the sink of a configuration: "name" and the entries that conn and creds need *)
Definition make_sink {C D : Type} (c : configuration) (s : SMap.t string) (policy : retrypolicy)
    (conn : option C) (cred : option D) : option (sink C D) :=
    match SMap.find "name" s, conn, cred with
    | Some n, Some x, Some y => Some {| name := n; creds := y; connection := x;
                                        localchunks := c.(path_chunks); retry := policy |}
    | _, _, _ => None
    end.

Definition field (s : SMap.t string) (k : string) {A : Type} (f : string -> option A) : option A :=
    match SMap.find k s with Some v => f v | None => None end.

Module S3Transport <: TRANSPORT.
    Definition CONN := s3sink.
    Definition CREDS := s3credentials.
    Definition init (c : configuration) (s : SMap.t string) : option (sink CONN CREDS) :=
        make_sink c s s3_default_retry
            (field s "protocol" (fun prot => field s "host" (fun h => field s "port" (fun port =>
             field s "bucket" (fun b => field s "prefix" (fun prefix =>
             Some {| s3protocol := prot; s3host := h; s3port := port; s3bucket := b; s3prefix := prefix |}))))))
            (field s "access" (fun u => field s "secret" (fun p => Some {| s3user := u; s3password := p |}))).
    Definition resource (c : CONN) (k : string) : string := "/" ++ c.(s3prefix) ++ "/" ++ k.
    (* an S3 PUT is atomic *)
    Definition put (c : CONN) (d : CREDS) (r _tmp file : string) : Z := s3_put_object c d r file.
    Definition get := s3_get_object.
    Definition head := s3_head_object.
    Definition range := s3_get_range.
    Definition delete := s3_delete_object.
    Definition list (c : CONN) (d : CREDS) := s3_list_objects c d c.(s3prefix).
    Definition result := s3_result.
    Definition absent := http_absent.
    Definition skip_present := false.
End S3Transport.
Module S3Sink := ObjectSink S3Transport.

(* WebDAV Sink *)
Record davsink : Type :=
    mkdavsink {
        davprotocol : string;
        davhost : string;
        davport : string;
        davbase : string;       (* the collection of the chunks; "" is the root *)
    }.
Record davcredentials : Type :=
    mkdavcredentials {
        davuser : string;
        davpassword : string;
    }.

(* low-level WebDAV access (elykseer-base/davaccess.ml); return the HTTP status code,
   or a negated curl error code. dav_put uploads to the temporary resource, creating
   collections as needed, and moves it to the resource *)
Axiom dav_put : davsink -> davcredentials -> string -> string -> string -> Z.
Axiom dav_get : davsink -> davcredentials -> string -> string -> Z.
Axiom dav_head : davsink -> davcredentials -> string -> Z * N.
Axiom dav_range : davsink -> davcredentials -> string -> string (* tag key *) -> N -> N -> Z * (N * string).
Axiom dav_delete : davsink -> davcredentials -> string -> Z.
Axiom dav_list : davsink -> davcredentials -> list string.

Module DavTransport <: TRANSPORT.
    Definition CONN := davsink.
    Definition CREDS := davcredentials.
    Definition init (c : configuration) (s : SMap.t string) : option (sink CONN CREDS) :=
        make_sink c s s3_default_retry
            (field s "protocol" (fun prot => field s "host" (fun h => field s "port" (fun port =>
             field s "basepath" (fun b =>
             Some {| davprotocol := prot; davhost := h; davport := port; davbase := b |})))))
            (field s "user" (fun u => field s "password" (fun p => Some {| davuser := u; davpassword := p |}))).
    Definition resource (c : CONN) (k : string) : string := c.(davbase) ++ "/" ++ k.
    Definition put := dav_put.
    Definition get := dav_get.
    Definition head := dav_head.
    Definition range := dav_range.
    Definition delete := dav_delete.
    Definition list := dav_list.
    Definition result := s3_result.
    Definition absent := http_absent.
    Definition skip_present := false.
End DavTransport.
Module DavSink := ObjectSink DavTransport.

(* SFTP Sink *)
Record sftpsink : Type :=
    mksftpsink {
        sftphost : string;
        sftpport : string;
        sftpbase : string;      (* absolute path of the chunks on the server *)
        sftpknownhosts : string; (* "": the host key is not checked (insecure) *)
    }.
Record sftpcredentials : Type :=
    mksftpcredentials {
        sftpuser : string;
        sftpkeyfile : string;   (* private key; "": none *)
        sftppassphrase : string;
        sftppassword : string;  (* "": none *)
    }.

(* low-level SFTP access (elykseer-base/sftpaccess.ml); 200 on success, or a negated
   curl error code. sftp_put uploads to the temporary path and renames it *)
Axiom sftp_put : sftpsink -> sftpcredentials -> string -> string -> string -> Z.
Axiom sftp_get : sftpsink -> sftpcredentials -> string -> string -> Z.
Axiom sftp_head : sftpsink -> sftpcredentials -> string -> Z * N.
Axiom sftp_range : sftpsink -> sftpcredentials -> string -> string (* tag key *) -> N -> N -> Z * (N * string).
Axiom sftp_delete : sftpsink -> sftpcredentials -> string -> Z.
Axiom sftp_list : sftpsink -> sftpcredentials -> list string.

Module SftpTransport <: TRANSPORT.
    Definition CONN := sftpsink.
    Definition CREDS := sftpcredentials.
    Definition init (c : configuration) (s : SMap.t string) : option (sink CONN CREDS) :=
        make_sink c s s3_default_retry
            (field s "host" (fun h => field s "port" (fun port => field s "basepath" (fun b =>
             field s "known-hosts" (fun kh =>
             Some {| sftphost := h; sftpport := port; sftpbase := b; sftpknownhosts := kh |})))))
            (field s "user" (fun u => field s "identity-file" (fun i => field s "passphrase" (fun pp =>
             field s "password" (fun p =>
             Some {| sftpuser := u; sftpkeyfile := i; sftppassphrase := pp; sftppassword := p |}))))).
    Definition resource (c : CONN) (k : string) : string := c.(sftpbase) ++ "/" ++ k.
    Definition put := sftp_put.
    Definition get := sftp_get.
    Definition head := sftp_head.
    Definition range := sftp_range.
    Definition delete := sftp_delete.
    Definition list := sftp_list.
    Definition result := curl_result.
    Definition absent := curl_absent.
    Definition skip_present := false.
End SftpTransport.
Module SftpSink := ObjectSink SftpTransport.

(* rclone Sink: any remote that rclone is configured for *)
Record rclonesink : Type :=
    mkrclonesink {
        rcremote : string;      (* name of the remote, as in the configuration of rclone *)
        rcpath : string;
        rcconfig : string;      (* configuration file of rclone; "": its default *)
    }.

(* rclone runs as a program (elykseer-base/rcloneaccess.ml); its exit status.
   rclone_put copies to the temporary object and moves it. The credentials are
   those in the configuration of rclone *)
Axiom rclone_put : rclonesink -> unit -> string -> string -> string -> Z.
Axiom rclone_get : rclonesink -> unit -> string -> string -> Z.
Axiom rclone_head : rclonesink -> unit -> string -> Z * N.
Axiom rclone_range : rclonesink -> unit -> string -> string (* tag key *) -> N -> N -> Z * (N * string).
Axiom rclone_delete : rclonesink -> unit -> string -> Z.
Axiom rclone_list : rclonesink -> unit -> list string.

Module RcloneTransport <: TRANSPORT.
    Definition CONN := rclonesink.
    Definition CREDS := unit.
    Definition init (c : configuration) (s : SMap.t string) : option (sink CONN CREDS) :=
        make_sink c s s3_default_retry
            (field s "remote" (fun r => field s "path" (fun p => field s "config" (fun f =>
             Some {| rcremote := r; rcpath := p; rcconfig := f |}))))
            (Some tt).
    Definition resource (c : CONN) (k : string) : string :=
        c.(rcremote) ++ ":" ++ (if String.eqb c.(rcpath) "" then k else c.(rcpath) ++ "/" ++ k).
    Definition put := rclone_put.
    Definition get := rclone_get.
    Definition head := rclone_head.
    Definition range := rclone_range.
    Definition delete := rclone_delete.
    Definition list := rclone_list.
    Definition result := rclone_result.
    Definition absent := rclone_absent.
    Definition skip_present := false.
End RcloneTransport.
Module RcloneSink := ObjectSink RcloneTransport.

(* IMAP Sink: one message per chunk in a mailbox, found by its subject *)
Record imapsink : Type :=
    mkimapsink {
        imapprotocol : string;
        imaphost : string;
        imapport : string;
        imapmailbox : string;   (* must exist *)
        imapprefix : string;
    }.
Record imapcredentials : Type :=
    mkimapcredentials {
        imapuser : string;
        imappassword : string;
    }.

(* low-level IMAP access (elykseer-base/imapaccess.ml); 200 on success, 404 if there is
   no message with the subject, or a negated curl error code. imap_put appends a
   message (atomic), imap_delete removes only the messages with that subject *)
Axiom imap_put : imapsink -> imapcredentials -> string (* subject *) -> string (* local file *) -> Z.
Axiom imap_get : imapsink -> imapcredentials -> string -> string -> Z.
Axiom imap_head : imapsink -> imapcredentials -> string -> Z * N.
Axiom imap_range : imapsink -> imapcredentials -> string -> string (* tag key *) -> N -> N -> Z * (N * string).
Axiom imap_delete : imapsink -> imapcredentials -> string -> Z.
Axiom imap_list : imapsink -> imapcredentials -> list string.

Module ImapTransport <: TRANSPORT.
    Definition CONN := imapsink.
    Definition CREDS := imapcredentials.
    Definition init (c : configuration) (s : SMap.t string) : option (sink CONN CREDS) :=
        (* slow: a longer deadline *)
        make_sink c s {| max_attempts := 4; base_delay_ms := 1000; max_delay_ms := 30000; deadline_ms := 900000 |}
            (field s "protocol" (fun prot => field s "host" (fun h => field s "port" (fun port =>
             field s "mailbox" (fun m => field s "prefix" (fun prefix =>
             Some {| imapprotocol := prot; imaphost := h; imapport := port; imapmailbox := m; imapprefix := prefix |}))))))
            (field s "user" (fun u => field s "password" (fun p => Some {| imapuser := u; imappassword := p |}))).
    (* the brackets keep one prefix from matching another *)
    Definition resource (c : CONN) (k : string) : string := "[" ++ c.(imapprefix) ++ "/" ++ k ++ "]".
    Definition put (c : CONN) (d : CREDS) (r _tmp file : string) : Z := imap_put c d r file.
    Definition get := imap_get.
    Definition head := imap_head.
    Definition range := imap_range.
    Definition delete := imap_delete.
    Definition list := imap_list.
    Definition result := curl_result.
    Definition absent := curl_absent.
    (* an APPEND would add a second message *)
    Definition skip_present := true.
End ImapTransport.
Module ImapSink := ObjectSink ImapTransport.

Section Typing.

Inductive sink_type : Type :=
    | S3:     S3Sink.Sink -> sink_type
    | FS:     FSSink.Sink -> sink_type
    | DAV:    DavSink.Sink -> sink_type
    | SFTP:   SftpSink.Sink -> sink_type
    | RCLONE: RcloneSink.Sink -> sink_type
    | IMAP:   ImapSink.Sink -> sink_type.

End Typing.

(* the record of a distribution refers to a sink by its name *)
Definition sink_name (s : sink_type) : string :=
    match s with
    | S3 x => x.(name) | FS x => x.(name) | DAV x => x.(name)
    | SFTP x => x.(name) | RCLONE x => x.(name) | IMAP x => x.(name)
    end.

(** * Plan: which chunk goes to which sink *)

Section Plan.
Open Scope list_scope.

(* the chunk key "ab/cd/<cid>.lxr" (same layout as chunk_identifier_path) *)
Definition chunk_key_of_cid (cid : string) : string :=
    let n := String.length cid in
    substring (n - 2) 2 cid ++ "/" ++ substring (n - 4) 2 cid ++ "/" ++ cid ++ ".lxr".

Definition enumerate_chunk_keys (c : configuration) (aid : aid_t) (nchunks : Nchunks.t) : list string :=
    List.map (fun cid => chunk_key_of_cid (chunk_identifier c aid cid))
             (Utilities.make_list (Nchunks.to_positive nchunks)).

Fixpoint distribute_aux {A : Set} (rep : list A) (ws : list nat) : list (list A) :=
    match ws with
    | [] => []
    | w :: ws' => take_list w rep :: distribute_aux (drop_list w rep) ws'
    end.

(* group i gets min w_i n consecutive keys of the keys repeated (a window on a ring):
   a sum of weights above n stores keys on several sinks *)
Definition distribute_by_weight {A : Set} (ks : list A) (ws0 : list N) : list (list A) :=
    let n := List.length ks in
    let ws := List.map (fun w => Nat.min (N.to_nat w) n) ws0 in
    distribute_aux (List.concat (List.repeat ks (List.length ws))) ws.

(* one weight per sink, and together they reach every chunk *)
Definition valid_weights (nsinks : nat) (n : N) (ws : list N) : bool :=
    Nat.eqb (List.length ws) nsinks && N.leb n (List.fold_right N.add 0%N ws).

Definition plan {S : Type} {A : Set} (sinks : list S) (ws : list N) (ks : list A) : option (list (S * list A)) :=
    if valid_weights (List.length sinks) (N.of_nat (List.length ks)) ws
    then Some (List.combine sinks (distribute_by_weight ks ws))
    else None.

Lemma distribute_aux_concat : forall (A : Set) ws (rep : list A),
    List.concat (distribute_aux rep ws) = take_list (List.list_sum ws) rep.
Proof.
    intros A ws; induction ws as [|w ws IH]; intro rep; simpl.
    - destruct rep; reflexivity.
    - rewrite IH, take_list_add; reflexivity.
Qed.

Lemma distribute_aux_sizes : forall (A : Set) n ws (rep : list A),
    (forall w, List.In w ws -> w <= n) -> n * List.length ws <= List.length rep ->
    List.map (@List.length A) (distribute_aux rep ws) = ws.
Proof.
    intros A n ws; induction ws as [|w ws IH]; intros rep Hw Hl; simpl; auto.
    simpl List.length in Hl. rewrite Nat.mul_succ_r in Hl.
    assert (w <= n) by (apply Hw; left; auto).
    rewrite take_list_length, IH.
    - f_equal. lia.
    - intros; apply Hw; right; auto.
    - rewrite drop_list_length. lia.
Qed.

Lemma distribute_aux_in : forall (A : Set) ws (rep : list A) g x,
    List.In g (distribute_aux rep ws) -> List.In x g -> List.In x rep.
Proof.
    intros A ws; induction ws as [|w ws IH]; intros rep g x Hg Hx; simpl in Hg; [contradiction|].
    destruct Hg as [Hg|Hg].
    - subst; eapply take_list_in; eauto.
    - eapply drop_list_in, IH; eauto.
Qed.

Lemma concat_repeat_length : forall (A : Set) (ks : list A) c,
    List.length (List.concat (List.repeat ks c)) = c * List.length ks.
Proof.
    intros A ks c; induction c; simpl; auto.
    rewrite length_app, IHc; reflexivity.
Qed.

Theorem distribute_group_sizes : forall (A : Set) (ks : list A) ws,
    List.map (@List.length A) (distribute_by_weight ks ws)
    = List.map (fun w => Nat.min (N.to_nat w) (List.length ks)) ws.
Proof.
    intros. unfold distribute_by_weight.
    apply distribute_aux_sizes with (n := List.length ks).
    - intros w Hw. apply in_map_iff in Hw. destruct Hw as [w' [<- _]]. lia.
    - rewrite concat_repeat_length. lia.
Qed.

Lemma sum_min_ge : forall n ws,
    Nat.min n (List.list_sum (List.map N.to_nat ws))
    <= List.list_sum (List.map (fun w => Nat.min (N.to_nat w) n) ws).
Proof.
    intros n ws; induction ws as [|w ws IH]; simpl; lia.
Qed.

Lemma sum_N_nat : forall ws,
    N.to_nat (List.fold_right N.add 0%N ws) = List.list_sum (List.map N.to_nat ws).
Proof.
    intros ws; induction ws as [|w ws IH]; simpl; auto.
    rewrite N2Nat.inj_add, IH; reflexivity.
Qed.

Theorem distribute_covers : forall (A : Set) (ks : list A) ws k,
    (N.of_nat (List.length ks) <= List.fold_right N.add 0%N ws)%N ->
    List.In k ks -> exists g, List.In g (distribute_by_weight ks ws) /\ List.In k g.
Proof.
    intros A ks ws k Hsum Hk.
    assert (Hsum' : List.length ks <= N.to_nat (List.fold_right N.add 0%N ws)) by lia.
    rewrite sum_N_nat in Hsum'. clear Hsum. rename Hsum' into Hsum.
    assert (Hc : List.In k (List.concat (distribute_by_weight ks ws))).
    { unfold distribute_by_weight. rewrite distribute_aux_concat, length_map.
      pose proof (sum_min_ge (List.length ks) ws) as Hm.
      destruct ws as [|w ws]; simpl in Hsum, Hm.
      - destruct ks; simpl in *; [contradiction | lia].
      - simpl List.repeat. simpl List.concat. simpl List.map. simpl List.list_sum.
        rewrite take_list_app_ge by lia. apply in_or_app; left; auto. }
    apply in_concat in Hc. destruct Hc as [g [Hg Hkg]]. exists g; auto.
Qed.

Lemma in_combine_exists : forall (X Y : Type) (xs : list X) (ys : list Y) y,
    List.length xs = List.length ys -> List.In y ys -> exists x, List.In (x, y) (List.combine xs ys).
Proof.
    intros X Y xs; induction xs as [|x xs IH]; intros ys y Hl Hy; destruct ys as [|y0 ys];
      simpl in *; try discriminate; try contradiction.
    destruct Hy as [<-|Hy].
    - exists x; left; auto.
    - destruct (IH ys y) as [x' Hx']; auto. exists x'; right; auto.
Qed.

Lemma plan_lengths : forall (S : Type) (A : Set) (sinks : list S) ws (ks : list A) p,
    plan sinks ws ks = Some p ->
    List.length sinks = List.length (distribute_by_weight ks ws)
    /\ (N.of_nat (List.length ks) <= List.fold_right N.add 0%N ws)%N
    /\ p = List.combine sinks (distribute_by_weight ks ws).
Proof.
    unfold plan, valid_weights. intros S A sinks ws ks p H.
    destruct (Nat.eqb _ _ && N.leb _ _) eqn:E; [|discriminate].
    apply andb_prop in E. destruct E as [E1 E2].
    apply Nat.eqb_eq in E1. apply N.leb_le in E2. injection H as <-.
    repeat split; auto.
    rewrite <- (length_map (@List.length A)), distribute_group_sizes, length_map; auto.
Qed.

(* every chunk is planned for at least one sink *)
Theorem plan_covers : forall (S : Type) (A : Set) (sinks : list S) ws (ks : list A) p k,
    plan sinks ws ks = Some p -> List.In k ks -> exists s g, List.In (s, g) p /\ List.In k g.
Proof.
    intros S A sinks ws ks p k H Hk.
    destruct (plan_lengths _ _ _ _ _ _ H) as [Hl [Hs ->]].
    destruct (distribute_covers _ ks ws k Hs Hk) as [g [Hg Hkg]].
    destruct (in_combine_exists _ _ sinks _ g Hl Hg) as [s Hsg].
    exists s, g; auto.
Qed.

(* group i holds min w_i n chunks *)
Theorem plan_group_sizes : forall (S : Type) (A : Set) (sinks : list S) ws (ks : list A) p,
    plan sinks ws ks = Some p ->
    List.map (fun sg => List.length (snd sg)) p
    = List.map (fun w => Nat.min (N.to_nat w) (List.length ks)) ws.
Proof.
    intros S A sinks ws ks p H.
    destruct (plan_lengths _ _ _ _ _ _ H) as [Hl [_ ->]].
    rewrite <- distribute_group_sizes.
    revert Hl. generalize (distribute_by_weight ks ws). clear H.
    induction sinks as [|s sinks IH]; intros gs Hl; destruct gs; simpl in *; try discriminate; auto.
    f_equal; auto.
Qed.

(* groups only hold chunks of the input *)
Theorem plan_only_chunks : forall (S : Type) (A : Set) (sinks : list S) ws (ks : list A) p s g k,
    plan sinks ws ks = Some p -> List.In (s, g) p -> List.In k g -> List.In k ks.
Proof.
    intros S A sinks ws ks p s g k H Hsg Hk.
    destruct (plan_lengths _ _ _ _ _ _ H) as [_ [_ ->]].
    apply in_combine_r in Hsg.
    unfold distribute_by_weight in Hsg.
    pose proof (distribute_aux_in _ _ _ _ _ Hsg Hk) as Hr.
    apply in_concat in Hr. destruct Hr as [l [Hl Hkl]].
    apply repeat_spec in Hl. subst; auto.
Qed.

End Plan.

(** * Record: which sinks hold which chunk *)

Section Recorded.
Open Scope list_scope.
Variable Snk : Type.
Variable sname : Snk -> string.

(* an entry is a chunk key with the names of the sinks that hold a copy *)
Definition held_by (n : string) (e : string * list string) : bool :=
    List.existsb (String.eqb n) (snd e).

(* the chunks that none of the sinks holds *)
Definition unheld (sinks : list Snk) (hs : list (string * list string)) : list string :=
    List.map fst (List.filter (fun e => negb (List.existsb (fun s => held_by (sname s) e) sinks)) hs).

Lemma held_by_in : forall n e, held_by n e = true <-> List.In n (snd e).
Proof.
    intros n e; unfold held_by; rewrite existsb_exists; split.
    - intros [x [Hx E]]. apply String.eqb_eq in E. subst; auto.
    - intro H; exists n; split; auto. apply String.eqb_refl.
Qed.

(** ** Discovery: without a record, ask the sinks *)

Definition is_chunk_answer (a : lookup N) : bool :=
    match a with Found n => N.eqb n chunk_size | _ => false end.

Definition answered (a : lookup N) : bool :=
    match a with Unreachable _ => false | _ => true end.

(* every sink is asked for every key, once *)
Definition ask (size : Snk -> string -> lookup N) (sinks : list Snk) (ks : list string)
    : list (string * list (Snk * lookup N)) :=
    List.map (fun k => (k, List.map (fun s => (s, size s k)) sinks)) ks.

(* the entries of the record: the sinks that answered with a chunk of the right size *)
Definition holders (a : list (string * list (Snk * lookup N))) : list (string * list string) :=
    List.map (fun e => (fst e, List.map (fun sa => sname (fst sa))
                                        (List.filter (fun sa => is_chunk_answer (snd sa)) (snd e)))) a.

(* only then is the discovery complete enough to be recorded *)
Definition all_answered (a : list (string * list (Snk * lookup N))) : bool :=
    List.forallb (fun e => List.forallb (fun sa => answered (snd sa)) (snd e)) a.

(* a discovered holder answered that it has a chunk of the right size *)
Theorem holders_have_chunk : forall size sinks ks k ns n,
    List.In (k, ns) (holders (ask size sinks ks)) -> List.In n ns ->
    List.In k ks /\ exists s, List.In s sinks /\ sname s = n /\ size s k = Found chunk_size.
Proof.
    intros size sinks ks k ns n H Hn. unfold holders, ask in H.
    rewrite map_map in H. apply in_map_iff in H. destruct H as [k' [E Hk]].
    simpl in E. injection E as -> <-. split; auto.
    apply in_map_iff in Hn. destruct Hn as [[s a] [E Hf]]. simpl in E.
    apply filter_In in Hf. destruct Hf as [Hf Ha]. simpl in Ha.
    apply in_map_iff in Hf. destruct Hf as [s' [E' Hs]]. injection E' as -> <-.
    exists s; repeat split; auto.
    unfold is_chunk_answer in Ha. destruct (size s k); try discriminate.
    apply N.eqb_eq in Ha. subst; auto.
Qed.

End Recorded.

(** * Schedule: try every planned chunk, retry transient failures *)

Definition delay (p : retrypolicy) (a : nat) : N :=
    N.min p.(max_delay_ms) (p.(base_delay_ms) * 2 ^ N.of_nat a).

Definition max_att (p : retrypolicy) : nat := Nat.max 1 p.(max_attempts).

Theorem delay_bounded : forall p a, (delay p a <= p.(max_delay_ms))%N.
Proof. intros; unfold delay; apply N.le_min_l. Qed.

Theorem delay_monotone : forall p a b, a <= b -> (delay p a <= delay p b)%N.
Proof.
    intros p a b H; unfold delay.
    apply N.min_le_compat_l, N.mul_le_mono_l, N.pow_le_mono_r; lia.
Qed.

Section Schedule.
Open Scope list_scope.

Variable Snk : Type.        (* a sink *)
Variable Ky : Set.          (* a chunk key *)
Variable T : Type.          (* the state of the world: the clock, the sinks *)
Variable policy : Snk -> retrypolicy.
Variable copy : T -> Snk -> Ky -> (T * copy_result).
Variable now : T -> (T * N).
Variable sleep_until : T -> N -> (T * N).

Record entry : Type :=
    mkentry { e_sink : Snk; e_key : Ky; e_attempt : nat (* attempts made *);
              e_first : N (* start of the first attempt *); e_due : N; e_last : Z }.

Record final : Type :=
    mkfinal { f_sink : Snk; f_key : Ky; f_attempts : nat; f_result : copy_result }.

(* one attempt: when it started, and when the first attempt on its chunk started *)
Record event : Type :=
    mkevent { v_sink : Snk; v_attempt : nat; v_start : N; v_first : N }.

Definition initial_queue (p : list (Snk * list Ky)) : list entry :=
    List.flat_map (fun sg => List.map (fun k => mkentry (fst sg) k 0 0 0 0) (snd sg)) p.

(* the entry that is due first, and the others *)
Fixpoint pick (q : list entry) : option (entry * list entry) :=
    match q with
    | [] => None
    | e :: r =>
        match pick r with
        | None => Some (e, [])
        | Some (m, r') => if N.ltb m.(e_due) e.(e_due) then Some (m, e :: r') else Some (e, r)
        end
    end.

Definition give_up (e : entry) : final :=
    mkfinal e.(e_sink) e.(e_key) e.(e_attempt) (Failed e.(e_last)).

Inductive decision : Type := Requeue (e : entry) | Final (f : final).

(* what to do after an attempt that started at t and ended at t' with result r *)
Definition decide (e : entry) (first t' : N) (r : copy_result) : decision :=
    let pol := policy e.(e_sink) in
    let a := S e.(e_attempt) in
    match r with
    | Retry c =>
        let due := (t' + delay pol e.(e_attempt))%N in
        if Nat.ltb a (max_att pol) && N.leb due (first + pol.(deadline_ms))%N
        then Requeue (mkentry e.(e_sink) e.(e_key) a first due c)
        else Final (mkfinal e.(e_sink) e.(e_key) a (Failed c))
    | _ => Final (mkfinal e.(e_sink) e.(e_key) a r)
    end.

Fixpoint schedule (fuel : nat) (st : T) (q : list entry) (fs : list final) (log : list event)
    : (T * list final * list event) :=
    match fuel with
    | O => (st, List.rev fs ++ List.map give_up q, List.rev log)
    | S fuel' =>
        match pick q with
        | None => (st, List.rev fs, List.rev log)
        | Some (e, q') =>
            let '(st1, t) := sleep_until st e.(e_due) in
            let first := if Nat.eqb e.(e_attempt) 0 then t else e.(e_first) in
            if N.ltb (first + (policy e.(e_sink)).(deadline_ms))%N t
            then schedule fuel' st1 q' (give_up e :: fs) log
            else
                let '(st2, r) := copy st1 e.(e_sink) e.(e_key) in
                let ev := mkevent e.(e_sink) (S e.(e_attempt)) t first in
                let '(st3, t') := now st2 in
                match decide e first t' r with
                | Requeue e' => schedule fuel' st3 (q' ++ [e']) fs (ev :: log)
                | Final f => schedule fuel' st3 q' (f :: fs) (ev :: log)
                end
        end
    end.

(* enough fuel for every attempt on every entry, and the final empty step *)
Definition fuel_for (q : list entry) : nat :=
    S (List.list_sum (List.map (fun e => max_att (policy e.(e_sink))) q)).

Definition run_plan (st : T) (p : list (Snk * list Ky)) : (T * list final * list event) :=
    let q := initial_queue p in
    schedule (fuel_for q) st q [] [].

Definition distribution_ok (fs : list final) : bool :=
    List.forallb (fun f => is_ok f.(f_result)) fs.

(** ** Properties *)

Lemma pick_none : forall q, pick q = None -> q = [].
Proof. intros [|e r]; simpl; auto. destruct (pick r) as [[m r']|]; [destruct (N.ltb _ _)|]; discriminate. Qed.

Lemma pick_perm : forall q e q', pick q = Some (e, q') -> Permutation q (e :: q').
Proof.
    induction q as [|x r IH]; intros e q' H; simpl in H; [discriminate|].
    destruct (pick r) as [[m r']|] eqn:E.
    - destruct (N.ltb _ _); injection H as <- <-.
      + pose proof (IH m r' eq_refl) as Hr. eapply perm_trans; [apply perm_skip, Hr | apply perm_swap].
      + apply Permutation_refl.
    - injection H as <- <-. apply pick_none in E; subst; auto.
Qed.

(* only a Retry is ever tried again: Copied, Present and Failed end the chunk *)
Theorem no_retry_after_success : forall e first t' r e',
    decide e first t' r = Requeue e' -> exists c, r = Retry c.
Proof. intros e first t' r e'; unfold decide; destruct r; try discriminate; eauto. Qed.

Theorem no_retry_permanent : forall e first t' c e',
    decide e first t' (Failed c) <> Requeue e'.
Proof. discriminate. Qed.

(* the result of the last attempt is kept, a Retry that is not tried again becomes Failed *)
Theorem decide_keeps_result : forall e first t' r f,
    decide e first t' r = Final f ->
    f.(f_result) = match r with Retry c => Failed c | _ => r end.
Proof.
    intros e first t' r f; unfold decide.
    destruct r; try (intro H; injection H as <-; reflexivity).
    destruct (_ && _); [discriminate|]. intro H; injection H as <-; reflexivity.
Qed.

Definition sk_e (e : entry) : Snk * Ky := (e.(e_sink), e.(e_key)).
Definition sk_f (f : final) : Snk * Ky := (f.(f_sink), f.(f_key)).

Lemma decide_requeue : forall e first t' r e',
    decide e first t' r = Requeue e' ->
    sk_e e' = sk_e e /\ e'.(e_attempt) = S e.(e_attempt) /\ e'.(e_attempt) < max_att (policy e.(e_sink)).
Proof.
    intros e first t' r e'; unfold decide; destruct r; try discriminate.
    destruct (Nat.ltb _ _) eqn:E; simpl; [|discriminate].
    destruct (N.leb _ _); simpl; [|discriminate].
    intro H; injection H as <-. apply Nat.ltb_lt in E. unfold sk_e; simpl; auto.
Qed.

Lemma decide_final : forall e first t' r f,
    decide e first t' r = Final f -> sk_f f = sk_e e /\ f.(f_attempts) = S e.(e_attempt).
Proof.
    intros e first t' r f; unfold decide.
    destruct r; try (intro H; injection H as <-; split; reflexivity).
    destruct (_ && _); [discriminate|]. intro H; injection H as <-; split; reflexivity.
Qed.

(* the attempts an entry has left: the fuel it can still use *)
Definition remaining (e : entry) : nat := max_att (policy e.(e_sink)) - e.(e_attempt).

(* a final result: tried at least once and at most max_att times,
   and a success is what copy returned for that sink and chunk *)
Definition good_final (f : final) : Prop :=
    1 <= f.(f_attempts) <= max_att (policy f.(f_sink))
    /\ (is_ok f.(f_result) = true -> exists st, snd (copy st f.(f_sink) f.(f_key)) = f.(f_result)).

Lemma list_sum_perm : forall l l', Permutation l l' -> List.list_sum l = List.list_sum l'.
Proof. intros l l' H; induction H; simpl; lia. Qed.

Lemma remaining_lt_fuel : forall q, List.list_sum (List.map remaining q) < fuel_for q.
Proof.
    intros q; unfold fuel_for. apply Nat.lt_succ_r.
    induction q as [|e q IH]; simpl; auto. unfold remaining at 1. lia.
Qed.

(* the invariants of schedule, as one induction *)
Lemma schedule_inv : forall fuel st q fs log st' fs' log' (K0 : list (Snk * Ky)),
    schedule fuel st q fs log = (st', fs', log') ->
    Permutation (List.map sk_f fs ++ List.map sk_e q) K0 ->
    List.list_sum (List.map remaining q) < fuel ->
    (forall e, List.In e q -> e.(e_attempt) < max_att (policy e.(e_sink))) ->
    (forall f, List.In f fs -> good_final f) ->
    (forall v, List.In v log -> (v.(v_start) <= v.(v_first) + (policy v.(v_sink)).(deadline_ms))%N) ->
    Permutation (List.map sk_f fs') K0
    /\ (forall f, List.In f fs' -> good_final f)
    /\ (forall v, List.In v log' -> (v.(v_start) <= v.(v_first) + (policy v.(v_sink)).(deadline_ms))%N).
Proof.
    induction fuel as [|fuel IH]; intros st q fs log st' fs' log' K0 H Hp Hfuel Hq Hf Hv; simpl in H.
    - (* the fuel never runs out *) exfalso; lia.
    - destruct (pick q) as [[e q']|] eqn:Ep.
      2: { apply pick_none in Ep; subst. injection H as <- <- <-. split; [|split].
           + rewrite map_rev, app_nil_r in *. eapply perm_trans; [apply Permutation_sym, Permutation_rev | exact Hp].
           + intros f Hin; apply Hf, in_rev; auto.
           + intros v Hin; apply Hv, in_rev; auto. }
      pose proof (pick_perm _ _ _ Ep) as Hpe.
      assert (He : e.(e_attempt) < max_att (policy e.(e_sink))) by (apply Hq; eapply Permutation_in; [apply Permutation_sym, Hpe | left; auto]).
      assert (Hq' : forall x, List.In x q' -> x.(e_attempt) < max_att (policy x.(e_sink)))
        by (intros x Hx; apply Hq; eapply Permutation_in; [apply Permutation_sym, Hpe | right; auto]).
      assert (Hp' : Permutation (List.map sk_f fs ++ sk_e e :: List.map sk_e q') K0).
      { eapply perm_trans; [|exact Hp]. apply Permutation_app_head.
        change (sk_e e :: List.map sk_e q') with (List.map sk_e (e :: q')).
        apply Permutation_map, Permutation_sym, Hpe. }
      assert (Hfuel' : remaining e + List.list_sum (List.map remaining q') <= fuel).
      { apply (Permutation_map remaining), list_sum_perm in Hpe. simpl in Hpe. lia. }
      assert (Hre : 1 <= remaining e) by (unfold remaining; lia).
      destruct (sleep_until st e.(e_due)) as [st1 t].
      set (first := if Nat.eqb e.(e_attempt) 0 then t else e.(e_first)) in H.
      destruct (N.ltb _ t) eqn:Edl.
      + eapply IH; [exact H | | lia | exact Hq' | | exact Hv].
        * simpl. eapply perm_trans; [|exact Hp']. apply Permutation_middle.
        * intros f [<-|Hin]; auto. unfold good_final, give_up; simpl. split; [|discriminate].
          (* the first attempt is never past its deadline *)
          subst first. destruct (e_attempt e); simpl in Edl; [apply N.ltb_lt in Edl|]; lia.
      + destruct (copy st1 e.(e_sink) e.(e_key)) as [st2 r] eqn:Ec.
        destruct (now st2) as [st3 t'].
        assert (Hv' : forall v, List.In v (mkevent e.(e_sink) (S e.(e_attempt)) t first :: log) ->
                   (v.(v_start) <= v.(v_first) + (policy v.(v_sink)).(deadline_ms))%N).
        { intros v [<-|Hin]; auto. simpl. apply N.ltb_ge in Edl. exact Edl. }
        destruct (decide e first t' r) as [e'|f] eqn:Ed.
        * destruct (decide_requeue _ _ _ _ _ Ed) as [Hk [Ha Hm]].
          assert (Hr' : remaining e' = remaining e - 1).
          { pose proof Hk as Hk2. unfold sk_e in Hk2. injection Hk2 as Hs _.
            unfold remaining. rewrite Hs, Ha. lia. }
          eapply IH; [exact H | | | | exact Hf | exact Hv'].
          -- rewrite map_app. simpl. rewrite Hk. eapply perm_trans; [|exact Hp'].
             apply Permutation_app_head. apply Permutation_sym, Permutation_cons_append.
          -- rewrite map_app, list_sum_app. simpl. lia.
          -- intros x Hx. apply in_app_or in Hx. destruct Hx as [Hx|[<-|[]]]; auto.
             unfold sk_e in Hk. injection Hk as Hs _. rewrite Hs. exact Hm.
        * destruct (decide_final _ _ _ _ _ Ed) as [Hk Ha].
          eapply IH; [exact H | | lia | exact Hq' | | exact Hv'].
          -- simpl. rewrite Hk. eapply perm_trans; [|exact Hp']. apply Permutation_middle.
          -- intros x [<-|Hx]; auto.
             pose proof (decide_keeps_result _ _ _ _ _ Ed) as Hres.
             unfold sk_f, sk_e in Hk. injection Hk as Hs Hky.
             unfold good_final. rewrite Ha, Hs, Hky. simpl. split; [lia|].
             rewrite Hres. intros Hok. exists st1. rewrite Ec. simpl.
             destruct r; simpl in Hok; try reflexivity; discriminate.
Qed.

(* what copying, the clock and sleeping preserve of the world, a run preserves *)
Section Preserved.
Variable P : T -> Prop.
Hypothesis copy_keeps : forall st s k, P st -> P (fst (copy st s k)).
Hypothesis now_keeps : forall st, P st -> P (fst (now st)).
Hypothesis sleep_keeps : forall st due, P st -> P (fst (sleep_until st due)).

Lemma schedule_state : forall fuel st q fs log,
    P st -> P (fst (fst (schedule fuel st q fs log))).
Proof.
    induction fuel as [|fuel IH]; intros st q fs log HP; simpl; [exact HP|].
    destruct (pick q) as [[e q']|]; [|exact HP].
    pose proof (sleep_keeps st e.(e_due) HP) as H1.
    destruct (sleep_until st e.(e_due)) as [st1 t]; simpl in H1.
    destruct (N.ltb _ t); [apply IH; exact H1|].
    pose proof (copy_keeps st1 e.(e_sink) e.(e_key) H1) as H2.
    destruct (copy st1 e.(e_sink) e.(e_key)) as [st2 r]; simpl in H2.
    pose proof (now_keeps st2 H2) as H3.
    destruct (now st2) as [st3 t']; simpl in H3.
    destruct (decide _ _ _ _); apply IH; exact H3.
Qed.

Lemma run_plan_state : forall st p st' fs log, run_plan st p = (st', fs, log) -> P st -> P st'.
Proof.
    intros st p st' fs log H HP. unfold run_plan in H.
    change st' with (fst (fst (st', fs, log))). rewrite <- H. apply schedule_state; exact HP.
Qed.
End Preserved.

Lemma run_plan_inv : forall st p st' fs log,
    run_plan st p = (st', fs, log) ->
    Permutation (List.map sk_f fs) (List.map sk_e (initial_queue p))
    /\ (forall f, List.In f fs -> good_final f)
    /\ (forall v, List.In v log -> (v.(v_start) <= v.(v_first) + (policy v.(v_sink)).(deadline_ms))%N).
Proof.
    intros st p st' fs log H.
    eapply schedule_inv; [exact H | apply Permutation_refl | apply remaining_lt_fuel | | |]; simpl; try contradiction.
    intros e He. unfold initial_queue in He. apply in_flat_map in He.
    destruct He as [sg [_ He]]. apply in_map_iff in He. destruct He as [k [<- _]]. simpl.
    unfold max_att; lia.
Qed.

(* a chunk is tried at most max_attempts times (at least once) *)
Theorem attempts_bounded : forall st p st' fs log f,
    run_plan st p = (st', fs, log) -> List.In f fs -> f.(f_attempts) <= max_att (policy f.(f_sink)).
Proof. intros st p st' fs log f H Hin. apply (run_plan_inv _ _ _ _ _ H) in Hin. destruct Hin as [[_ ?] _]; auto. Qed.

(* every planned chunk is tried: no result is made up without an attempt *)
Theorem tried_at_least_once : forall st p st' fs log f,
    run_plan st p = (st', fs, log) -> List.In f fs -> 1 <= f.(f_attempts).
Proof. intros st p st' fs log f H Hin. apply (run_plan_inv _ _ _ _ _ H) in Hin. destruct Hin as [[? _] _]; auto. Qed.

(* a reported success is what copy returned for that sink and chunk *)
Theorem ok_was_copied : forall st p st' fs log f,
    run_plan st p = (st', fs, log) -> List.In f fs -> is_ok f.(f_result) = true ->
    exists st0, snd (copy st0 f.(f_sink) f.(f_key)) = f.(f_result).
Proof. intros st p st' fs log f H Hin. apply (run_plan_inv _ _ _ _ _ H) in Hin. destruct Hin as [_ ?]; auto. Qed.

(* no attempt starts after the deadline of its chunk *)
Theorem deadline_respected : forall st p st' fs log v,
    run_plan st p = (st', fs, log) -> List.In v log ->
    (v.(v_start) <= v.(v_first) + (policy v.(v_sink)).(deadline_ms))%N.
Proof. intros st p st' fs log v H; apply (run_plan_inv _ _ _ _ _ H). Qed.

(* exactly one final result per planned (sink, chunk) *)
Theorem run_one_result_each : forall st p st' fs log,
    run_plan st p = (st', fs, log) ->
    Permutation (List.map sk_f fs) (List.flat_map (fun sg => List.map (fun k => (fst sg, k)) (snd sg)) p).
Proof.
    intros st p st' fs log H. destruct (run_plan_inv _ _ _ _ _ H) as [Hp _].
    eapply perm_trans; [exact Hp|]. unfold initial_queue.
    rewrite flat_map_concat_map, concat_map, map_map, <- flat_map_concat_map.
    apply Permutation_refl', flat_map_ext. intros sg. rewrite map_map. reflexivity.
Qed.

Theorem run_length : forall st p st' fs log,
    run_plan st p = (st', fs, log) ->
    List.length fs = List.list_sum (List.map (fun sg => List.length (snd sg)) p).
Proof.
    intros st p st' fs log H. apply run_one_result_each in H.
    apply Permutation_length in H. rewrite length_map in H. rewrite H.
    clear H. induction p as [|sg p IH]; simpl; auto.
    rewrite length_app, length_map, IH; reflexivity.
Qed.

(* with a valid plan and a successful run, every chunk reached, or was already on, at least one sink *)
Theorem ok_plan_complete : forall sinks ws (ks : list Ky) p st st' fs log k,
    plan sinks ws ks = Some p -> run_plan st p = (st', fs, log) ->
    distribution_ok fs = true -> List.In k ks ->
    exists f, List.In f fs /\ f.(f_key) = k /\ is_ok f.(f_result) = true.
Proof.
    intros sinks ws ks p st st' fs log k Hp Hr Hok Hk.
    destruct (plan_covers _ _ _ _ _ _ k Hp Hk) as [s [g [Hsg Hkg]]].
    apply run_one_result_each in Hr.
    assert (Hin : List.In (s, k) (List.map sk_f fs)).
    { eapply Permutation_in; [apply Permutation_sym, Hr|]. apply in_flat_map.
      exists (s, g); split; auto. apply in_map_iff; exists k; auto. }
    apply in_map_iff in Hin. destruct Hin as [f [Hf Hin]].
    exists f; split; auto. unfold sk_f in Hf; injection Hf as _ ->. split; auto.
    unfold distribution_ok in Hok. rewrite forallb_forall in Hok. auto.
Qed.

End Schedule.

Arguments f_sink {Snk Ky}.
Arguments f_key {Snk Ky}.
Arguments f_attempts {Snk Ky}.
Arguments f_result {Snk Ky}.
Arguments v_sink {Snk}.
Arguments v_attempt {Snk}.
Arguments v_start {Snk}.
Arguments v_first {Snk}.

(** * Running a distribution on the real sinks *)

Definition sink_policy (s : sink_type) : retrypolicy :=
    match s with
    | S3 x => x.(retry) | FS x => x.(retry) | DAV x => x.(retry)
    | SFTP x => x.(retry) | RCLONE x => x.(retry) | IMAP x => x.(retry)
    end.

Definition put_chunk (s : sink_type) (k : string) : copy_result :=
    match s with
    | S3 x => snd (S3Sink.put k x)
    | FS x => snd (FSSink.put k x)
    | DAV x => snd (DavSink.put k x)
    | SFTP x => snd (SftpSink.put k x)
    | RCLONE x => snd (RcloneSink.put k x)
    | IMAP x => snd (ImapSink.put k x)
    end.

(* the sink writes into the given file; a GET goes through get_chunks, which verifies it *)
Definition get_file (s : sink_type) (k file : string) : copy_result :=
    match s with
    | S3 x => snd (S3Sink.get k file x)
    | FS x => snd (FSSink.get k file x)
    | DAV x => snd (DavSink.get k file x)
    | SFTP x => snd (SftpSink.get k file x)
    | RCLONE x => snd (RcloneSink.get k file x)
    | IMAP x => snd (ImapSink.get k file x)
    end.

(* one attempt on a sink, as measured *)
Record measurement : Type :=
    mkmeasurement {
        m_sink : string;
        m_result : copy_result;
        m_us : N;           (* the whole attempt *)
        m_lat_us : N        (* until the first byte; 0 if the sink does not tell *)
    }.

(* runs a copy and measures it: (result, (total, time to first byte)) in microseconds
   (elykseer-base/parallel.ml) *)
Axiom timed : forall A : Type, (unit -> A) -> A * (N * N).
Axiom timed_spec : forall (A : Type) (f : unit -> A), fst (timed A f) = f tt.

(* applies f to every element, each in its own thread of control (elykseer-base/parallel.ml) *)
Axiom parallel_map : forall A B : Type, (A -> B) -> list A -> list B.
Axiom parallel_map_spec : forall (A B : Type) (f : A -> B) l, parallel_map A B f l = List.map f l.

(* runs f; if it has not returned after the given time, g starts as well. The first
   result that is ok cancels the other transfer; cancelled us stands for a transfer
   given up after us microseconds. The result of f, and that of g if it was started
   (elykseer-base/parallel.ml) *)
Axiom race : forall A : Type, N (* us *) -> (A -> bool) -> (N -> A) (* cancelled *)
    -> (unit -> A) -> (unit -> A) -> A * option A.
Axiom race_spec : forall (A : Type) after ok cancelled (f g : unit -> A) a b,
    race A after ok cancelled f g = (a, b) ->
    (a = f tt \/ (exists us, a = cancelled us) /\ exists y, b = Some y /\ ok y = true)
    /\ (forall y, b = Some y -> y = g tt \/ (exists us, y = cancelled us) /\ ok a = true).

Definition is_hedged_out (r : copy_result) : bool :=
    match r with Failed c => Z.eqb c hedged_out | _ => false end.

(* a result that is not tried again *)
Definition settled (r : copy_result) : copy_result :=
    match r with Retry c => Failed c | _ => r end.

Section Running.
Open Scope list_scope.
Variable copy : sink_type -> string -> copy_result.
(* another sink that is asked for the same chunk if the first takes too long, and
   after how many microseconds *)
Variable hedge_for : sink_type -> string -> option (N * sink_type).

(* what the scheduler of a sink collects: the measurements, and the results of the
   sinks that were asked besides the planned one *)
Definition world : Type := (list measurement * list (final sink_type string))%type.

(* one attempt: (result, (total, time to first byte)) *)
Definition attempt (s : sink_type) (k : string) (_ : unit) : copy_result * (N * N) :=
    timed copy_result (fun _ => copy s k).

Definition given_up (us : N) : copy_result * (N * N) := (Failed hedged_out, (us, 0%N)).

Definition note (s : sink_type) (x : copy_result * (N * N)) (ms : list measurement) : list measurement :=
    mkmeasurement (sink_name s) (fst x) (fst (snd x)) (snd (snd x)) :: ms.

Definition measured (w : world) (s : sink_type) (k : string) : world * copy_result :=
    match hedge_for s k with
    | None => let x := attempt s k tt in ((note s x (fst w), snd w), fst x)
    | Some (after, b) =>
        let '(x, other) := race _ after (fun x => is_ok (fst x)) given_up (attempt s k) (attempt b k) in
        match other with
        | None => ((note s x (fst w), snd w), fst x)
        | Some y =>
            (* a second sink that was given up says nothing about it *)
            if is_hedged_out (fst y) then ((note s x (fst w), snd w), fst x)
            else ((note b y (note s x (fst w)), mkfinal _ _ b k 1 (settled (fst y)) :: snd w), fst x)
        end
    end.

(* the plan of one sink through the scheduler.
   shortcut: the sinks have no state yet; thread them through the world once they get one *)
Definition run_group (sg : sink_type * list string)
    : list (final sink_type string) * list measurement :=
    let '(w, fs, _) := run_plan sink_type string world sink_policy measured
                            (fun w => (w, Utilities.now_ms tt))
                            (fun w due => (w, Utilities.sleep_until due))
                            ([], []) [sg] in
    (fs ++ List.rev (snd w), List.rev (fst w)).

Definition has_work (sg : sink_type * list string) : bool :=
    match snd sg with [] => false | _ => true end.

(* the sinks run in parallel, the chunks of one sink one after the other *)
Definition run_all (p : list (sink_type * list string))
    : list (final sink_type string) * list measurement :=
    let rs := parallel_map _ _ run_group (List.filter has_work p) in
    (List.flat_map fst rs, List.flat_map snd rs).

Definition planned (p : list (sink_type * list string)) : list (sink_type * string) :=
    List.flat_map (fun sg => List.map (fun k => (fst sg, k)) (snd sg)) p.

(* a success of an attempt is a success of copy *)
Lemma attempt_ok : forall s k, is_ok (fst (attempt s k tt)) = true -> copy s k = fst (attempt s k tt).
Proof. intros s k _. unfold attempt. rewrite timed_spec. reflexivity. Qed.

Lemma measured_result : forall w s k,
    is_ok (snd (measured w s k)) = true -> copy s k = snd (measured w s k).
Proof.
    intros w s k. unfold measured. destruct (hedge_for s k) as [[after b]|].
    2: { simpl. apply attempt_ok. }
    destruct (race _ _ _ _ _ _) as [x other] eqn:E. apply race_spec in E. destruct E as [Ha _].
    assert (H : is_ok (fst x) = true -> copy s k = fst x).
    { destruct Ha as [-> | [[us ->] _]]; [apply attempt_ok | discriminate]. }
    destruct other as [y|]; [destruct (is_hedged_out (fst y))|]; exact H.
Qed.

(* the results of the second sinks are those of copy as well *)
Definition extras_copied (w : world) : Prop :=
    forall f, List.In f (snd w) -> is_ok f.(f_result) = true -> copy f.(f_sink) f.(f_key) = f.(f_result).

Lemma measured_extras : forall w s k, extras_copied w -> extras_copied (fst (measured w s k)).
Proof.
    intros w s k H. unfold measured. destruct (hedge_for s k) as [[after b]|]; [|exact H].
    destruct (race _ _ _ _ _ _) as [x other] eqn:E. apply race_spec in E. destruct E as [_ Hb].
    destruct other as [y|]; [|exact H].
    destruct (is_hedged_out (fst y)) eqn:Eh; [exact H|].
    intros f [<-|Hin]; [|apply H; exact Hin]. simpl. intro Hok.
    destruct (Hb y eq_refl) as [-> | [[us ->] _]]; [|discriminate].
    assert (Hy : is_ok (fst (attempt b k tt)) = true).
    { destruct (fst (attempt b k tt)); simpl in Hok |- *; try discriminate; reflexivity. }
    rewrite (attempt_ok _ _ Hy). destruct (fst (attempt b k tt)); simpl in Hy |- *; try discriminate; reflexivity.
Qed.

(* the results of a group: one for every planned copy, and those of the second sinks *)
Lemma run_group_parts : forall sg,
    exists fs extra, fst (run_group sg) = fs ++ extra
    /\ Permutation (List.map (sk_f sink_type string) fs) (List.map (fun k => (fst sg, k)) (snd sg))
    /\ (forall f, List.In f (fs ++ extra) -> is_ok f.(f_result) = true -> copy f.(f_sink) f.(f_key) = f.(f_result))
    /\ ((forall s k, hedge_for s k = None) -> extra = []).
Proof.
    intro sg. unfold run_group.
    destruct (run_plan _ _ _ _ _ _ _ _ _) as [[w fs] log] eqn:E; simpl.
    exists fs, (List.rev (snd w)). split; [reflexivity|]. split; [|split].
    - apply run_one_result_each in E. simpl in E. rewrite app_nil_r in E. exact E.
    - intros f Hin Hok. apply in_app_or in Hin. destruct Hin as [Hin|Hin].
      + destruct (ok_was_copied _ _ _ _ _ _ _ _ _ _ _ _ _ E Hin Hok) as [st0 Hc].
        rewrite <- Hc in Hok |- *. apply measured_result; exact Hok.
      + assert (Hw : extras_copied w).
        { eapply (run_plan_state sink_type string world sink_policy measured _ _ extras_copied);
            [apply measured_extras | | | exact E |]; auto. intros ? []. }
        apply Hw; [apply in_rev; exact Hin | exact Hok].
    - intro Hn.
      assert (Hw : snd w = []).
      { eapply (run_plan_state sink_type string world sink_policy measured _ _ (fun w => snd w = []));
          [| | | exact E | reflexivity]; auto.
        intros w0 s k H0. unfold measured. rewrite Hn. exact H0. }
      rewrite Hw. reflexivity.
Qed.

(* every planned copy has a result *)
Theorem run_all_covers : forall p sk,
    List.In sk (planned p) -> List.In sk (List.map (sk_f sink_type string) (fst (run_all p))).
Proof.
    intros p sk H. unfold planned in H. apply in_flat_map in H. destruct H as [sg [Hsg H]].
    unfold run_all. simpl. rewrite parallel_map_spec.
    assert (Hw : has_work sg = true) by (unfold has_work; destruct (snd sg); [contradiction|reflexivity]).
    destruct (run_group_parts sg) as [fs [extra [Eg [Hp _]]]].
    apply (Permutation_in _ (Permutation_sym Hp)), in_map_iff in H. destruct H as [f [Ef Hf]].
    apply in_map_iff. exists f; split; auto. apply in_flat_map. exists (run_group sg). split.
    - apply in_map, filter_In; auto.
    - rewrite Eg. apply in_or_app; auto.
Qed.

(* without a second sink: exactly one result per planned copy *)
Theorem run_all_result_each : (forall s k, hedge_for s k = None) -> forall p,
    Permutation (List.map (sk_f sink_type string) (fst (run_all p))) (planned p).
Proof.
    intros Hn p. unfold run_all, planned. simpl. rewrite parallel_map_spec.
    induction p as [|sg p IH]; simpl; auto.
    unfold has_work at 1. destruct (snd sg) as [|k ks] eqn:E; simpl; auto.
    rewrite map_app, app_comm_cons. apply Permutation_app; auto.
    destruct (run_group_parts sg) as [fs [extra [Eg [Hp [_ He]]]]].
    rewrite Eg, (He Hn), app_nil_r. rewrite E in Hp. exact Hp.
Qed.

(* a reported success is what copy returned for that sink and chunk *)
Theorem run_all_ok_was_copied : forall p f,
    List.In f (fst (run_all p)) -> is_ok f.(f_result) = true -> copy f.(f_sink) f.(f_key) = f.(f_result).
Proof.
    intros p f H Hok. unfold run_all in H. simpl in H. rewrite parallel_map_spec in H.
    apply in_flat_map in H. destruct H as [r [Hr Hf]]. apply in_map_iff in Hr.
    destruct Hr as [sg [<- _]].
    destruct (run_group_parts sg) as [fs [extra [Eg [_ [Hc _]]]]].
    rewrite Eg in Hf. apply Hc; assumption.
Qed.

End Running.

Definition no_hedge (_ : sink_type) (_ : string) : option (N * sink_type) := None.

Definition sink_size (s : sink_type) (k : string) : lookup N :=
    match s with
    | S3 x => snd (S3Sink.size k x)
    | FS x => snd (FSSink.size k x)
    | DAV x => snd (DavSink.size k x)
    | SFTP x => snd (SftpSink.size k x)
    | RCLONE x => snd (RcloneSink.size k x)
    | IMAP x => snd (ImapSink.size k x)
    end.

Definition sink_digest (s : sink_type) (k key : string) (offset len : N) : lookup string :=
    match s with
    | S3 x => snd (S3Sink.hash_range k key offset len x)
    | FS x => snd (FSSink.hash_range k key offset len x)
    | DAV x => snd (DavSink.hash_range k key offset len x)
    | SFTP x => snd (SftpSink.hash_range k key offset len x)
    | RCLONE x => snd (RcloneSink.hash_range k key offset len x)
    | IMAP x => snd (ImapSink.hash_range k key offset len x)
    end.

Definition sink_hash_range (s : sink_type) (k : string) (offset len : N) : lookup string :=
    sink_digest s k "" offset len.

Definition sink_put_side (s : sink_type) (k file : string) : copy_result :=
    match s with
    | S3 x => snd (S3Sink.put_side k file x)
    | FS x => snd (FSSink.put_side k file x)
    | DAV x => snd (DavSink.put_side k file x)
    | SFTP x => snd (SftpSink.put_side k file x)
    | RCLONE x => snd (RcloneSink.put_side k file x)
    | IMAP x => snd (ImapSink.put_side k file x)
    end.

Definition sink_get_side (s : sink_type) (k : string) (len : N) (file : string) : lookup bool :=
    match s with
    | S3 x => snd (S3Sink.get_side k len file x)
    | FS x => snd (FSSink.get_side k len file x)
    | DAV x => snd (DavSink.get_side k len file x)
    | SFTP x => snd (SftpSink.get_side k len file x)
    | RCLONE x => snd (RcloneSink.get_side k len file x)
    | IMAP x => snd (ImapSink.get_side k len file x)
    end.

(* is a failure code worth asking again? The codes of the FS sink are local ones *)
Definition sink_transient (s : sink_type) (code : Z) : bool :=
    match (match s with
           | S3 _ => S3Transport.result code
           | FS _ => Retry code
           | DAV _ => DavTransport.result code
           | SFTP _ => SftpTransport.result code
           | RCLONE _ => RcloneTransport.result code
           | IMAP _ => ImapTransport.result code
           end) with Retry _ => true | _ => false end.

Definition sink_remove (s : sink_type) (k : string) : copy_result :=
    match s with
    | S3 x => snd (S3Sink.remove k x)
    | FS x => snd (FSSink.remove k x)
    | DAV x => snd (DavSink.remove k x)
    | SFTP x => snd (SftpSink.remove k x)
    | RCLONE x => snd (RcloneSink.remove k x)
    | IMAP x => snd (ImapSink.remove k x)
    end.

(* a restore needs every chunk from one sink only: the other sinks that hold it may fail *)
Definition restore_ok {Snk : Type} (ks : list string) (fs : list (final Snk string)) : bool :=
    List.forallb (fun k => List.existsb (fun f => String.eqb f.(f_key) k && is_ok f.(f_result)) fs) ks.

Theorem restore_ok_complete : forall Snk ks (fs : list (final Snk string)) k,
    restore_ok ks fs = true -> List.In k ks ->
    exists f, List.In f fs /\ f.(f_key) = k /\ is_ok f.(f_result) = true.
Proof.
    intros Snk ks fs k H Hk. unfold restore_ok in H. rewrite forallb_forall in H.
    apply H, existsb_exists in Hk. destruct Hk as [f [Hf Hb]].
    apply andb_prop in Hb. destruct Hb as [He Hok].
    exists f; repeat split; auto. apply String.eqb_eq; auto.
Qed.

(** * Probe: what does a sink still hold of a chunk? *)

Section Probe.
Open Scope N_scope.

(* the record of a chunk holds a hash for each of its segments *)
Definition segment_size : N := 16384.
Definition segments : N := 16.

Lemma segments_cover : segments * segment_size = chunk_size.
Proof. reflexivity. Qed.

Inductive probe_mode : Type :=
    | ProbeExists                               (* the size only: nothing is downloaded *)
    | ProbeRange (segment : N) (sha3 : string)  (* one segment against its hash *)
    | ProbeFull (sha3 : string).                (* the whole chunk against its hash *)

Inductive probe_result : Type :=
    | Healthy
    | Lost
    | WrongSize
    | Damaged
    | NoAnswer (code : Z).

(* the data a mode reads: offset, length, expected hash *)
Definition probe_data (m : probe_mode) : option (N * N * string) :=
    match m with
    | ProbeExists => None
    | ProbeRange i h => Some (i * segment_size, segment_size, h)
    | ProbeFull h => Some (0, chunk_size, h)
    end.

(* size is the answer of the sink, hash reads from it; data is only read from a
   chunk of the right size *)
Definition probe (size : lookup N) (hash : N -> N -> lookup string) (m : probe_mode) : probe_result :=
    match size with
    | Missing => Lost
    | Unreachable c => NoAnswer c
    | Found n =>
        if negb (N.eqb n chunk_size) then WrongSize else
        match probe_data m with
        | None => Healthy
        | Some (offset, len, expected) =>
            match hash offset len with
            | Missing => Lost
            | Unreachable c => NoAnswer c
            | Found h => if String.eqb h expected then Healthy else Damaged
            end
        end
    end.

(* the bytes downloaded by a probe that compared data *)
Definition probe_bytes (m : probe_mode) (r : probe_result) : N :=
    match r, probe_data m with
    | (Healthy | Damaged), Some (_, len, _) => len
    | _, _ => 0
    end.

(* a healthy copy has the right size and, if the mode reads data, the expected hash *)
Theorem probe_healthy : forall size hash m,
    probe size hash m = Healthy ->
    size = Found chunk_size
    /\ forall offset len expected, probe_data m = Some (offset, len, expected) -> hash offset len = Found expected.
Proof.
    intros size hash m; unfold probe. destruct size as [n| |c]; try discriminate.
    destruct (N.eqb n chunk_size) eqn:E; simpl; [|discriminate].
    apply N.eqb_eq in E; subst n. intro H; split; auto.
    intros offset len expected Hd. rewrite Hd in H.
    destruct (hash offset len) as [h| |c]; try discriminate.
    destruct (String.eqb h expected) eqn:Eh; [|discriminate].
    apply String.eqb_eq in Eh; subst; auto.
Qed.

(* Damaged is only said about data that was read and differs *)
Theorem probe_damaged : forall size hash m,
    probe size hash m = Damaged ->
    exists offset len expected h,
        probe_data m = Some (offset, len, expected) /\ hash offset len = Found h /\ h <> expected.
Proof.
    intros size hash m; unfold probe. destruct size as [n| |c]; try discriminate.
    destruct (N.eqb n chunk_size); simpl; [|discriminate].
    destruct (probe_data m) as [[[offset len] expected]|]; [|discriminate].
    destruct (hash offset len) as [h| |c] eqn:Eh; try discriminate.
    destruct (String.eqb h expected) eqn:E; [discriminate|].
    intros _. exists offset, len, expected, h. repeat split; auto. apply String.eqb_neq; auto.
Qed.

(* a probe that gets no answer says nothing else *)
Theorem probe_no_answer : forall c hash m, probe (Unreachable c) hash m = NoAnswer c.
Proof. reflexivity. Qed.

(* what is remembered of a copy: a damaged one stays so until a probe gets an answer *)
Definition remember (old new : probe_result) : probe_result :=
    match old, new with
    | Damaged, NoAnswer _ => Damaged
    | _, _ => new
    end.

Definition is_healthy (r : probe_result) : bool :=
    match r with Healthy => true | _ => false end.

(* the chunks without a healthy copy; an entry is a chunk key with the results of its copies *)
Definition at_risk (cs : list (string * list probe_result)) : list string :=
    List.map fst (List.filter (fun e => negb (List.existsb is_healthy (snd e))) cs).

Theorem not_at_risk_healthy : forall cs k rs,
    List.In (k, rs) cs -> ~ List.In k (at_risk cs) -> List.In Healthy rs.
Proof.
    intros cs k rs He Hn. destruct (List.existsb is_healthy rs) eqn:E.
    - apply existsb_exists in E. destruct E as [r [Hr Hh]]. destruct r; try discriminate; auto.
    - exfalso; apply Hn. unfold at_risk. apply in_map_iff. exists (k, rs); split; auto.
      apply filter_In; split; auto. simpl. rewrite E; reflexivity.
Qed.

Theorem at_risk_not_healthy : forall cs k,
    List.In k (at_risk cs) -> exists rs, List.In (k, rs) cs /\ ~ List.In Healthy rs.
Proof.
    intros cs k H. unfold at_risk in H. apply in_map_iff in H. destruct H as [[k' rs] [E H]].
    simpl in E; subst k'. apply filter_In in H. destruct H as [H Hn]. simpl in Hn.
    exists rs; split; auto. intro Hh.
    assert (E : List.existsb is_healthy rs = true) by (apply existsb_exists; exists Healthy; auto).
    rewrite E in Hn; discriminate.
Qed.

End Probe.

(** * Tags: HMACs stored next to a chunk, to check it without a record *)

(* K_tag: from the id of the assembly, which is not sent anywhere, one key per chunk *)
Definition chunk_tag_key (aid k : string) : string :=
    hmac_sha3_256 aid ("lxr chunk tag v1" ++ k).

Definition tag_name (k : string) : string := k ++ ".tag".

(* the whole chunk, then its 16 segments *)
Definition tag_ranges : list (N * N) :=
    (0%N, chunk_size) :: List.map (fun i => ((N.of_nat i * segment_size)%N, segment_size)) (List.seq 0 (N.to_nat segments)).

(* 17 tags of 64 hex digits *)
Definition tags_size : N := 1088.
Definition tag_at (tags : string) (i : nat) : string := substring (64 * i) 64 tags.

Fixpoint make_tags (key p : string) (rs : list (N * N)) : option string :=
    match rs with
    | [] => Some ""
    | (offset, len) :: r =>
        match digest_file_range key p offset len with
        | Found t => match make_tags key p r with Some ts => Some (t ++ ts) | None => None end
        | _ => None
        end
    end.

(* creates the file with this content, never over an existing one; reads a file
   (elykseer-base/curlio.ml) *)
Axiom write_file : string (* path *) -> string (* content *) -> bool.
Axiom read_file : string (* path *) -> option string.

(* removes the temporary file and keeps the result *)
Definition discard (tmp : string) (r : copy_result) : copy_result :=
    if clear_partial (Filesystem.Path.from_string tmp) then r else Failed remove_failed.

(* the chunk of this key in the chunk directory of the sink *)
Definition sink_local (s : sink_type) (k : string) : string :=
    match s with
    | S3 x => local_path x k | FS x => local_path x k | DAV x => local_path x k
    | SFTP x => local_path x k | RCLONE x => local_path x k | IMAP x => local_path x k
    end.

(* writes the tags of the local chunk next to the chunk on the sink *)
Definition put_tags (s : sink_type) (k key : string) : copy_result :=
    let local := sink_local s k in
    let tmp := local ++ "." ++ Utilities.sha3_256 (sink_name s) ++ ".tag.part" in
    match make_tags key local tag_ranges with
    | None => Failed read_failed
    | Some tags =>
        if negb (clear_partial (Filesystem.Path.from_string tmp)) then Failed remove_failed
        else if negb (write_file tmp tags) then Failed copy_failed
        else discard tmp (sink_put_side s (tag_name k) tmp)
    end.

(* the tags a sink holds of a chunk, through the temporary file tmp; "" for an object
   that cannot be them. Only a transient failure is no answer: every other one counts
   as no tags, as a sink can hide them anyway (S3 says 403 for a missing object
   without the right to list) *)
Definition get_tags (s : sink_type) (k tmp : string) : lookup string :=
    match sink_get_side s (tag_name k) tags_size tmp with
    | Found true =>
        match read_file tmp with
        | Some tags => if clear_partial (Filesystem.Path.from_string tmp) then Found tags else Unreachable remove_failed
        | None => Unreachable read_failed
        end
    | Found false => Found ""
    | Missing => Missing
    | Unreachable c => if sink_transient s c then Unreachable c else Missing
    end.

(* a copy without a recorded hash is checked against its tags: the mode for a
   segment, or for the whole chunk *)
Definition tag_mode (segment : option N) (tags : string) : probe_mode :=
    match segment with
    | None => ProbeFull (tag_at tags 0)
    | Some i => ProbeRange i (tag_at tags (S (N.to_nat i)))
    end.

(* hash must digest with the tag key. The flag says that data was compared with a tag;
   a chunk without tags is only checked for its size *)
Definition probe_tagged (size : lookup N) (tags : unit -> lookup string)
    (hash : N -> N -> lookup string) (segment : option N) : probe_result * bool :=
    match probe size hash ProbeExists with
    | Healthy =>
        match tags tt with
        | Found t => (probe size hash (tag_mode segment t), true)
        | Missing => (Healthy, false)
        | Unreachable c => (NoAnswer c, false)
        end
    | r => (r, false)
    end.

Theorem probe_tagged_healthy : forall size tags hash segment,
    probe_tagged size tags hash segment = (Healthy, true) ->
    exists t, tags tt = Found t /\ probe size hash (tag_mode segment t) = Healthy.
Proof.
    intros size tags hash segment. unfold probe_tagged.
    destruct (probe size hash ProbeExists); try discriminate.
    destruct (tags tt) as [t| |c]; try discriminate.
    intro H; injection H as H. exists t; auto.
Qed.

(** * PUT: a copy is the chunk and its tags *)

Definition has_hash (p sha3 : string) : bool :=
    match hash_file_range p 0 chunk_size with Found h => String.eqb h sha3 | _ => false end.

(* no tags without a tag key or a local chunk, nor for a local chunk that differs
   from the record: they would vouch for it *)
Definition taggable (key sha3 local : string) : bool :=
    negb (String.eqb key "") && is_chunk_file (Filesystem.Path.from_string local)
    && (String.eqb sha3 "" || has_hash local sha3).

(* tagkey: the tag key of a chunk, "" for none; expected: its recorded hash, or "" *)
Definition put_tagged (tagkey expected : string -> string) (s : sink_type) (k : string) : copy_result :=
    match put_chunk s k with
    | Retry c => Retry c
    | Failed c => Failed c
    | r =>
        if negb (taggable (tagkey k) (expected k) (sink_local s k)) then r
        else match put_tags s k (tagkey k) with
             | Copied | Present => r
             | e => e
             end
    end.

(* a successful copy means the sink took the chunk *)
Theorem put_tagged_ok : forall tagkey expected s k,
    is_ok (put_tagged tagkey expected s k) = true -> is_ok (put_chunk s k) = true.
Proof.
    intros tagkey expected s k. unfold put_tagged.
    destruct (put_chunk s k); try discriminate; auto.
Qed.

Definition run (tagkey expected : string -> string) (p : list (sink_type * list string))
    : list (final sink_type string) * list measurement :=
    run_all (put_tagged tagkey expected) no_hedge p.

(* a reported success is the result of the copy on that sink for that chunk *)
Theorem run_ok_was_copied : forall tagkey expected p f,
    List.In f (fst (run tagkey expected p)) -> is_ok f.(f_result) = true ->
    put_tagged tagkey expected f.(f_sink) f.(f_key) = f.(f_result).
Proof. intros tagkey expected p f; apply (run_all_ok_was_copied (put_tagged tagkey expected) no_hedge). Qed.

(** * Challenges: a program next to the data answers with an HMAC, nothing is downloaded *)

(* K_i: another label than for the tags, so that it cannot forge one. i is the number
   of the challenge in decimal; it follows a chunk key, which has a fixed length *)
Definition chunk_challenge_key (aid k i : string) : string :=
    hmac_sha3_256 aid ("lxr challenge v1" ++ k ++ i).

(* unused challenges kept per chunk *)
Definition challenges_kept : N := 16.

(* the numbers of new challenges: after every earlier one, and not before the clock, so
   that they do not repeat even after an old copy of the record was restored *)
Definition new_challenges (last now unused : N) : list N :=
    List.map (fun j => (N.max (last + 1) now + N.of_nat j)%N)
             (List.seq 0 (N.to_nat (challenges_kept - unused))).

Theorem new_challenges_fresh : forall last now unused i,
    List.In i (new_challenges last now unused) -> (last < i)%N /\ (now <= i)%N.
Proof.
    intros last now unused i H. unfold new_challenges in H. apply in_map_iff in H.
    destruct H as [j [<- _]]. lia.
Qed.

(* the numbers with the answers they expect; only from a local chunk that has the
   recorded hash *)
Definition make_challenges (aid k sha3 local : string) (numbers : list string) : list (string * string) :=
    match numbers with
    | [] => []
    | _ =>
        if negb (has_hash local sha3) then [] else
        List.flat_map (fun i =>
            match digest_file_range (chunk_challenge_key aid k i) local 0 chunk_size with
            | Found t => [(i, t)]
            | _ => []
            end) numbers
    end.

(* what the program next to the data answers: the size, and for a chunk of the right
   size its HMAC with the key of the challenge *)
Definition respond (s : sink_type) (k key : string) : lookup N * string :=
    match sink_size s k with
    | Found n =>
        if negb (N.eqb n chunk_size) then (Found n, "") else
        match sink_digest s k key 0 chunk_size with
        | Found t => (Found n, t)
        | Missing => (Missing, "")
        | Unreachable c => (Unreachable c, "")
        end
    | r => (r, "")
    end.

(* an answer is judged as a probe in full, with the expected HMAC *)
Definition challenge_verdict (size : lookup N) (mac expected : string) : probe_result :=
    probe size (fun _ _ => Found mac) (ProbeFull expected).

Theorem challenge_healthy : forall size mac expected,
    challenge_verdict size mac expected = Healthy -> size = Found chunk_size /\ mac = expected.
Proof.
    intros size mac expected H. apply probe_healthy in H. destruct H as [Hs Hh]. split; auto.
    specialize (Hh 0%N chunk_size expected eq_refl). injection Hh; auto.
Qed.

(** * Selection: which copies to check how deeply *)

Record candidate : Type :=
    mkcandidate {
        c_id : N;           (* tells the copies apart *)
        c_hashed : bool;    (* the record holds its hashes: data can be checked *)
        c_damaged : bool;   (* remembered as damaged *)
        c_sampled : N;      (* when data of it was last read; 0: never *)
        c_full : N;         (* when it was last read in full; 0: never *)
        c_lot : N           (* a random number *)
    }.

Inductive depth : Type := ByExists | ByRange | ByFull.

Module KeyOrder <: Orders.TotalLeBool.
    Definition t : Type := (N * candidate)%type.
    Definition leb (x y : t) : bool := N.leb (fst x) (fst y).
    Theorem leb_total : forall x y, leb x y = true \/ leb y x = true.
    Proof. intros x y; unfold leb; rewrite !N.leb_le; lia. Qed.
End KeyOrder.
Module KeySort := Mergesort.Sort KeyOrder.

Section Select.
Open Scope list_scope.

Definition by_key (key : candidate -> N) (cs : list candidate) : list candidate :=
    List.map snd (KeySort.sort (List.map (fun c => (key c, c)) cs)).

(* ppm millionths of n, rounded up: a fraction above 0 checks at least one *)
Definition quota (ppm n : N) : nat := N.to_nat (N.min n ((ppm * n + 999999) / 1000000)).

(* the first k by key, and the others *)
Definition first_by (key : candidate -> N) (k : nat) (cs : list candidate)
    : list candidate * list candidate :=
    let s := by_key key cs in (List.firstn k s, List.skipn k s).

(* the k read longest ago, and a tenth as many drawn from the others; and the rest *)
Definition pick_some (age : candidate -> N) (k : nat) (cs : list candidate)
    : list candidate * list candidate :=
    let '(old, r) := first_by age k cs in
    let '(drawn, others) := first_by c_lot (quota 100000 (N.of_nat k)) r in
    (old ++ drawn, others).

(* full_ppm and range_ppm: the fractions of the copies to read in full and by one
   segment. Damaged copies are always read in full, the others are only checked
   for their size *)
Definition select (full_ppm range_ppm : N) (cs : list candidate) : list (candidate * depth) :=
    let hashed := List.filter c_hashed cs in
    let n := N.of_nat (List.length hashed) in
    let '(f, r) := pick_some c_full (quota full_ppm n) (List.filter (fun c => negb (c_damaged c)) hashed) in
    let '(g, s) := pick_some c_sampled (quota range_ppm n) r in
    List.map (fun c => (c, ByFull)) (List.filter c_damaged hashed ++ f)
    ++ List.map (fun c => (c, ByRange)) g
    ++ List.map (fun c => (c, ByExists)) (s ++ List.filter (fun c => negb (c_hashed c)) cs).

(* the segment a ByRange check reads *)
Definition segment_of (c : candidate) : N := N.modulo c.(c_lot) segments.

Theorem segment_of_bounded : forall c, (segment_of c < segments)%N.
Proof. intro c; unfold segment_of; apply N.mod_lt; discriminate. Qed.

Lemma by_key_perm : forall key cs, Permutation (by_key key cs) cs.
Proof.
    intros key cs. unfold by_key.
    apply Permutation_trans with (List.map snd (List.map (fun c => (key c, c)) cs)).
    - apply Permutation_map, Permutation_sym, KeySort.Permuted_sort.
    - rewrite map_map. simpl. rewrite map_id. apply Permutation_refl.
Qed.

Lemma first_by_perm : forall key k cs a b, first_by key k cs = (a, b) -> Permutation (a ++ b) cs.
Proof.
    unfold first_by. intros key k cs a b H. injection H as <- <-.
    rewrite firstn_skipn. apply by_key_perm.
Qed.

Lemma pick_some_perm : forall age k cs a b, pick_some age k cs = (a, b) -> Permutation (a ++ b) cs.
Proof.
    unfold pick_some. intros age k cs a b.
    destruct (first_by age k cs) as [old r] eqn:E1.
    destruct (first_by c_lot _ r) as [drawn others] eqn:E2.
    intro H; injection H as <- <-.
    apply first_by_perm in E1. apply first_by_perm in E2.
    rewrite <- app_assoc. eapply perm_trans; [|exact E1]. apply Permutation_app_head, E2.
Qed.

Lemma filter_split_perm : forall (f : candidate -> bool) cs,
    Permutation (List.filter f cs ++ List.filter (fun c => negb (f c)) cs) cs.
Proof.
    intros f cs; induction cs as [|c cs IH]; simpl; auto.
    destruct (f c); simpl; [apply perm_skip, IH|].
    eapply perm_trans; [apply Permutation_sym, Permutation_middle | apply perm_skip, IH].
Qed.

Lemma map_tag : forall (d : depth) cs, List.map fst (List.map (fun c : candidate => (c, d)) cs) = cs.
Proof. intros d cs; rewrite map_map; apply map_id. Qed.

(* every copy is checked, once *)
Theorem select_each_once : forall fp rp cs, Permutation (List.map fst (select fp rp cs)) cs.
Proof.
    intros fp rp cs. unfold select.
    set (hashed := List.filter c_hashed cs).
    destruct (pick_some c_full _ _) as [f r] eqn:E1.
    destruct (pick_some c_sampled _ r) as [g s] eqn:E2.
    rewrite !map_app, !map_tag.
    apply pick_some_perm in E1. apply pick_some_perm in E2.
    eapply perm_trans; [|apply (filter_split_perm c_hashed cs)]. fold hashed.
    rewrite <- !app_assoc.
    eapply perm_trans; [|apply Permutation_app_tail, (filter_split_perm c_damaged hashed)].
    rewrite <- !app_assoc. apply Permutation_app_head.
    eapply perm_trans; [|apply Permutation_app_tail, E1].
    rewrite <- !app_assoc. apply Permutation_app_head.
    rewrite app_assoc. apply Permutation_app_tail, E2.
Qed.

Lemma in_tag : forall (d d' : depth) c cs,
    List.In (c, d') (List.map (fun c : candidate => (c, d)) cs) -> d' = d /\ List.In c cs.
Proof.
    intros d d' c cs H. apply in_map_iff in H. destruct H as [x [E H]]. injection E as -> ->; auto.
Qed.

(* data is only read of copies whose hashes are recorded *)
Theorem select_reads_hashed : forall fp rp cs c d,
    List.In (c, d) (select fp rp cs) -> d <> ByExists -> c_hashed c = true.
Proof.
    intros fp rp cs c d. unfold select.
    set (hashed := List.filter c_hashed cs).
    destruct (pick_some c_full _ _) as [f r] eqn:E1.
    destruct (pick_some c_sampled _ r) as [g s] eqn:E2.
    apply pick_some_perm in E1. apply pick_some_perm in E2.
    assert (Hh : forall x, List.In x hashed -> c_hashed x = true)
      by (intros x Hx; apply filter_In in Hx; apply Hx).
    assert (Hf : forall x, List.In x (f ++ r) -> c_hashed x = true).
    { intros x Hx. apply (Permutation_in _ E1) in Hx. apply filter_In in Hx. apply Hh, Hx. }
    intros H Hd. apply in_app_or in H. destruct H as [H|H].
    - apply in_tag in H. destruct H as [_ H]. apply in_app_or in H. destruct H as [H|H].
      + apply filter_In in H. apply Hh, H.
      + apply Hf, in_or_app; auto.
    - apply in_app_or in H. destruct H as [H|H].
      + apply in_tag in H. destruct H as [_ H]. apply Hf, in_or_app; right.
        eapply Permutation_in; [exact E2 | apply in_or_app; auto].
      + apply in_tag in H. destruct H; contradiction.
Qed.

(* a copy remembered as damaged is read in full again *)
Theorem select_damaged_full : forall fp rp cs c,
    List.In c cs -> c_hashed c = true -> c_damaged c = true -> List.In (c, ByFull) (select fp rp cs).
Proof.
    intros fp rp cs c Hc Hh Hd. unfold select.
    destruct (pick_some c_full _ _) as [f r]. destruct (pick_some c_sampled _ r) as [g s].
    apply in_or_app; left. apply in_map_iff. exists c; split; auto.
    apply in_or_app; left. apply filter_In; split; auto. apply filter_In; auto.
Qed.

(* the whole fraction reads every copy with hashes in full *)
Theorem select_all_full : forall rp cs c,
    List.In c cs -> c_hashed c = true -> List.In (c, ByFull) (select 1000000 rp cs).
Proof.
    intros rp cs c Hc Hh.
    destruct (c_damaged c) eqn:Hd; [apply select_damaged_full; auto|].
    unfold select. set (hashed := List.filter c_hashed cs).
    set (good := List.filter (fun c => negb (c_damaged c)) hashed).
    assert (Hg : List.In c good).
    { apply filter_In; split; [apply filter_In; auto | rewrite Hd; reflexivity]. }
    assert (Hle : List.length good <= quota 1000000 (N.of_nat (List.length hashed))).
    { assert (List.length good <= List.length hashed) by apply filter_length_le.
      unfold quota.
      assert (E : ((1000000 * N.of_nat (List.length hashed) + 999999) / 1000000 = N.of_nat (List.length hashed))%N).
      { rewrite N.mul_comm, N.div_add_l by discriminate. rewrite N.div_small by reflexivity. apply N.add_0_r. }
      rewrite E, N.min_id, Nat2N.id. assumption. }
    destruct (pick_some c_full _ good) as [f r] eqn:E1.
    destruct (pick_some c_sampled _ r) as [g s].
    apply in_or_app; left. apply in_map_iff. exists c; split; auto. apply in_or_app; right.
    unfold pick_some, first_by in E1.
    rewrite firstn_all2 in E1 by (rewrite (Permutation_length (by_key_perm _ _)); exact Hle).
    injection E1 as <- _.
    apply in_or_app; left. eapply Permutation_in; [apply Permutation_sym, by_key_perm | exact Hg].
Qed.

End Select.

(** * Receiving: a chunk is written to a temporary file, verified, and only then moved
    to its place; "" is an unknown hash *)

(* what is in the local chunk directory, which is a source as well *)
Inductive local_state : Type :=
    | LocalReady                (* a chunk with the expected content *)
    | LocalAbsent               (* none, or one of the wrong size *)
    | LocalDiffers (h : string) (* a chunk with another hash *)
    | LocalUnreadable.

Definition local_chunk (p sha3 : string) : local_state :=
    if negb (is_chunk_file (Filesystem.Path.from_string p)) then LocalAbsent
    else if String.eqb sha3 "" then LocalReady
    else match hash_file_range p 0 chunk_size with
         | Found h => if String.eqb h sha3 then LocalReady else LocalDiffers h
         | _ => LocalUnreadable
         end.

Theorem local_ready_chunk : forall p sha3,
    local_chunk p sha3 = LocalReady ->
    is_chunk_file (Filesystem.Path.from_string p) = true /\ (sha3 <> "" -> has_hash p sha3 = true).
Proof.
    intros p sha3. unfold local_chunk, has_hash.
    destruct (is_chunk_file _); simpl; [|discriminate].
    destruct (String.eqb sha3 "") eqn:E.
    { intros _; split; auto. apply String.eqb_eq in E; contradiction. }
    destruct (hash_file_range _ _ _) as [h| |c]; try discriminate.
    destruct (String.eqb h sha3); [auto|discriminate].
Qed.

(* one temporary file per run and sink, next to the target *)
Definition part_file (tag : string) (s : sink_type) (target : string) : string :=
    target ++ "." ++ tag ++ "." ++ Utilities.sha3_256 (sink_name s) ++ ".part".

(* moves a verified file to its place. A good chunk that is there stays; one that
   differs is renamed first, nothing of it is deleted *)
Definition install (tmp target sha3 : string) : copy_result :=
    let src := Filesystem.Path.from_string tmp in
    let tgt := Filesystem.Path.from_string target in
    match local_chunk target sha3 with
    | LocalReady => discard tmp Present
    | LocalAbsent => if Filesystem.rename src tgt then Copied else discard tmp (Failed copy_failed)
    | LocalDiffers h =>
        if negb (Filesystem.rename tgt (Filesystem.Path.from_string (target ++ "." ++ h ++ ".corrupt")))
        then discard tmp (Failed copy_failed)
        else if Filesystem.rename src tgt then Copied else discard tmp (Failed copy_failed)
    | LocalUnreadable => discard tmp (Failed read_failed)
    end.

(* the received file against the tags that its sink holds; without them it passes *)
Definition check_tags (s : sink_type) (k key tmp : string) : copy_result :=
    if String.eqb key "" then Copied else
    match get_tags s k (tmp ++ ".tag.part") with
    | Missing => Copied
    | Unreachable c => Retry c
    | Found tags =>
        match digest_file_range key tmp 0 chunk_size with
        | Found t => if String.eqb t (tag_at tags 0) then Copied else Failed bad_hash
        | _ => Failed read_failed
        end
    end.

(* the recorded hash decides; only without one the tags are asked *)
Definition check_received (sha3 key : string) (s : sink_type) (k tmp : string) : copy_result :=
    if String.eqb sha3 "" then check_tags s k key tmp
    else if has_hash tmp sha3 then Copied else Failed bad_hash.

Definition get_verified (tag : string) (expected tagkey : string -> string) (s : sink_type) (k : string) : copy_result :=
    let target := sink_local s k in
    let tmp := part_file tag s target in
    match get_file s k tmp with
    | Retry c => discard tmp (Retry c)
    | Failed c => discard tmp (Failed c)
    | Copied | Present =>
        match check_received (expected k) (tagkey k) s k tmp with
        | Copied | Present => install tmp target (expected k)
        | r => discard tmp r
        end
    end.

(* what a received file passed: the recorded hash, or the tags of its sink, if it
   has any *)
Definition passed (sha3 key : string) (s : sink_type) (k tmp : string) : Prop :=
    (sha3 <> "" -> has_hash tmp sha3 = true)
    /\ (sha3 = "" -> key <> "" ->
        get_tags s k (tmp ++ ".tag.part") = Missing
        \/ exists tags, get_tags s k (tmp ++ ".tag.part") = Found tags
                        /\ digest_file_range key tmp 0 chunk_size = Found (tag_at tags 0)).

Lemma check_received_ok : forall sha3 key s k tmp,
    is_ok (check_received sha3 key s k tmp) = true -> passed sha3 key s k tmp.
Proof.
    intros sha3 key s k tmp. unfold check_received, passed.
    destruct (String.eqb sha3 "") eqn:E.
    - apply String.eqb_eq in E. intro H. split; [contradiction|]. intros _ Hk.
      unfold check_tags in H. destruct (String.eqb key "") eqn:Ek.
      { apply String.eqb_eq in Ek; contradiction. }
      destruct (get_tags _ _ _) as [tags| |c]; auto; [|discriminate].
      right. exists tags; split; auto.
      destruct (digest_file_range _ _ _ _) as [t| |c]; try discriminate.
      destruct (String.eqb t (tag_at tags 0)) eqn:Et; [|discriminate].
      apply String.eqb_eq in Et; subst; auto.
    - destruct (has_hash tmp sha3) eqn:Eh; [|discriminate].
      intros _; split; auto. intro H0; rewrite H0 in E; discriminate.
Qed.

Lemma discard_ok : forall tmp r, is_ok (discard tmp r) = true -> discard tmp r = r /\ is_ok r = true.
Proof. intros tmp r; unfold discard; destruct (clear_partial _); [auto|discriminate]. Qed.

Lemma install_ok : forall tmp target sha3,
    is_ok (install tmp target sha3) = true ->
    Filesystem.rename (Filesystem.Path.from_string tmp) (Filesystem.Path.from_string target) = true
    \/ local_chunk target sha3 = LocalReady.
Proof.
    intros tmp target sha3. unfold install.
    destruct (local_chunk target sha3) as [| |h|] eqn:E; auto.
    - destruct (Filesystem.rename _ _) eqn:R; auto.
      intro H; apply discard_ok in H; destruct H; discriminate.
    - destruct (negb _); [intro H; apply discard_ok in H; destruct H; discriminate|].
      destruct (Filesystem.rename (Filesystem.Path.from_string tmp) _) eqn:R; auto.
      intro H; apply discard_ok in H; destruct H; discriminate.
    - intro H; apply discard_ok in H; destruct H; discriminate.
Qed.

(* success: the temporary file passed the check, and it was moved to the target,
   or the target already was good *)
Theorem get_verified_ok : forall tag expected tagkey s k,
    is_ok (get_verified tag expected tagkey s k) = true ->
    let target := sink_local s k in
    let tmp := part_file tag s target in
    passed (expected k) (tagkey k) s k tmp
    /\ (Filesystem.rename (Filesystem.Path.from_string tmp) (Filesystem.Path.from_string target) = true
        \/ local_chunk target (expected k) = LocalReady).
Proof.
    intros tag expected tagkey s k. unfold get_verified. cbv zeta.
    destruct (get_file _ _ _).
    3, 4: intro H; apply discard_ok in H; destruct H; discriminate.
    all: destruct (check_received _ _ _ _ _) eqn:E;
         try (intro H; apply discard_ok in H; destruct H; discriminate).
    all: intro H; split; [apply check_received_ok; rewrite E; reflexivity | apply install_ok; auto].
Qed.

(** * Repair: a copy that is lost or damaged is written again from a good local chunk *)

(* only what the sink answered about is touched *)
Definition needs_repair (r : probe_result) : bool :=
    match r with Lost | WrongSize | Damaged => true | Healthy | NoAnswer _ => false end.

(* what the sink holds now, read in full *)
Definition probe_full (s : sink_type) (k sha3 : string) : probe_result :=
    probe (sink_size s k) (sink_hash_range s k) (ProbeFull sha3).

(* writes the local chunk, reads it back and writes its tags (key "": none) *)
Definition rewrite (s : sink_type) (k sha3 key : string) : copy_result :=
    match put_chunk s k with
    | Retry c => Retry c
    | Failed c => Failed c
    | Copied | Present =>
        match probe_full s k sha3 with
        | Healthy =>
            if String.eqb key "" then Copied
            else match put_tags s k key with
                 | Copied | Present => Copied
                 | e => e
                 end
        | NoAnswer c => Retry c
        | _ => Retry bad_hash
        end
    end.

(* nothing on the sink is touched unless the local chunk has the recorded hash. The
   sink is asked again: a copy that is good stays; an object in the way is removed
   first, as a put may keep one of the right size *)
Definition repair_copy (expected tagkey : string -> string) (s : sink_type) (k : string) : copy_result :=
    let sha3 := expected k in
    if String.eqb sha3 "" then Failed bad_hash
    else if negb (has_hash (sink_local s k) sha3) then Failed bad_hash
    else match probe_full s k sha3 with
         | Healthy => Present
         | NoAnswer c => Retry c
         | Lost => rewrite s k sha3 (tagkey k)
         | WrongSize | Damaged =>
             match sink_remove s k with
             | Retry c => Retry c
             | Failed c => Failed c
             | Copied | Present => rewrite s k sha3 (tagkey k)
             end
         end.

(* every planned repair is run as a distribution is: in parallel, with retries *)
Definition repair (expected tagkey : string -> string) (p : list (sink_type * list string))
    : list (final sink_type string) * list measurement :=
    run_all (repair_copy expected tagkey) no_hedge p.

(* without a good local chunk the sink is not accessed *)
Theorem repair_needs_local : forall expected tagkey s k,
    expected k = "" \/ has_hash (sink_local s k) (expected k) = false ->
    repair_copy expected tagkey s k = Failed bad_hash.
Proof.
    intros expected tagkey s k H. unfold repair_copy.
    destruct (String.eqb (expected k) "") eqn:E; auto.
    destruct H as [H|H]; [rewrite H in E; discriminate | rewrite H; reflexivity].
Qed.

Lemma rewrite_ok : forall s k sha3 key, is_ok (rewrite s k sha3 key) = true -> probe_full s k sha3 = Healthy.
Proof.
    intros s k sha3 key. unfold rewrite. destruct (put_chunk s k); try discriminate;
    destruct (probe_full s k sha3); try discriminate; auto.
Qed.

(* a repair is only reported if the sink answered with the recorded chunk *)
Theorem repair_ok : forall expected tagkey s k,
    is_ok (repair_copy expected tagkey s k) = true ->
    has_hash (sink_local s k) (expected k) = true /\ probe_full s k (expected k) = Healthy.
Proof.
    intros expected tagkey s k. unfold repair_copy.
    destruct (String.eqb (expected k) ""); [discriminate|].
    destruct (has_hash _ _) eqn:Eh; simpl negb; cbv iota; [|discriminate].
    destruct (probe_full s k (expected k)) eqn:E; try discriminate.
    - auto.
    - intro H; apply rewrite_ok in H; congruence.
    - destruct (sink_remove s k); try discriminate; intro H; apply rewrite_ok in H; congruence.
    - destruct (sink_remove s k); try discriminate; intro H; apply rewrite_ok in H; congruence.
Qed.

(** * Measurements: what is known about a sink *)

Module DurationOrder <: Orders.TotalLeBool.
    Definition t : Type := N.
    Definition leb (x y : t) : bool := N.leb x y.
    Theorem leb_total : forall x y, leb x y = true \/ leb y x = true.
    Proof. intros x y; unfold leb; rewrite !N.leb_le; lia. Qed.
End DurationOrder.
Module DurationSort := Mergesort.Sort DurationOrder.

Section Statistics.
Open Scope N_scope.

Record stats : Type :=
    mkstats {
        st_lat_us : N;      (* time to first byte, EWMA *)
        st_bw : N;          (* bytes per second after the first byte, EWMA *)
        st_samples : N;     (* successful transfers behind the two, decaying *)
        st_ok : N;
        st_failed : N;
        st_consec : N;      (* failures since the last success *)
        st_recent : list N  (* durations of the last transfers in us, newest first *)
    }.

Definition no_stats : stats := mkstats 0 0 0 0 0 0 [].

(* alpha = 0.2 *)
Definition ewma (old new : N) : N := (4 * old + new) / 5.

Definition bandwidth (us lat : N) : N := chunk_size * 1000000 / N.max 1 (us - lat).

Definition recent_max : nat := 20.
Definition recent (us : N) (l : list N) : list N := List.firstn recent_max (us :: l).

Definition failure (s : stats) : stats :=
    mkstats s.(st_lat_us) s.(st_bw) s.(st_samples) s.(st_ok) (s.(st_failed) + 1) (s.(st_consec) + 1) s.(st_recent).

(* a transfer given up after m_us would have taken longer: it can only lower the
   speed, and it is no failure *)
Definition observe_abandoned (s : stats) (us : N) : stats :=
    let bw := bandwidth us 0 in
    let first := N.eqb s.(st_samples) 0 in
    mkstats s.(st_lat_us)
            (if first then bw else if bw <? s.(st_bw) then ewma s.(st_bw) bw else s.(st_bw))
            (s.(st_samples) + 1) s.(st_ok) s.(st_failed) s.(st_consec) (recent us s.(st_recent)).

(* a chunk that was already there says nothing about the sink *)
Definition observe (s : stats) (m : measurement) : stats :=
    match m.(m_result) with
    | Present => s
    | Copied =>
        let lat := N.min m.(m_lat_us) m.(m_us) in
        let bw := bandwidth m.(m_us) lat in
        let first := N.eqb s.(st_samples) 0 in
        mkstats (if first then lat else ewma s.(st_lat_us) lat)
                (if first then bw else ewma s.(st_bw) bw)
                (s.(st_samples) + 1) (s.(st_ok) + 1) s.(st_failed) 0 (recent m.(m_us) s.(st_recent))
    | Retry _ => failure s
    | Failed c => if Z.eqb c hedged_out then observe_abandoned s m.(m_us) else failure s
    end.

Definition half_life_s : N := 604800.     (* 7 days *)

(* old measurements weigh less: their number halves every half-life *)
Definition aged (age_s : N) (s : stats) : stats :=
    mkstats s.(st_lat_us) s.(st_bw) (N.shiftr s.(st_samples) (age_s / half_life_s))
            s.(st_ok) s.(st_failed) s.(st_consec) s.(st_recent).

Theorem observe_recent_bounded : forall s m,
    (List.length s.(st_recent) <= recent_max)%nat -> (List.length (observe s m).(st_recent) <= recent_max)%nat.
Proof.
    intros s m H.
    assert (Hr : forall us, (List.length (recent us s.(st_recent)) <= recent_max)%nat)
      by (intro us; apply firstn_le_length).
    unfold observe. destruct (m_result m) as [| |code|code]; auto.
    - apply Hr.
    - destruct (Z.eqb code hedged_out); auto. apply Hr.
Qed.

(* the 95th percentile of the recent durations; unknown below 5 of them *)
Definition p95_min : nat := 5.
Definition p95 (s : stats) : option N :=
    let l := DurationSort.sort s.(st_recent) in
    let n := List.length l in
    if Nat.ltb n p95_min then None else List.nth_error l (Nat.div (n * 95 + 99) 100 - 1)%nat.

Theorem p95_measured : forall s v, p95 s = Some v -> List.In v s.(st_recent).
Proof.
    intros s v. unfold p95. destruct (Nat.ltb _ _); [discriminate|].
    intro H. apply nth_error_In in H.
    eapply Permutation_in; [apply Permutation_sym, DurationSort.Permuted_sort | exact H].
Qed.

(* the prior counts as a few samples, so that measurements take over quickly *)
Definition prior_weight : N := 3.
Definition blend (prior measured samples : N) : N :=
    (prior_weight * prior + samples * measured) / (prior_weight + samples).

Inductive gate : Type := Closed | HalfOpen | Open.

Definition max_consecutive : N := 3.
Definition backoff_s : N := 300.

(* the circuit breaker: after some failures a sink is left alone, then tried with one chunk *)
Definition breaker (age_s : N) (s : stats) : gate :=
    if s.(st_consec) <? max_consecutive then Closed
    else if age_s <? backoff_s then Open else HalfOpen.

End Statistics.

(** * Sourcing: which sink every chunk is fetched from *)

Record source : Type :=
    mksource {
        src_name : string;          (* of the sink *)
        src_prior_lat_us : N;
        src_prior_bw : N;           (* bytes per second *)
        src_egress : N;             (* price of a GB downloaded, in millionths *)
        src_get : N;                (* price of 1000 requests, in millionths *)
        src_stats : stats;
        src_age_s : N               (* since its last transfer *)
    }.

(* takes the measurements of this source into its statistics *)
Definition update_source (ms : list measurement) (s : source) : source :=
    match List.filter (fun m => String.eqb m.(m_sink) s.(src_name)) ms with
    | [] => s
    | mine => mksource s.(src_name) s.(src_prior_lat_us) s.(src_prior_bw) s.(src_egress) s.(src_get)
                       (List.fold_left observe mine s.(src_stats)) 0
    end.

Lemma update_source_name : forall ms s, (update_source ms s).(src_name) = s.(src_name).
Proof. intros ms s; unfold update_source; destruct (List.filter _ _); reflexivity. Qed.

Section Score.
Open Scope N_scope.

(* the expected time of fetching one chunk *)
Definition transfer_us (s : source) : N :=
    let st := s.(src_stats) in
    blend s.(src_prior_lat_us) st.(st_lat_us) st.(st_samples)
    + chunk_size * 1000000 / N.max 1 (blend s.(src_prior_bw) st.(st_bw) st.(st_samples)).

(* the price of one chunk as time: time_value is the seconds one waits to save one unit
   of currency, the prices are in millionths, so the product is in microseconds *)
Definition money_us (time_value : N) (s : source) : N :=
    time_value * (chunk_size * s.(src_egress) + s.(src_get) * 1000000) / 1000000000.

(* load: the chunks already given to this source *)
Definition score (time_value : N) (s : source) (load : N) : N :=
    ((load + 1) * transfer_us s + money_us time_value s) * (1 + s.(src_stats).(st_consec)).

End Score.

Module CountOrder <: Orders.TotalLeBool.
    Definition t : Type := (nat * (string * list string))%type.
    Definition leb (x y : t) : bool := Nat.leb (fst x) (fst y).
    Theorem leb_total : forall x y, leb x y = true \/ leb y x = true.
    Proof. intros x y; unfold leb; rewrite !Nat.leb_le; lia. Qed.
End CountOrder.
Module CountSort := Mergesort.Sort CountOrder.

(* for a chunk assigned to a sink: the second sink, and after how long it is asked *)
Record hedge : Type :=
    mkhedge { h_key : string; h_sink : string; h_after_us : N; h_backup : string }.

Section Assign.
Open Scope list_scope.

Variable time_value : N.
Variable explore : bool.            (* spend a few chunks on sources that are not the best *)
Variable lot : string -> N.         (* a random number per chunk key *)
Variable srcs : list source.

(* a chunk is its key and the names of the sinks that hold it *)
Notation chunk := (string * list string)%type.
Notation assignment := ((string * list string) * option string)%type.

Definition candidates_of (c : chunk) : list source :=
    List.filter (fun s => held_by s.(src_name) c) srcs.

Definition load (a : list assignment) (n : string) : N :=
    N.of_nat (List.length (List.filter
        (fun e => match snd e with Some m => String.eqb m n | None => false end) a)).

Definition allowed (a : list assignment) (s : source) : bool :=
    match breaker s.(src_age_s) s.(src_stats) with
    | Closed => true
    | HalfOpen => N.eqb (load a s.(src_name)) 0
    | Open => false
    end.

(* the candidates whose breaker allows it; if there is none, all of them: a chunk is
   not given up because its sources failed lately *)
Definition usable (a : list assignment) (cs : list source) : list source :=
    match List.filter (allowed a) cs with [] => cs | u => u end.

Fixpoint best (a : list assignment) (l : list source) : option source :=
    match l with
    | [] => None
    | s :: r =>
        match best a r with
        | None => Some s
        | Some b => if N.ltb (score time_value b (load a b.(src_name)))
                             (score time_value s (load a s.(src_name)))
                    then Some b else Some s
        end
    end.

Definition min_samples : N := 3.
Definition explore_ppm : N := 50000.      (* 5 % *)

(* when exploring: first a source that has hardly been measured, and now and then
   another one than the best, so that the estimates stay fresh *)
Definition select_source (a : list assignment) (r : N) (u : list source) : option source :=
    if negb explore then best a u else
    match List.find (fun s => N.ltb (s.(src_stats).(st_samples) + load a s.(src_name)) min_samples) u with
    | Some s => Some s
    | None =>
        match best a u with
        | None => None
        | Some b =>
            let others := List.filter (fun s => negb (String.eqb s.(src_name) b.(src_name))) u in
            if N.ltb (N.modulo r 1000000) explore_ppm
            then match List.nth_error others
                           (N.to_nat (N.modulo (r / 1000000) (N.of_nat (List.length others)))) with
                 | Some o => Some o
                 | None => Some b
                 end
            else Some b
        end
    end.

Definition assign_one (a : list assignment) (c : chunk) : assignment :=
    (c, option_map src_name (select_source a (lot (fst c)) (usable a (candidates_of c)))).

(* the chunk with the fewest candidates first *)
Definition fewest_first (cs : list chunk) : list chunk :=
    List.map snd (CountSort.sort (List.map (fun c => (List.length (candidates_of c), c)) cs)).

Definition assign (cs : list chunk) : list assignment :=
    List.fold_left (fun a c => a ++ [assign_one a c]) (fewest_first cs) [].

(* the source that takes over if the assigned one is slow: the best other candidate
   whose breaker allows it *)
Definition backup_of (a : list assignment) (c : chunk) (primary : string) : option string :=
    option_map src_name (best a (List.filter (allowed a)
        (List.filter (fun s => negb (String.eqb s.(src_name) primary)) (candidates_of c)))).

(* a second source is asked after twice the 95th percentile of the assigned one *)
Definition hedge_after (s : source) : option N := option_map (N.mul 2) (p95 s.(src_stats)).

Definition hedges (a : list assignment) : list hedge :=
    List.flat_map (fun e => match snd e with
        | None => []
        | Some n =>
            match List.find (fun s => String.eqb s.(src_name) n) srcs with
            | None => []
            | Some s => match hedge_after s, backup_of a (fst e) n with
                        | Some t, Some b => [mkhedge (fst (fst e)) n t b]
                        | _, _ => []
                        end
            end
        end) a.

Lemma fewest_first_perm : forall cs, Permutation (fewest_first cs) cs.
Proof.
    intro cs. unfold fewest_first.
    apply Permutation_trans with (List.map snd (List.map (fun c => (List.length (candidates_of c), c)) cs)).
    - apply Permutation_map, Permutation_sym, CountSort.Permuted_sort.
    - rewrite map_map. simpl. rewrite map_id. apply Permutation_refl.
Qed.

Lemma assign_fold : forall cs a,
    List.map fst (List.fold_left (fun a c => a ++ [assign_one a c]) cs a) = List.map fst a ++ cs
    /\ forall e, List.In e (List.fold_left (fun a c => a ++ [assign_one a c]) cs a) ->
                 List.In e a \/ exists b, e = assign_one b (fst e).
Proof.
    induction cs as [|c cs IH]; intro a; simpl.
    - rewrite app_nil_r; auto.
    - destruct (IH (a ++ [assign_one a c])) as [Hm Hi]. split.
      + rewrite Hm, map_app, <- app_assoc. reflexivity.
      + intros e He. destruct (Hi e He) as [H|H]; auto.
        apply in_app_or in H. destruct H as [H|[<-|[]]]; auto. right; exists a; reflexivity.
Qed.

Lemma assign_in : forall cs e, List.In e (assign cs) -> exists a, e = assign_one a (fst e).
Proof.
    intros cs e H. destruct (assign_fold (fewest_first cs) []) as [_ Hi].
    destruct (Hi e H) as [[]|Ha]; exact Ha.
Qed.

(* every chunk is considered, once *)
Theorem assign_each_once : forall cs, Permutation (List.map fst (assign cs)) cs.
Proof.
    intro cs. unfold assign. destruct (assign_fold (fewest_first cs) []) as [-> _].
    apply fewest_first_perm.
Qed.

Lemma usable_in : forall a cs s, List.In s (usable a cs) -> List.In s cs.
Proof.
    intros a cs s. unfold usable. destruct (List.filter (allowed a) cs) as [|x r] eqn:E; auto.
    rewrite <- E. intro H; apply filter_In in H; apply H.
Qed.

Lemma usable_empty : forall a cs, usable a cs = [] -> cs = [].
Proof. intros a cs. unfold usable. destruct (List.filter _ _); [auto|discriminate]. Qed.

Lemma best_in : forall a l s, best a l = Some s -> List.In s l.
Proof.
    intros a l; induction l as [|x r IH]; intros s H; simpl in H; [discriminate|].
    destruct (best a r) as [b|].
    - destruct (N.ltb _ _); injection H as <-; [right; auto | left; auto].
    - injection H as <-; left; auto.
Qed.

Lemma best_some : forall a l, l <> [] -> best a l <> None.
Proof.
    intros a [|x r] H; [contradiction|]. simpl.
    destruct (best a r); [destruct (N.ltb _ _)|]; discriminate.
Qed.

Lemma select_source_in : forall a r u s, select_source a r u = Some s -> List.In s u.
Proof.
    intros a r u s. unfold select_source.
    destruct explore; simpl; [|apply best_in].
    destruct (List.find _ u) as [x|] eqn:Ef.
    { intro H; injection H as <-. apply find_some in Ef; apply Ef. }
    destruct (best a u) as [b|] eqn:Eb; [|discriminate].
    destruct (N.ltb _ _); [|intro H; injection H as <-; eapply best_in; eauto].
    destruct (List.nth_error _ _) as [o|] eqn:En; intro H; injection H as <-.
    - apply nth_error_In in En. apply filter_In in En; apply En.
    - eapply best_in; eauto.
Qed.

Lemma select_source_none : forall a r u, select_source a r u = None -> u = [].
Proof.
    intros a r u H. destruct u as [|x u]; auto. exfalso.
    assert (Hb : best a (x :: u) <> None) by (apply best_some; discriminate).
    revert H. unfold select_source. destruct explore; simpl negb; cbv iota; [|exact Hb].
    destruct (List.find _ _); [discriminate|].
    destruct (best a (x :: u)); [|contradiction].
    destruct (N.ltb _ _); [destruct (List.nth_error _ _)|]; discriminate.
Qed.

(* a chunk is only assigned to a known source that holds it *)
Theorem assign_only_holders : forall cs c n,
    List.In (c, Some n) (assign cs) ->
    List.In n (snd c) /\ exists s, List.In s srcs /\ s.(src_name) = n.
Proof.
    intros cs c n H. apply assign_in in H. destruct H as [a H]. injection H as H.
    destruct (select_source _ _ _) as [s|] eqn:E; [|discriminate]. injection H as ->.
    apply select_source_in, usable_in, filter_In in E. destruct E as [Hs Hh].
    apply held_by_in in Hh. split; auto. exists s; auto.
Qed.

(* a chunk is only left out if no source holds it *)
Theorem assign_covers : forall cs c,
    List.In (c, None) (assign cs) -> candidates_of c = [].
Proof.
    intros cs c H. apply assign_in in H. destruct H as [a H]. injection H as H.
    destruct (select_source _ _ _) eqn:E; [discriminate|].
    apply select_source_none, usable_empty in E. exact E.
Qed.

(* a source with an open breaker is only used if no candidate has a closed one *)
Theorem assign_breaker : forall cs c n,
    List.In (c, Some n) (assign cs) ->
    exists s, List.In s (candidates_of c) /\ s.(src_name) = n
      /\ (breaker s.(src_age_s) s.(src_stats) <> Open
          \/ forall s', List.In s' (candidates_of c) -> breaker s'.(src_age_s) s'.(src_stats) <> Closed).
Proof.
    intros cs c n H. apply assign_in in H. destruct H as [a H]. injection H as H.
    destruct (select_source _ _ _) as [s|] eqn:E; [|discriminate]. injection H as ->.
    apply select_source_in in E. exists s. split; [eapply usable_in; eauto|]. split; auto.
    unfold usable in E. simpl fst in E.
    destruct (List.filter (allowed a) (candidates_of c)) as [|x r] eqn:Ef.
    - right. intros s' Hs' Hc.
      assert (Hin : List.In s' (List.filter (allowed a) (candidates_of c))).
      { apply filter_In; split; auto. unfold allowed; rewrite Hc; reflexivity. }
      rewrite Ef in Hin; contradiction.
    - left. rewrite <- Ef in E. apply filter_In in E. destruct E as [_ E].
      unfold allowed in E. intro Ho. rewrite Ho in E; discriminate.
Qed.

(* the second source is another one that holds the chunk *)
Theorem backup_other : forall a c p n,
    backup_of a c p = Some n ->
    n <> p /\ List.In n (snd c) /\ exists s, List.In s srcs /\ s.(src_name) = n.
Proof.
    intros a c p n. unfold backup_of. destruct (best _ _) as [s|] eqn:E; [|discriminate].
    intro H; injection H as <-. apply best_in, filter_In in E. destruct E as [E _].
    apply filter_In in E. destruct E as [E Hp]. apply filter_In in E. destruct E as [Hs Hh].
    split; [intro H; rewrite H, String.eqb_refl in Hp; discriminate|].
    split; [apply held_by_in in Hh; exact Hh | exists s; auto].
Qed.

End Assign.

(** * Fetch: in rounds, until every chunk is here or no source is left for it *)

Section Fetch.
Open Scope list_scope.

Variable Snk : Type.
Variable sname : Snk -> string.
(* runs a plan, with second sinks for slow chunks: the results, and the measurements *)
Variable round : list hedge -> list (Snk * list string) -> list (final Snk string) * list measurement.
Variable sinks : list Snk.
Variable time_value : N.
Variable explore : bool.
Variable lot : string -> N.

Definition grouped (a : list ((string * list string) * option string)) : list (Snk * list string) :=
    List.map (fun s => (s, List.map (fun e => fst (fst e))
        (List.filter (fun e => match snd e with Some n => String.eqb n (sname s) | None => false end) a)))
        sinks.

Definition fetched (fs : list (final Snk string)) (k : string) : bool :=
    List.existsb (fun f => String.eqb f.(f_key) k && is_ok f.(f_result)) fs.

(* what is left after a round: a chunk that was not fetched, without the source that
   failed; one that had no source is dropped *)
Definition left_over (fs : list (final Snk string)) (a : list ((string * list string) * option string))
    : list (string * list string) :=
    List.flat_map (fun e => match snd e with
        | None => []
        | Some n => if fetched fs (fst (fst e)) then []
                    else [(fst (fst e), List.filter (fun h => negb (String.eqb h n)) (snd (fst e)))]
        end) a.

Fixpoint fetch (fuel : nat) (srcs : list source) (todo : list (string * list string))
    (fs : list (final Snk string)) (ms : list measurement)
    : list (final Snk string) * list measurement :=
    match fuel with
    | O => (fs, ms)
    | S fuel' =>
        match todo with
        | [] => (fs, ms)
        | _ =>
            let a := assign time_value explore lot srcs todo in
            let '(fs1, ms1) := round (hedges time_value srcs a) (grouped a) in
            fetch fuel' (List.map (update_source ms1) srcs) (left_over fs1 a) (fs ++ fs1) (ms ++ ms1)
        end
    end.

Definition weight (cs : list (string * list string)) : nat :=
    List.list_sum (List.map (fun c => S (List.length (snd c))) cs).

(* every result comes from a round *)
Theorem fetch_from_round : forall fuel srcs todo fs ms f,
    List.In f (fst (fetch fuel srcs todo fs ms)) -> List.In f fs \/ exists h p, List.In f (fst (round h p)).
Proof.
    induction fuel as [|fuel IH]; intros srcs todo fs ms f H; simpl in H; auto.
    destruct todo as [|c todo]; auto.
    destruct (round _ _) as [fs1 ms1] eqn:E. apply IH in H. destruct H as [H|H]; auto.
    apply in_app_or in H. destruct H as [H|H]; auto. right. do 2 eexists. rewrite E. exact H.
Qed.

Lemma fetch_keeps : forall fuel srcs todo fs ms f,
    List.In f fs -> List.In f (fst (fetch fuel srcs todo fs ms)).
Proof.
    induction fuel as [|fuel IH]; intros srcs todo fs ms f H; simpl; auto.
    destruct todo as [|c todo]; auto.
    destruct (round _ _) as [fs1 ms1]. apply IH, in_or_app; auto.
Qed.

Lemma fetched_incl : forall fs fs' k,
    (forall f, List.In f fs -> List.In f fs') -> fetched fs k = true -> fetched fs' k = true.
Proof.
    intros fs fs' k Hi H. unfold fetched in *. apply existsb_exists in H.
    destruct H as [f [Hf Hb]]. apply existsb_exists. exists f; auto.
Qed.

Lemma filter_shorter : forall (n : string) l,
    List.In n l -> List.length (List.filter (fun h => negb (String.eqb h n)) l) < List.length l.
Proof.
    intros n l; induction l as [|x r IH]; intro H; [contradiction|]. simpl.
    destruct (String.eqb x n) eqn:E; simpl.
    - pose proof (filter_length_le (fun h => negb (String.eqb h n)) r). lia.
    - destruct H as [H|H]; [subst; rewrite String.eqb_refl in E; discriminate|].
      apply IH in H. lia.
Qed.

Lemma left_over_lighter : forall fs a,
    (forall c n, List.In (c, Some n) a -> List.In n (snd c)) ->
    weight (left_over fs a) + List.length a <= weight (List.map fst a).
Proof.
    intros fs a; induction a as [|[c o] a IH]; intro H; [simpl; auto|].
    assert (Ha : weight (left_over fs a) + List.length a <= weight (List.map fst a))
      by (apply IH; intros; apply H; right; auto).
    unfold weight, left_over in *. simpl. rewrite map_app, list_sum_app.
    destruct o as [n|]; simpl; [|lia].
    destruct (fetched fs (fst c)); simpl; [lia|].
    pose proof (filter_shorter n (snd c) (H c n (or_introl eq_refl))). lia.
Qed.

Section Complete.
(* the round gives a result for every planned copy *)
Hypothesis round_covers : forall h p sk,
    List.In sk (List.flat_map (fun sg => List.map (fun k => (fst sg, k)) (snd sg)) p) ->
    List.In sk (List.map (sk_f Snk string) (fst (round h p))).

Definition tried (fs : list (final Snk string)) (k n : string) : Prop :=
    exists f, List.In f fs /\ f.(f_key) = k /\ sname f.(f_sink) = n /\ is_ok f.(f_result) = false.

Lemma fetch_inv : forall fuel srcs todo fs ms k hs,
    weight todo < fuel ->
    (forall s, List.In s srcs -> exists x, List.In x sinks /\ sname x = s.(src_name)) ->
    List.In (k, hs) todo ->
    let r := fst (fetch fuel srcs todo fs ms) in
    fetched r k = true
    \/ forall n, List.In n hs -> List.In n (List.map src_name srcs) -> tried r k n.
Proof.
    induction fuel as [|fuel IH]; intros srcs todo fs ms k hs Hw Hs Hin; [lia|].
    cbn [fetch]. destruct todo as [|c0 todo0] eqn:Et; [contradiction|]. rewrite <- Et in *.
    clear Et c0 todo0.
    set (a := assign time_value explore lot srcs todo).
    destruct (round (hedges time_value srcs a) (grouped a)) as [fs1 ms1] eqn:Er. cbv zeta.
    assert (Hperm : Permutation (List.map fst a) todo) by apply assign_each_once.
    assert (He : exists o, List.In ((k, hs), o) a).
    { apply (Permutation_in _ (Permutation_sym Hperm)), in_map_iff in Hin.
      destruct Hin as [[c o] [E H]]. simpl in E; subst c. exists o; auto. }
    destruct He as [o He]. destruct o as [n0|].
    2: { right. intros n Hn Hm. exfalso. apply assign_covers in He.
         apply in_map_iff in Hm. destruct Hm as [s [E Hm]].
         assert (Hc : List.In s (candidates_of srcs (k, hs))).
         { apply filter_In; split; auto. apply held_by_in. simpl. rewrite E; auto. }
         rewrite He in Hc; contradiction. }
    destruct (assign_only_holders _ _ _ _ _ _ _ He) as [Hn0 [s0 [Hs0 En0]]].
    destruct (Hs s0 Hs0) as [x [Hx Ex]].
    (* the planned copy has a result *)
    assert (Hf : exists f, List.In f fs1 /\ f.(f_key) = k /\ sname f.(f_sink) = n0).
    { assert (Hp : List.In (x, k) (List.map (sk_f Snk string) fs1)).
      { change fs1 with (fst (fs1, ms1)). rewrite <- Er. apply round_covers, in_flat_map.
        eexists. split. { unfold grouped. apply in_map_iff. exists x; split; [reflexivity|auto]. }
        simpl. apply in_map_iff. exists k; split; auto.
        apply in_map_iff. exists ((k, hs), Some n0); split; auto.
        apply filter_In; split; auto. simpl. rewrite Ex, En0. apply String.eqb_refl. }
      apply in_map_iff in Hp. destruct Hp as [f [E Hf]]. unfold sk_f in E. injection E as E1 E2.
      exists f; repeat split; auto. rewrite E1, Ex; auto. }
    destruct Hf as [f [Hf [Hk Hsn]]].
    assert (Hkeep : forall g, List.In g fs1 ->
              List.In g (fst (fetch fuel (List.map (update_source ms1) srcs) (left_over fs1 a) (fs ++ fs1) (ms ++ ms1))))
      by (intros g Hg; apply fetch_keeps, in_or_app; auto).
    destruct (fetched fs1 k) eqn:Ef.
    { left. eapply fetched_incl; [exact Hkeep | exact Ef]. }
    assert (Hlt : weight (left_over fs1 a) < fuel).
    { assert (Hl := left_over_lighter fs1 a (fun c n H => proj1 (assign_only_holders _ _ _ _ _ _ _ H))).
      assert (Hweq : weight (List.map fst a) = weight todo)
        by (apply list_sum_perm, Permutation_map, Hperm).
      destruct a; [contradiction|]. simpl List.length in Hl. lia. }
    assert (Hs' : forall s, List.In s (List.map (update_source ms1) srcs) ->
              exists y, List.In y sinks /\ sname y = s.(src_name)).
    { intros s H. apply in_map_iff in H. destruct H as [s' [<- H]].
      rewrite update_source_name. auto. }
    assert (Hin' : List.In (k, List.filter (fun h => negb (String.eqb h n0)) hs) (left_over fs1 a)).
    { apply in_flat_map. exists ((k, hs), Some n0); split; auto. simpl. rewrite Ef. left; auto. }
    destruct (IH _ _ (fs ++ fs1) (ms ++ ms1) _ _ Hlt Hs' Hin') as [H|H]; [left; exact H|].
    right. intros n Hn Hm.
    destruct (String.eqb n n0) eqn:E.
    - apply String.eqb_eq in E; subst n. exists f; repeat split; auto.
      destruct (is_ok f.(f_result)) eqn:Eok; auto.
      assert (fetched fs1 k = true).
      { apply existsb_exists. exists f; split; auto. rewrite Hk, String.eqb_refl, Eok; reflexivity. }
      congruence.
    - apply H.
      + apply filter_In; split; auto. rewrite E; reflexivity.
      + rewrite map_map. erewrite map_ext; [exact Hm|]. intros; apply update_source_name.
Qed.

(* every chunk is fetched, or has failed on every known source that holds it *)
Theorem fetch_complete : forall srcs todo k hs,
    (forall s, List.In s srcs -> exists x, List.In x sinks /\ sname x = s.(src_name)) ->
    List.In (k, hs) todo ->
    let r := fst (fetch (S (weight todo)) srcs todo [] []) in
    fetched r k = true
    \/ forall n, List.In n hs -> List.In n (List.map src_name srcs) -> tried r k n.
Proof. intros; apply fetch_inv; auto. Qed.

End Complete.
End Fetch.

(* the second sink of a chunk, as the hedges of a round name it *)
Definition hedge_lookup (sinks : list sink_type) (h : list hedge) (s : sink_type) (k : string)
    : option (N * sink_type) :=
    match List.find (fun x => String.eqb x.(h_key) k && String.eqb x.(h_sink) (sink_name s)) h with
    | None => None
    | Some x => option_map (fun b => (x.(h_after_us), b))
                    (List.find (fun b => String.eqb (sink_name b) x.(h_backup)) sinks)
    end.

(* GET: every chunk from the best source that holds it, verified against its hash;
   one that takes too long is asked of a second source as well *)
Definition get_chunks (tag : string) (time_value : N) (explore : bool) (lot : string -> N) (expected tagkey : string -> string)
    (sinks : list sink_type) (srcs : list source) (todo : list (string * list string))
    : list (final sink_type string) * list measurement :=
    fetch sink_type sink_name (fun h => run_all (get_verified tag expected tagkey) (hedge_lookup sinks h))
          sinks time_value explore lot (S (weight todo)) srcs todo [] [].

(* a chunk reported as fetched was verified before it was moved to its place *)
Theorem get_chunks_verified : forall tag tv ex lot expected tagkey sinks srcs todo f,
    List.In f (fst (get_chunks tag tv ex lot expected tagkey sinks srcs todo)) -> is_ok f.(f_result) = true ->
    let target := sink_local f.(f_sink) f.(f_key) in
    let tmp := part_file tag f.(f_sink) target in
    passed (expected f.(f_key)) (tagkey f.(f_key)) f.(f_sink) f.(f_key) tmp
    /\ (Filesystem.rename (Filesystem.Path.from_string tmp) (Filesystem.Path.from_string target) = true
        \/ local_chunk target (expected f.(f_key)) = LocalReady).
Proof.
    intros tag tv ex lot expected tagkey sinks srcs todo f H Hok. unfold get_chunks in H.
    apply fetch_from_round in H. destruct H as [[]|[h [p H]]].
    apply run_all_ok_was_copied in H; auto. rewrite <- H in Hok. apply get_verified_ok; auto.
Qed.

Theorem get_chunks_complete : forall tag tv ex lot expected tagkey sinks srcs todo k hs,
    (forall s, List.In s srcs -> exists x, List.In x sinks /\ sink_name x = s.(src_name)) ->
    List.In (k, hs) todo ->
    let r := fst (get_chunks tag tv ex lot expected tagkey sinks srcs todo) in
    fetched sink_type r k = true
    \/ forall n, List.In n hs -> List.In n (List.map src_name srcs) -> tried sink_type sink_name r k n.
Proof.
    intros. apply fetch_complete; auto. intros h p sk. apply run_all_covers.
Qed.

End Distribution.
