(**
      e L y K s e e R
*)

From Stdlib Require Import NArith PArith.
From Stdlib Require Import NArith.BinNat Lists.List Strings.String Program.Basics.

From LXR Require Import Assembly.
From LXR Require Import Configuration.
From LXR Require Import Conversion.
From LXR Require Import Cstdio.
From LXR Require Import Nchunks.
From LXR Require Import Store.
From LXR Require Import Tracer.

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

End Environment.