(** Decrypted assemblies as sealed, linearised cache slots.

    A decrypted assembly is striped: logical byte [i] lives in chunk [i mod n] at offset [i / n].
    {!adopt} transposes it once into a linear slot (logical byte [i] at offset [i]) and seals it
    with AES-256-CTR (or ChaCha20) under an ephemeral per-process key that never leaves memory;
    {!get} unseals only the requested bytes. Plaintext does not rest in the slot.

    Process-wide options are read from the environment at start-up (see {!configure}). *)

type t

type b = Mlcpp_cstdio.Cstdio.File.Buffer.ta

type cipher = Chacha20 | Aes256ctr

(** [configure ?seal ?cipher ?threads ()] changes the process-wide options; call it before the
    first {!adopt}. Defaults, overridden by the environment variables [LXR_SEAL] ([0], [off], [no],
    [false] disable sealing), [LXR_CIPHER] ([chacha20] or [aes256ctr]) and [LXR_THREADS]:
    sealing on, [Aes256ctr], threads = 0 (automatic: performance cores, at most 8). *)
val configure : ?seal:bool -> ?cipher:cipher -> ?threads:int -> unit -> unit

(** [adopt b] transposes and seals the striped plaintext [b] (size a multiple of 256 KiB) and
    overwrites [b] with zeros. @raise Assembly.Content_error if the size is not valid. *)
val adopt : b -> t

(** [get ~src ~sz ~pos ~tgt] copies [sz] plaintext bytes at logical position [pos] into [tgt];
    same results and errors as {!Assembly.get_content}.
    @raise Assembly.Content_error if the copy is rejected *)
val get : src:t -> sz:int -> pos:int -> tgt:b -> int

(** size in bytes of the assembly held by the slot *)
val length : t -> int

(** for tests only *)
module Debug : sig
  (** the bytes as stored (sealed unless sealing is off) *)
  val raw : t -> pos:int -> len:int -> string
end
