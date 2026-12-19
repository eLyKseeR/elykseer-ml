
val negb : bool -> bool

type nat =
| O
| S of nat

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> nat

val app : 'a1 list -> 'a1 list -> 'a1 list

type comparison =
| Eq
| Lt
| Gt

val compOpp : comparison -> comparison

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



val add : nat -> nat -> nat

val mul : nat -> nat -> nat

val sub : nat -> nat -> nat

val eqb : nat -> nat -> bool

val leb : nat -> nat -> bool

type positive =
| XI of positive
| XO of positive
| XH

type n =
| N0
| Npos of positive

type z =
| Z0
| Zpos of positive
| Zneg of positive

module type EqLtLe =
 sig
  type t
 end

module type TotalLeBool' =
 sig
  type t

  val leb : t -> t -> bool
 end

module MakeOrderTac :
 functor (O:EqLtLe) ->
 functor (P:sig
 end) ->
 sig
 end

module Nat :
 sig
  val pred : nat -> nat

  val eqb : nat -> nat -> bool

  val leb : nat -> nat -> bool

  val ltb : nat -> nat -> bool

  val compare : nat -> nat -> comparison

  val max : nat -> nat -> nat

  val min : nat -> nat -> nat

  val divmod : nat -> nat -> nat -> nat -> nat * nat

  val div : nat -> nat -> nat
 end

module Pos :
 sig
  val succ : positive -> positive

  val add : positive -> positive -> positive

  val add_carry : positive -> positive -> positive

  val pred_double : positive -> positive

  type mask =
  | IsNul
  | IsPos of positive
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : positive -> mask

  val sub_mask : positive -> positive -> mask

  val sub_mask_carry : positive -> positive -> mask

  val iter : ('a1 -> 'a1) -> 'a1 -> positive -> 'a1

  val compare_cont : comparison -> positive -> positive -> comparison

  val compare : positive -> positive -> comparison

  val eqb : positive -> positive -> bool

  val coq_Nsucc_double : n -> n

  val coq_Ndouble : n -> n

  val coq_land : positive -> positive -> n

  val iter_op : ('a1 -> 'a1 -> 'a1) -> positive -> 'a1 -> 'a1

  val to_nat : positive -> nat

  val of_succ_nat : nat -> positive
 end

module Coq_Pos :
 sig
  val succ : positive -> positive

  val add : positive -> positive -> positive

  val add_carry : positive -> positive -> positive

  val mul : positive -> positive -> positive

  val iter : ('a1 -> 'a1) -> 'a1 -> positive -> 'a1

  val compare_cont : comparison -> positive -> positive -> comparison

  val compare : positive -> positive -> comparison

  val iter_op : ('a1 -> 'a1 -> 'a1) -> positive -> 'a1 -> 'a1

  val to_nat : positive -> nat

  val pow : positive -> positive -> positive

  val min : positive -> positive -> positive

  val max : positive -> positive -> positive

  val of_nat : nat -> positive
 end

module N :
 sig
  val succ_double : n -> n

  val double : n -> n

  val sub : n -> n -> n

  val compare : n -> n -> comparison

  val leb : n -> n -> bool

  val pos_div_eucl : positive -> n -> n * n

  val coq_land : n -> n -> n

  val add : n -> n -> n

  val mul : n -> n -> n

  val eqb : n -> n -> bool

  val ltb : n -> n -> bool

  val min : n -> n -> n

  val max : n -> n -> n

  val div2 : n -> n

  val pow : n -> n -> n

  val div_eucl : n -> n -> n * n

  val div : n -> n -> n

  val modulo : n -> n -> n

  val shiftr : n -> n -> n

  val to_nat : n -> nat

  val of_nat : nat -> n
 end

module Z :
 sig
  val double : z -> z

  val succ_double : z -> z

  val pred_double : z -> z

  val pos_sub : positive -> positive -> z

  val add : z -> z -> z

  val opp : z -> z

  val sub : z -> z -> z

  val compare : z -> z -> comparison

  val leb : z -> z -> bool

  val ltb : z -> z -> bool

  val eqb : z -> z -> bool

  val max : z -> z -> z

  val min : z -> z -> z

  val to_nat : z -> nat

  val to_N : z -> n
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val seq : nat -> nat -> nat list

val repeat : 'a1 -> nat -> 'a1 list

val nth : nat -> 'a1 list -> 'a1 -> 'a1

val firstn : nat -> 'a1 list -> 'a1 list

val skipn : nat -> 'a1 list -> 'a1 list

val tl : 'a1 list -> 'a1 list

val nth_error : 'a1 list -> nat -> 'a1 option

val last : 'a1 list -> 'a1 -> 'a1

val removelast : 'a1 list -> 'a1 list

val rev : 'a1 list -> 'a1 list

val concat : 'a1 list list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list

val list_sum : nat list -> nat

val zero : char

val one : char

val shift : bool -> char -> char

val ascii_of_pos : positive -> char

val ascii_of_N : n -> char

val ascii_of_nat : nat -> char

val n_of_digits : bool list -> n

val n_of_ascii : char -> n

val nat_of_ascii : char -> nat

val compare0 : char -> char -> comparison

val compare1 : string -> string -> comparison

val length0 : string -> nat

val substring : nat -> nat -> string -> string



module Conversion :
 sig
  val pos2N : positive -> n

  val nat2N : nat -> n

  val i2p : int -> positive

  val p2i : positive -> int

  val i2z : int -> z

  val z2i : z -> int

  val i2n : int -> n

  val n2i : n -> int

  val i2s : int -> string
 end

module Nchunks :
 sig
  val max_n : positive

  val min_n : positive

  type t = positive

  val from_positive : positive -> t

  val from_int : int -> t

  val to_positive : t -> positive

  val to_N : t -> n
 end

module Cstdio :
 sig
  type coq_EncryptionState =
  | Plain
  | Encrypted

  val coq_EncryptionState_rect : 'a1 -> 'a1 -> coq_EncryptionState -> 'a1

  val coq_EncryptionState_rec : 'a1 -> 'a1 -> coq_EncryptionState -> 'a1

  type cstdio_buffer = Mlcpp_cstdio.Cstdio.File.Buffer.ta

  type mode = string

  val read_mode : mode

  val write_mode : mode

  val write_new_mode : mode

  val append_mode : mode

  type fptr = Mlcpp_cstdio.Cstdio.File.file

  val fopen : string -> mode -> fptr option

  val fclose : fptr -> unit option

  val fflush : fptr -> fptr option

  val fread : fptr -> n -> (n * cstdio_buffer) option

  val fwrite : fptr -> n -> cstdio_buffer -> n option

  val ftell : fptr -> n option

  val fseek : fptr -> n -> fptr option

  module type BUF =
   sig
    type buffer_t

    val buffer_create : n -> buffer_t

    val buffer_len : buffer_t -> n

    val calc_checksum : buffer_t -> string

    val copy_sz_pos : buffer_t -> n -> n -> buffer_t -> n -> n

    val from_buffer : cstdio_buffer -> buffer_t

    val to_buffer : buffer_t -> cstdio_buffer

    val state : coq_EncryptionState
   end

  module BufferEncrypted :
   BUF

  module BufferPlain :
   BUF

  val tag_len : n

  val cpp_encrypt_buffer :
    BufferPlain.buffer_t -> n -> string -> string -> string ->
    (n * BufferEncrypted.buffer_t) option

  val encrypt :
    BufferPlain.buffer_t -> string -> string -> string ->
    (n * BufferEncrypted.buffer_t) option

  val cpp_decrypt_buffer :
    BufferEncrypted.buffer_t -> string -> string -> string ->
    (n * BufferPlain.buffer_t) option

  val decrypt :
    BufferEncrypted.buffer_t -> string -> string -> string ->
    (n * BufferPlain.buffer_t) option
 end

module Tracer :
 sig
  type loglevel =
  | Coq_debug
  | Coq_info
  | Coq_warning
  | Coq_error

  val loglevel_rect : 'a1 -> 'a1 -> 'a1 -> 'a1 -> loglevel -> 'a1

  val loglevel_rec : 'a1 -> 'a1 -> 'a1 -> 'a1 -> loglevel -> 'a1

  type tracer = { logDebug : (string -> unit option);
                  logInfo : (string -> unit option);
                  logWarning : (string -> unit option);
                  logError : (string -> unit option) }

  val logDebug : tracer -> string -> unit option

  val logInfo : tracer -> string -> unit option

  val logWarning : tracer -> string -> unit option

  val logError : tracer -> string -> unit option

  val ignore : 'a1 -> unit option

  val nullTracer : tracer

  val output_stdout : loglevel -> string -> unit option

  val stdoutTracerDebug : tracer

  val stdoutTracerInfo : tracer

  val stdoutTracerWarning : tracer

  val stdoutTracerError : tracer

  val log : tracer -> loglevel -> string -> unit option

  val conditionalTrace :
    tracer -> bool -> loglevel -> string option -> (unit -> 'a1 option) ->
    loglevel -> string option -> (unit -> 'a1 option) -> 'a1 option

  val optionalTrace :
    tracer -> 'a2 option -> loglevel -> string option -> (unit -> 'a1 option)
    -> loglevel -> string option -> ('a2 -> 'a1 option) -> 'a1 option
 end

module Configuration :
 sig
  type configuration = { config_nchunks : Nchunks.t; path_chunks : string;
                         path_db : string; my_id : string;
                         trace : Tracer.tracer }

  val config_nchunks : configuration -> Nchunks.t

  val path_chunks : configuration -> string

  val path_db : configuration -> string

  val my_id : configuration -> string

  val trace : configuration -> Tracer.tracer
 end

module Filesystem :
 sig
  type path = Mlcpp_filesystem.Filesystem.path

  module Path :
   sig
    val to_string : path -> string

    val from_string : string -> path

    val append : path -> path -> path

    val temp_directory : unit -> path

    val file_exists : path -> bool

    val file_size : path -> n

    val filename : path -> path

    val extension : path -> path

    val parent : path -> path

    val root : path -> path

    val absolute : path -> path option

    val relative : path -> path option

    val proximate : path -> path option

    val canonical : path -> path option

    val weakly_canonical : path -> path option

    val path_type : path -> string

    val is_regular_file : path -> bool

    val is_directory : path -> bool

    val is_fifo : path -> bool

    val is_block_file : path -> bool

    val is_character_file : path -> bool

    val is_socket : path -> bool

    val is_symlink : path -> bool

    val is_other : path -> bool
   end

  module Permissions :
   sig
    type permissions = Mlcpp_filesystem.Filesystem.Permissions.permissions

    val get : path -> permissions option

    val set : path -> permissions -> bool

    val add : path -> permissions -> bool

    val remove : path -> permissions -> bool

    val to_string : permissions -> string

    val to_dec : permissions -> positive

    val to_oct : permissions -> positive

    val from_oct : positive -> permissions
   end

  val get_cwd : unit -> path

  val set_cwd : path -> bool

  val copy : path -> path -> bool

  val copy_file : path -> path -> bool

  val copy_symlink : path -> path -> bool

  val create_directory : path -> bool

  val create_directories : path -> bool

  val create_hard_link : path -> path -> bool

  val create_symlink : path -> path -> bool

  val create_directory_symlink : path -> path -> bool

  val equivalent : path -> path -> bool

  val hard_link_count : path -> positive

  val read_symlink : path -> path option

  val remove : path -> bool

  val remove_all : path -> positive

  val rename : path -> path -> bool

  val resize_file : path -> n -> bool

  val space : path -> n list

  type direntry = Mlcpp_filesystem.Filesystem.direntry

  module Direntry :
   sig
    val as_path : direntry -> path

    val as_string : direntry -> string

    val direntry_exists : direntry -> bool

    val is_regular_file : direntry -> bool

    val is_block_file : direntry -> bool

    val is_character_file : direntry -> bool

    val is_directory : direntry -> bool

    val is_fifo : direntry -> bool

    val is_other : direntry -> bool

    val is_socket : direntry -> bool

    val is_symlink : direntry -> bool

    val file_size : direntry -> n

    val hard_link_count : direntry -> n
   end

  val list_directory : path -> 'a1 -> (direntry -> 'a1 -> 'a1) -> 'a1
 end

module Utilities :
 sig
  val make_list : positive -> positive list

  val drop_list : nat -> 'a1 list -> 'a1 list

  val take_list : nat -> 'a1 list -> 'a1 list

  val rnd : n -> n

  val rnd256 : string -> string

  val sha3_256 : string -> string

  val now_ms : unit -> n

  val sleep_until : n -> n
 end

module Assembly :
 sig
  val chunkwidth : positive

  val chunklength : positive

  val chunksize : positive

  val chunksize_N : n

  val assemblysize : Nchunks.t -> n

  type aid_t = string

  val mkaid : Configuration.configuration -> aid_t

  val short_aid : aid_t -> string

  type snapshot_t = positive

  type assemblyinformation = { nchunks : Nchunks.t; aid : aid_t; apos : n }

  val nchunks : assemblyinformation -> Nchunks.t

  val aid : assemblyinformation -> aid_t

  val apos : assemblyinformation -> n

  type keyinformation = { ivec : string; pkey : string;
                          localnchunks : positive }

  val ivec : keyinformation -> string

  val pkey : keyinformation -> string

  val localnchunks : keyinformation -> positive

  type blockinformation = { blockid : positive; bchecksum : string;
                            blocksize : n; filepos : n; blockaid : aid_t;
                            blockapos : n }

  val blockid : blockinformation -> positive

  val bchecksum : blockinformation -> string

  val blocksize : blockinformation -> n

  val filepos : blockinformation -> n

  val blockaid : blockinformation -> aid_t

  val blockapos : blockinformation -> n

  module type ASS =
   sig
    type coq_B

    val create : Configuration.configuration -> assemblyinformation * coq_B

    val buffer_len : coq_B -> n

    val calc_checksum : coq_B -> string
   end

  module AssemblyPlainWritable :
   ASS

  module AssemblyEncrypted :
   ASS

  module AssemblyPlainFull :
   ASS

  type sealed_slot = Elykseer_base.Slot.t

  val sealed_slot_len : sealed_slot -> n

  val sealed_slot_create : n -> sealed_slot

  module AssemblyPlainSealed :
   ASS

  val set_apos : assemblyinformation -> n -> assemblyinformation

  val id_assembly_full_ainfo_from_writable :
    assemblyinformation -> assemblyinformation

  val id_assembly_full_buffer_from_writable :
    AssemblyPlainWritable.coq_B -> AssemblyPlainFull.coq_B

  val finish :
    assemblyinformation -> AssemblyPlainWritable.coq_B ->
    assemblyinformation * AssemblyPlainFull.coq_B

  val assembly_add_content :
    Cstdio.BufferPlain.buffer_t -> n -> n -> AssemblyPlainWritable.coq_B -> n

  val backup :
    assemblyinformation -> AssemblyPlainWritable.coq_B -> n ->
    Cstdio.BufferPlain.buffer_t -> assemblyinformation * blockinformation

  val id_buffer_t_from_full :
    AssemblyPlainFull.coq_B -> Cstdio.BufferPlain.buffer_t

  val id_assembly_enc_buffer_t_from_buf :
    Cstdio.BufferEncrypted.buffer_t -> AssemblyEncrypted.coq_B

  val encrypt :
    assemblyinformation -> AssemblyPlainFull.coq_B -> keyinformation ->
    (assemblyinformation * AssemblyEncrypted.coq_B) option

  val assembly_get_content :
    AssemblyPlainSealed.coq_B -> n -> n -> Cstdio.BufferPlain.buffer_t -> n

  val restore :
    AssemblyPlainSealed.coq_B -> blockinformation ->
    Cstdio.BufferPlain.buffer_t option

  val id_buffer_t_from_enc :
    AssemblyEncrypted.coq_B -> Cstdio.BufferEncrypted.buffer_t

  val adopt_sealed :
    Cstdio.BufferPlain.buffer_t -> AssemblyPlainSealed.coq_B option

  val decrypt :
    assemblyinformation -> AssemblyEncrypted.coq_B -> keyinformation ->
    (assemblyinformation * AssemblyPlainSealed.coq_B) option

  val chunk_identifier :
    Configuration.configuration -> aid_t -> positive -> string

  val chunk_identifier_path :
    Configuration.configuration -> aid_t -> positive -> string

  val load_chunk_from_path : string -> Cstdio.BufferEncrypted.buffer_t option

  val id_enc_from_buffer_t :
    Cstdio.BufferEncrypted.buffer_t -> AssemblyEncrypted.coq_B

  val source_chunks :
    Configuration.configuration -> aid_t -> positive list -> positive list

  val recall :
    Configuration.configuration -> assemblyinformation ->
    (assemblyinformation * AssemblyEncrypted.coq_B) option

  val store_chunk_to_path :
    string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> n

  val extract :
    Configuration.configuration -> assemblyinformation ->
    AssemblyEncrypted.coq_B -> n
 end

module Sort :
 functor (X:TotalLeBool') ->
 sig
  val merge : X.t list -> X.t list -> X.t list

  val merge_list_to_stack :
    X.t list option list -> X.t list -> X.t list option list

  val merge_stack : X.t list option list -> X.t list

  val iter_merge : X.t list option list -> X.t list -> X.t list

  val sort : X.t list -> X.t list

  val flatten_stack : X.t list option list -> X.t list
 end

module Filesupport :
 sig
  type filename = string

  type fileinformation = { fname : filename; fhash : string; fsize : 
                           n; fowner : string; fpermissions : n;
                           fmodified : string; fchecksum : string }

  val fname : fileinformation -> filename

  val fhash : fileinformation -> string

  val fsize : fileinformation -> n

  val fowner : fileinformation -> string

  val fpermissions : fileinformation -> n

  val fmodified : fileinformation -> string

  val fchecksum : fileinformation -> string

  val get_file_information :
    Configuration.configuration -> filename -> fileinformation
 end

module Store :
 sig
  type 'kVs store = { sconfig : Configuration.configuration; entries : 'kVs }

  val sconfig : 'a1 store -> Configuration.configuration

  val entries : 'a1 store -> 'a1

  val rec_find : string -> (string * 'a1) list -> 'a1 option

  val rec_find_all : string -> (string * 'a1) list -> 'a1 list -> 'a1 list

  module type STORE =
   sig
    type coq_K

    type coq_V

    type coq_KVs

    type coq_R

    val init : Configuration.configuration -> coq_R

    val add : coq_K -> coq_V -> coq_R -> coq_R

    val find : coq_K -> coq_R -> coq_V option

    val find_all : coq_K -> coq_R -> coq_V list
   end

  module KeyListStore :
   sig
    type coq_K = Assembly.aid_t

    type coq_V = Assembly.keyinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    val init : Configuration.configuration -> coq_R

    val add : coq_K -> coq_V -> coq_R -> coq_R

    val find : coq_K -> coq_R -> coq_V option

    val find_all : coq_K -> coq_R -> coq_V list
   end

  module FBlockListStore :
   sig
    type coq_K = string

    type coq_V = Assembly.blockinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    val init : Configuration.configuration -> coq_R

    val add : coq_K -> coq_V -> coq_R -> coq_R

    val find : coq_K -> coq_R -> coq_V option

    val find_all : coq_K -> coq_R -> coq_V list
   end

  module FileinformationStore :
   sig
    type coq_K = string

    type coq_V = Filesupport.fileinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    val init : Configuration.configuration -> coq_R

    val add : coq_K -> coq_V -> coq_R -> coq_R

    val find : coq_K -> coq_R -> coq_V option

    val find_all : coq_K -> coq_R -> coq_V list
   end
 end

module Environment :
 sig
  type 'aB environment = { cur_assembly : Assembly.assemblyinformation;
                           cur_buffer : 'aB;
                           econfig : Configuration.configuration }

  val cur_assembly : 'a1 environment -> Assembly.assemblyinformation

  val cur_buffer : 'a1 environment -> 'a1

  val econfig : 'a1 environment -> Configuration.configuration

  val cpp_mk_key256 : unit -> string

  val cpp_mk_key128 : unit -> string

  module type ENV =
   sig
    type coq_AB

    type coq_E = coq_AB environment

    val initial_environment : Configuration.configuration -> coq_E
   end

  module EnvironmentWritable :
   sig
    type coq_AB = Assembly.AssemblyPlainWritable.coq_B

    type coq_E = coq_AB environment

    val initial_environment : Configuration.configuration -> coq_E

    val recreate_assembly : coq_AB environment -> coq_AB environment

    val finalise_assembly :
      coq_AB environment -> (Assembly.aid_t * Assembly.keyinformation) option

    val finalise_and_recreate_assembly :
      coq_AB environment -> (coq_AB
      environment * (Assembly.aid_t * Assembly.keyinformation)) option

    val backup :
      coq_AB environment -> string -> n -> Cstdio.BufferPlain.buffer_t ->
      (coq_AB
      environment * (Assembly.blockinformation * (Assembly.aid_t * Assembly.keyinformation)
      option)) option
   end

  module EnvironmentReadable :
   sig
    type coq_AB = Assembly.AssemblyPlainSealed.coq_B

    type coq_E = coq_AB environment

    val initial_environment : Configuration.configuration -> coq_E

    val restore_assembly :
      Configuration.configuration -> Assembly.aid_t ->
      Assembly.keyinformation -> coq_AB environment option
   end

  module BlockKey :
   sig
    type t = nat * (string * Assembly.blockinformation)

    val lex : comparison -> comparison -> comparison

    val cmp : t -> t -> comparison

    val leb : t -> t -> bool
   end

  module BlockSort :
   sig
    val merge :
      (nat * (string * Assembly.blockinformation)) list ->
      (nat * (string * Assembly.blockinformation)) list ->
      (nat * (string * Assembly.blockinformation)) list

    val merge_list_to_stack :
      (nat * (string * Assembly.blockinformation)) list option list ->
      (nat * (string * Assembly.blockinformation)) list ->
      (nat * (string * Assembly.blockinformation)) list option list

    val merge_stack :
      (nat * (string * Assembly.blockinformation)) list option list ->
      (nat * (string * Assembly.blockinformation)) list

    val iter_merge :
      (nat * (string * Assembly.blockinformation)) list option list ->
      (nat * (string * Assembly.blockinformation)) list ->
      (nat * (string * Assembly.blockinformation)) list

    val sort :
      (nat * (string * Assembly.blockinformation)) list ->
      (nat * (string * Assembly.blockinformation)) list

    val flatten_stack :
      (nat * (string * Assembly.blockinformation)) list option list ->
      (nat * (string * Assembly.blockinformation)) list
   end

  val group_runs :
    (string * Assembly.blockinformation) list ->
    (string * Assembly.blockinformation list) list

  val number_down :
    nat -> Assembly.blockinformation list -> Assembly.blockinformation list

  val consolidate_files :
    (string * Assembly.blockinformation) list ->
    (string * Assembly.blockinformation list) list
 end

module AssemblyCache :
 sig
  type readqueueentity = { rqaid : Assembly.aid_t; rqapos : n; rqrlen : 
                           n; rqfpos : n; rqchecksum : string }

  val rqaid : readqueueentity -> Assembly.aid_t

  val rqapos : readqueueentity -> n

  val rqrlen : readqueueentity -> n

  val rqfpos : readqueueentity -> n

  val rqchecksum : readqueueentity -> string

  type readqueueresult = { readrequest : readqueueentity;
                           rresult : Cstdio.BufferPlain.buffer_t }

  val readrequest : readqueueresult -> readqueueentity

  val rresult : readqueueresult -> Cstdio.BufferPlain.buffer_t

  type writequeueentity = { qfhash : string; qfpos : n;
                            qbuffer : Cstdio.BufferPlain.buffer_t }

  val qfhash : writequeueentity -> string

  val qfpos : writequeueentity -> n

  val qbuffer : writequeueentity -> Cstdio.BufferPlain.buffer_t

  val qsize : positive

  type readqueue =
    readqueueentity list
    (* singleton inductive, whose constructor was mkreadqueue *)

  val rqueue : readqueue -> readqueueentity list

  type writequeue =
    writequeueentity list
    (* singleton inductive, whose constructor was mkwritequeue *)

  val wqueue : writequeue -> writequeueentity list

  type assemblycache = { acenvs : Environment.EnvironmentReadable.coq_E list;
                         acsize : nat;
                         acwriteenv : Environment.EnvironmentWritable.coq_E
                                      option;
                         acconfig : Configuration.configuration;
                         acwriteq : writequeue; acreadq : readqueue;
                         acfbstore : Store.FBlockListStore.coq_R;
                         ackstore : Store.KeyListStore.coq_R;
                         acfistore : Store.FileinformationStore.coq_R }

  val acenvs : assemblycache -> Environment.EnvironmentReadable.coq_E list

  val acsize : assemblycache -> nat

  val acwriteenv :
    assemblycache -> Environment.EnvironmentWritable.coq_E option

  val acconfig : assemblycache -> Configuration.configuration

  val acwriteq : assemblycache -> writequeue

  val acreadq : assemblycache -> readqueue

  val acfbstore : assemblycache -> Store.FBlockListStore.coq_R

  val ackstore : assemblycache -> Store.KeyListStore.coq_R

  val acfistore : assemblycache -> Store.FileinformationStore.coq_R

  val prepare_assemblycache :
    Configuration.configuration -> positive -> bool -> assemblycache

  val enqueue_write_request :
    assemblycache -> writequeueentity -> bool * assemblycache

  val enqueue_read_request :
    assemblycache -> readqueueentity -> bool * assemblycache

  val try_restore_assembly :
    assemblycache -> Assembly.aid_t -> Environment.EnvironmentReadable.coq_E
    option

  val set_envs :
    assemblycache -> Environment.EnvironmentReadable.coq_E list ->
    assemblycache

  val add_fileinformation :
    assemblycache -> Filesupport.fileinformation -> assemblycache

  val add_fileblockinformation :
    assemblycache -> string -> Assembly.blockinformation -> assemblycache

  val ensure_assembly :
    assemblycache -> Assembly.aid_t ->
    (Environment.EnvironmentReadable.coq_E * assemblycache) option

  val run_read_requests :
    assemblycache -> readqueueentity list -> readqueueresult list ->
    readqueueentity list -> (readqueueresult list * readqueueentity
    list) * assemblycache

  val run_write_requests :
    assemblycache -> writequeueentity list -> assemblycache option

  val iterate_read_queue_report :
    assemblycache -> (readqueueresult list * readqueueentity
    list) * assemblycache

  val iterate_read_queue :
    assemblycache -> readqueueresult list * assemblycache

  val iterate_write_queue : assemblycache -> assemblycache option

  val flush : assemblycache -> assemblycache option

  val close : assemblycache -> assemblycache option
 end

type 'x compare2 =
| LT
| EQ
| GT

module type OrderedType =
 sig
  type t

  val compare : t -> t -> t compare2

  val eq_dec : t -> t -> bool
 end

module OrderedTypeFacts :
 functor (O:OrderedType) ->
 sig
  module TO :
   sig
    type t = O.t
   end

  module IsTO :
   sig
   end

  module OrderTac :
   sig
   end

  val eq_dec : O.t -> O.t -> bool

  val lt_dec : O.t -> O.t -> bool

  val eqb : O.t -> O.t -> bool
 end

module KeyOrderedType :
 functor (O:OrderedType) ->
 sig
  module MO :
   sig
    module TO :
     sig
      type t = O.t
     end

    module IsTO :
     sig
     end

    module OrderTac :
     sig
     end

    val eq_dec : O.t -> O.t -> bool

    val lt_dec : O.t -> O.t -> bool

    val eqb : O.t -> O.t -> bool
   end
 end

module String_as_OT :
 sig
  type t = string

  val cmp : string -> string -> comparison

  val compare : string -> string -> string compare2

  val eq_dec : string -> string -> bool
 end

module Raw :
 functor (X:OrderedType) ->
 sig
  module MX :
   sig
    module TO :
     sig
      type t = X.t
     end

    module IsTO :
     sig
     end

    module OrderTac :
     sig
     end

    val eq_dec : X.t -> X.t -> bool

    val lt_dec : X.t -> X.t -> bool

    val eqb : X.t -> X.t -> bool
   end

  module PX :
   sig
    module MO :
     sig
      module TO :
       sig
        type t = X.t
       end

      module IsTO :
       sig
       end

      module OrderTac :
       sig
       end

      val eq_dec : X.t -> X.t -> bool

      val lt_dec : X.t -> X.t -> bool

      val eqb : X.t -> X.t -> bool
     end
   end

  type key = X.t

  type 'elt t = (X.t * 'elt) list

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val mem : key -> 'a1 t -> bool

  val find : key -> 'a1 t -> 'a1 option

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val elements : 'a1 t -> 'a1 t

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val option_cons : key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

  val map2_l : ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

  val map2_r : ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

  val fold_right_pair :
    ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

  val map2_alt :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> (key * 'a3)
    list

  val at_least_one :
    'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

  val at_least_one_then_f :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option ->
    'a3 option
 end

module Make :
 functor (X:OrderedType) ->
 sig
  module Raw :
   sig
    module MX :
     sig
      module TO :
       sig
        type t = X.t
       end

      module IsTO :
       sig
       end

      module OrderTac :
       sig
       end

      val eq_dec : X.t -> X.t -> bool

      val lt_dec : X.t -> X.t -> bool

      val eqb : X.t -> X.t -> bool
     end

    module PX :
     sig
      module MO :
       sig
        module TO :
         sig
          type t = X.t
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : X.t -> X.t -> bool

        val lt_dec : X.t -> X.t -> bool

        val eqb : X.t -> X.t -> bool
       end
     end

    type key = X.t

    type 'elt t = (X.t * 'elt) list

    val empty : 'a1 t

    val is_empty : 'a1 t -> bool

    val mem : key -> 'a1 t -> bool

    val find : key -> 'a1 t -> 'a1 option

    val add : key -> 'a1 -> 'a1 t -> 'a1 t

    val remove : key -> 'a1 t -> 'a1 t

    val elements : 'a1 t -> 'a1 t

    val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

    val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

    val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

    val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

    val option_cons :
      key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

    val map2_l : ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

    val map2_r : ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

    val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

    val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

    val fold_right_pair :
      ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

    val map2_alt :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
      (key * 'a3) list

    val at_least_one :
      'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

    val at_least_one_then_f :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option ->
      'a3 option
   end

  module E :
   sig
    type t = X.t

    val compare : t -> t -> t compare2

    val eq_dec : t -> t -> bool
   end

  type key = E.t

  type 'elt slist =
    'elt Raw.t
    (* singleton inductive, whose constructor was Build_slist *)

  val this : 'a1 slist -> 'a1 Raw.t

  type 'elt t = 'elt slist

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val find : key -> 'a1 t -> 'a1 option

  val remove : key -> 'a1 t -> 'a1 t

  val mem : key -> 'a1 t -> bool

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val elements : 'a1 t -> (key * 'a1) list

  val cardinal : 'a1 t -> nat

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool
 end

module Distribution :
 sig
  module SMap :
   sig
    module Raw :
     sig
      module MX :
       sig
        module TO :
         sig
          type t = string
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : string -> string -> bool

        val lt_dec : string -> string -> bool

        val eqb : string -> string -> bool
       end

      module PX :
       sig
        module MO :
         sig
          module TO :
           sig
            type t = string
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : string -> string -> bool

          val lt_dec : string -> string -> bool

          val eqb : string -> string -> bool
         end
       end

      type key = string

      type 'elt t = (string * 'elt) list

      val empty : 'a1 t

      val is_empty : 'a1 t -> bool

      val mem : key -> 'a1 t -> bool

      val find : key -> 'a1 t -> 'a1 option

      val add : key -> 'a1 -> 'a1 t -> 'a1 t

      val remove : key -> 'a1 t -> 'a1 t

      val elements : 'a1 t -> 'a1 t

      val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

      val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

      val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

      val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

      val option_cons :
        key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

      val map2_l : ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

      val map2_r : ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

      val map2 :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

      val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

      val fold_right_pair :
        ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

      val map2_alt :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
        (key * 'a3) list

      val at_least_one :
        'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

      val at_least_one_then_f :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option
        -> 'a3 option
     end

    module E :
     sig
      type t = string

      val compare : string -> string -> string compare2

      val eq_dec : string -> string -> bool
     end

    type key = string

    type 'elt slist =
      'elt Raw.t
      (* singleton inductive, whose constructor was Build_slist *)

    val this : 'a1 slist -> 'a1 Raw.t

    type 'elt t = 'elt slist

    val empty : 'a1 t

    val is_empty : 'a1 t -> bool

    val add : key -> 'a1 -> 'a1 t -> 'a1 t

    val find : key -> 'a1 t -> 'a1 option

    val remove : key -> 'a1 t -> 'a1 t

    val mem : key -> 'a1 t -> bool

    val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

    val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

    val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

    val elements : 'a1 t -> (key * 'a1) list

    val cardinal : 'a1 t -> nat

    val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

    val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool
   end

  type copy_result =
  | Copied
  | Present
  | Retry of z
  | Failed of z

  val copy_result_rect :
    'a1 -> 'a1 -> (z -> 'a1) -> (z -> 'a1) -> copy_result -> 'a1

  val copy_result_rec :
    'a1 -> 'a1 -> (z -> 'a1) -> (z -> 'a1) -> copy_result -> 'a1

  val is_ok : copy_result -> bool

  type 'a lookup =
  | Found of 'a
  | Missing
  | Unreachable of z

  val lookup_rect : ('a1 -> 'a2) -> 'a2 -> (z -> 'a2) -> 'a1 lookup -> 'a2

  val lookup_rec : ('a1 -> 'a2) -> 'a2 -> (z -> 'a2) -> 'a1 lookup -> 'a2

  type direction =
  | PUT
  | GET

  val direction_rect : 'a1 -> 'a1 -> direction -> 'a1

  val direction_rec : 'a1 -> 'a1 -> direction -> 'a1

  type retrypolicy = { max_attempts : nat; base_delay_ms : n;
                       max_delay_ms : n; deadline_ms : n }

  val max_attempts : retrypolicy -> nat

  val base_delay_ms : retrypolicy -> n

  val max_delay_ms : retrypolicy -> n

  val deadline_ms : retrypolicy -> n

  val chunk_size : n

  type ('cONN, 'cREDS) sink = { name : string; creds : 'cREDS;
                                connection : 'cONN; localchunks : string;
                                retry : retrypolicy }

  val name : ('a1, 'a2) sink -> string

  val creds : ('a1, 'a2) sink -> 'a2

  val connection : ('a1, 'a2) sink -> 'a1

  val localchunks : ('a1, 'a2) sink -> string

  val retry : ('a1, 'a2) sink -> retrypolicy

  module type SINK =
   sig
    type coq_K = string

    type coq_CONN

    type coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init : Configuration.configuration -> string SMap.t -> coq_Sink option

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  val no_sink_dir : z

  val copy_failed : z

  val wrong_size : z

  val mkdir_failed : z

  val no_source : z

  val remove_failed : z

  val read_failed : z

  val no_result : z

  val bad_hash : z

  val hedged_out : z

  val local_path : ('a1, 'a2) sink -> string -> string

  val is_chunk_file : Filesystem.path -> bool

  val clear_partial : Filesystem.path -> bool

  val ensure_parent : Filesystem.path -> bool

  val close_with : Cstdio.fptr -> string lookup -> string lookup

  val hmac_sha3_256 : string -> string -> string

  val buffer_mac :
    string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> string

  val buffer_digest :
    string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> string

  val digest_file_range : string -> string -> n -> n -> string lookup

  val hash_file_range : string -> n -> n -> string lookup

  val sample : (n -> n) -> nat -> 'a1 list -> 'a1 list

  val is_chunk_name : string -> bool

  type fssink =
    string
    (* singleton inductive, whose constructor was mkfssink *)

  val fsbasepath : fssink -> string

  type fscredentials =
    string
    (* singleton inductive, whose constructor was mkfscredentials *)

  val fsuser : fscredentials -> string

  val fs_default_retry : retrypolicy

  module FSSink :
   sig
    type coq_K = string

    type coq_CONN = fssink

    type coq_CREDS = fscredentials

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init : Configuration.configuration -> string SMap.t -> coq_Sink option

    val sink_path : coq_Sink -> coq_K -> string

    val part_path : coq_Sink -> coq_K -> string

    val atomic_copy :
      Filesystem.path -> Filesystem.path -> Filesystem.path -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_keys : coq_Sink -> coq_K list

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  val is_2xx : z -> bool

  val s3_result : z -> copy_result

  val http_absent : z -> bool

  val curl_permanent : z list

  val curl_result : z -> copy_result

  val curl_absent : z -> bool

  val rclone_permanent : z list

  val rclone_result : z -> copy_result

  val rclone_absent : z -> bool

  val object_lookup :
    (z -> copy_result) -> (z -> bool) -> z -> 'a1 -> 'a1 lookup

  val s3_lookup : z -> 'a1 -> 'a1 lookup

  val s3_default_retry : retrypolicy

  module type TRANSPORT =
   sig
    type coq_CONN

    type coq_CREDS

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z

    val get : coq_CONN -> coq_CREDS -> string -> string -> z

    val head : coq_CONN -> coq_CREDS -> string -> z * n

    val range :
      coq_CONN -> coq_CREDS -> string -> string -> n -> n -> z * (n * string)

    val delete : coq_CONN -> coq_CREDS -> string -> z

    val list : coq_CONN -> coq_CREDS -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module ObjectSink :
   functor (T:TRANSPORT) ->
   sig
    type coq_K = string

    type coq_CONN = T.coq_CONN

    type coq_CREDS = T.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t -> (T.coq_CONN,
      T.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  val split_on : char -> string -> string list

  val all_chars : (char -> bool) -> string -> bool

  val ch_dash : char

  val ch_dot : char

  val is_region : string -> bool

  val extract_s3_region : string -> string

  type s3sink = { s3protocol : string; s3host : string; s3port : string;
                  s3bucket : string; s3prefix : string }

  val s3protocol : s3sink -> string

  val s3host : s3sink -> string

  val s3port : s3sink -> string

  val s3bucket : s3sink -> string

  val s3prefix : s3sink -> string

  type s3credentials = { s3user : string; s3password : string }

  val s3user : s3credentials -> string

  val s3password : s3credentials -> string

  val s3_put_object : s3sink -> s3credentials -> string -> string -> z

  val s3_get_object : s3sink -> s3credentials -> string -> string -> z

  val s3_list_objects : s3sink -> s3credentials -> string -> string list

  val s3_head_object : s3sink -> s3credentials -> string -> z * n

  val s3_get_range :
    s3sink -> s3credentials -> string -> string -> n -> n -> z * (n * string)

  val s3_delete_object : s3sink -> s3credentials -> string -> z

  val make_sink :
    Configuration.configuration -> string SMap.t -> retrypolicy -> 'a1 option
    -> 'a2 option -> ('a1, 'a2) sink option

  val field : string SMap.t -> string -> (string -> 'a1 option) -> 'a1 option

  module S3Transport :
   sig
    type coq_CONN = s3sink

    type coq_CREDS = s3credentials

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z

    val get : s3sink -> s3credentials -> string -> string -> z

    val head : s3sink -> s3credentials -> string -> z * n

    val range :
      s3sink -> s3credentials -> string -> string -> n -> n ->
      z * (n * string)

    val delete : s3sink -> s3credentials -> string -> z

    val list : coq_CONN -> coq_CREDS -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module S3Sink :
   sig
    type coq_K = string

    type coq_CONN = S3Transport.coq_CONN

    type coq_CREDS = S3Transport.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t -> (S3Transport.coq_CONN,
      S3Transport.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  type davsink = { davprotocol : string; davhost : string; davport : 
                   string; davbase : string }

  val davprotocol : davsink -> string

  val davhost : davsink -> string

  val davport : davsink -> string

  val davbase : davsink -> string

  type davcredentials = { davuser : string; davpassword : string }

  val davuser : davcredentials -> string

  val davpassword : davcredentials -> string

  val dav_put : davsink -> davcredentials -> string -> string -> string -> z

  val dav_get : davsink -> davcredentials -> string -> string -> z

  val dav_head : davsink -> davcredentials -> string -> z * n

  val dav_range :
    davsink -> davcredentials -> string -> string -> n -> n ->
    z * (n * string)

  val dav_delete : davsink -> davcredentials -> string -> z

  val dav_list : davsink -> davcredentials -> string list

  module DavTransport :
   sig
    type coq_CONN = davsink

    type coq_CREDS = davcredentials

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : davsink -> davcredentials -> string -> string -> string -> z

    val get : davsink -> davcredentials -> string -> string -> z

    val head : davsink -> davcredentials -> string -> z * n

    val range :
      davsink -> davcredentials -> string -> string -> n -> n ->
      z * (n * string)

    val delete : davsink -> davcredentials -> string -> z

    val list : davsink -> davcredentials -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module DavSink :
   sig
    type coq_K = string

    type coq_CONN = DavTransport.coq_CONN

    type coq_CREDS = DavTransport.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t -> (DavTransport.coq_CONN,
      DavTransport.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  type sftpsink = { sftphost : string; sftpport : string; sftpbase : 
                    string; sftpknownhosts : string }

  val sftphost : sftpsink -> string

  val sftpport : sftpsink -> string

  val sftpbase : sftpsink -> string

  val sftpknownhosts : sftpsink -> string

  type sftpcredentials = { sftpuser : string; sftpkeyfile : string;
                           sftppassphrase : string; sftppassword : string }

  val sftpuser : sftpcredentials -> string

  val sftpkeyfile : sftpcredentials -> string

  val sftppassphrase : sftpcredentials -> string

  val sftppassword : sftpcredentials -> string

  val sftp_put :
    sftpsink -> sftpcredentials -> string -> string -> string -> z

  val sftp_get : sftpsink -> sftpcredentials -> string -> string -> z

  val sftp_head : sftpsink -> sftpcredentials -> string -> z * n

  val sftp_range :
    sftpsink -> sftpcredentials -> string -> string -> n -> n ->
    z * (n * string)

  val sftp_delete : sftpsink -> sftpcredentials -> string -> z

  val sftp_list : sftpsink -> sftpcredentials -> string list

  module SftpTransport :
   sig
    type coq_CONN = sftpsink

    type coq_CREDS = sftpcredentials

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : sftpsink -> sftpcredentials -> string -> string -> string -> z

    val get : sftpsink -> sftpcredentials -> string -> string -> z

    val head : sftpsink -> sftpcredentials -> string -> z * n

    val range :
      sftpsink -> sftpcredentials -> string -> string -> n -> n ->
      z * (n * string)

    val delete : sftpsink -> sftpcredentials -> string -> z

    val list : sftpsink -> sftpcredentials -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module SftpSink :
   sig
    type coq_K = string

    type coq_CONN = SftpTransport.coq_CONN

    type coq_CREDS = SftpTransport.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t ->
      (SftpTransport.coq_CONN, SftpTransport.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  type rclonesink = { rcremote : string; rcpath : string; rcconfig : string }

  val rcremote : rclonesink -> string

  val rcpath : rclonesink -> string

  val rcconfig : rclonesink -> string

  val rclone_put : rclonesink -> unit -> string -> string -> string -> z

  val rclone_get : rclonesink -> unit -> string -> string -> z

  val rclone_head : rclonesink -> unit -> string -> z * n

  val rclone_range :
    rclonesink -> unit -> string -> string -> n -> n -> z * (n * string)

  val rclone_delete : rclonesink -> unit -> string -> z

  val rclone_list : rclonesink -> unit -> string list

  module RcloneTransport :
   sig
    type coq_CONN = rclonesink

    type coq_CREDS = unit

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : rclonesink -> unit -> string -> string -> string -> z

    val get : rclonesink -> unit -> string -> string -> z

    val head : rclonesink -> unit -> string -> z * n

    val range :
      rclonesink -> unit -> string -> string -> n -> n -> z * (n * string)

    val delete : rclonesink -> unit -> string -> z

    val list : rclonesink -> unit -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module RcloneSink :
   sig
    type coq_K = string

    type coq_CONN = RcloneTransport.coq_CONN

    type coq_CREDS = RcloneTransport.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t ->
      (RcloneTransport.coq_CONN, RcloneTransport.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  type imapsink = { imapprotocol : string; imaphost : string;
                    imapport : string; imapmailbox : string;
                    imapprefix : string }

  val imapprotocol : imapsink -> string

  val imaphost : imapsink -> string

  val imapport : imapsink -> string

  val imapmailbox : imapsink -> string

  val imapprefix : imapsink -> string

  type imapcredentials = { imapuser : string; imappassword : string }

  val imapuser : imapcredentials -> string

  val imappassword : imapcredentials -> string

  val imap_put : imapsink -> imapcredentials -> string -> string -> z

  val imap_get : imapsink -> imapcredentials -> string -> string -> z

  val imap_head : imapsink -> imapcredentials -> string -> z * n

  val imap_range :
    imapsink -> imapcredentials -> string -> string -> n -> n ->
    z * (n * string)

  val imap_delete : imapsink -> imapcredentials -> string -> z

  val imap_list : imapsink -> imapcredentials -> string list

  module ImapTransport :
   sig
    type coq_CONN = imapsink

    type coq_CREDS = imapcredentials

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z

    val get : imapsink -> imapcredentials -> string -> string -> z

    val head : imapsink -> imapcredentials -> string -> z * n

    val range :
      imapsink -> imapcredentials -> string -> string -> n -> n ->
      z * (n * string)

    val delete : imapsink -> imapcredentials -> string -> z

    val list : imapsink -> imapcredentials -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module ImapSink :
   sig
    type coq_K = string

    type coq_CONN = ImapTransport.coq_CONN

    type coq_CREDS = ImapTransport.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init :
      Configuration.configuration -> string SMap.t ->
      (ImapTransport.coq_CONN, ImapTransport.coq_CREDS) sink option

    val resource : coq_Sink -> coq_K -> string

    val part_resource : coq_Sink -> coq_K -> string

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val held : coq_K -> coq_Sink -> bool

    val upload : coq_K -> coq_Sink -> copy_result

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val delete_result : z -> copy_result

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val send_side : coq_K -> string -> coq_Sink -> copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  type sink_type =
  | S3 of S3Sink.coq_Sink
  | FS of FSSink.coq_Sink
  | DAV of DavSink.coq_Sink
  | SFTP of SftpSink.coq_Sink
  | RCLONE of RcloneSink.coq_Sink
  | IMAP of ImapSink.coq_Sink

  val sink_type_rect :
    (S3Sink.coq_Sink -> 'a1) -> (FSSink.coq_Sink -> 'a1) -> (DavSink.coq_Sink
    -> 'a1) -> (SftpSink.coq_Sink -> 'a1) -> (RcloneSink.coq_Sink -> 'a1) ->
    (ImapSink.coq_Sink -> 'a1) -> sink_type -> 'a1

  val sink_type_rec :
    (S3Sink.coq_Sink -> 'a1) -> (FSSink.coq_Sink -> 'a1) -> (DavSink.coq_Sink
    -> 'a1) -> (SftpSink.coq_Sink -> 'a1) -> (RcloneSink.coq_Sink -> 'a1) ->
    (ImapSink.coq_Sink -> 'a1) -> sink_type -> 'a1

  val sink_name : sink_type -> string

  val chunk_key_of_cid : string -> string

  val enumerate_chunk_keys :
    Configuration.configuration -> Assembly.aid_t -> Nchunks.t -> string list

  val distribute_aux : 'a1 list -> nat list -> 'a1 list list

  val distribute_by_weight : 'a1 list -> n list -> 'a1 list list

  val valid_weights : nat -> n -> n list -> bool

  val plan : 'a1 list -> n list -> 'a2 list -> ('a1 * 'a2 list) list option

  val held_by : string -> (string * string list) -> bool

  val unheld :
    ('a1 -> string) -> 'a1 list -> (string * string list) list -> string list

  val is_chunk_answer : n lookup -> bool

  val answered : n lookup -> bool

  val ask :
    ('a1 -> string -> n lookup) -> 'a1 list -> string list ->
    (string * ('a1 * n lookup) list) list

  val holders :
    ('a1 -> string) -> (string * ('a1 * n lookup) list) list ->
    (string * string list) list

  val all_answered : (string * ('a1 * n lookup) list) list -> bool

  val delay : retrypolicy -> nat -> n

  val max_att : retrypolicy -> nat

  type ('snk, 'ky) entry = { e_sink : 'snk; e_key : 'ky; e_attempt : 
                             nat; e_first : n; e_due : n; e_last : z }

  val e_sink : ('a1, 'a2) entry -> 'a1

  val e_key : ('a1, 'a2) entry -> 'a2

  val e_attempt : ('a1, 'a2) entry -> nat

  val e_first : ('a1, 'a2) entry -> n

  val e_due : ('a1, 'a2) entry -> n

  val e_last : ('a1, 'a2) entry -> z

  type ('snk, 'ky) final = { f_sink : 'snk; f_key : 'ky; f_attempts : 
                             nat; f_result : copy_result }

  val f_sink : ('a1, 'a2) final -> 'a1

  val f_key : ('a1, 'a2) final -> 'a2

  val f_attempts : ('a1, 'a2) final -> nat

  val f_result : ('a1, 'a2) final -> copy_result

  type 'snk event = { v_sink : 'snk; v_attempt : nat; v_start : n; v_first : n }

  val v_sink : 'a1 event -> 'a1

  val v_attempt : 'a1 event -> nat

  val v_start : 'a1 event -> n

  val v_first : 'a1 event -> n

  val initial_queue : ('a1 * 'a2 list) list -> ('a1, 'a2) entry list

  val pick :
    ('a1, 'a2) entry list -> (('a1, 'a2) entry * ('a1, 'a2) entry list) option

  val give_up : ('a1, 'a2) entry -> ('a1, 'a2) final

  type ('snk, 'ky) decision =
  | Requeue of ('snk, 'ky) entry
  | Final of ('snk, 'ky) final

  val decision_rect :
    (('a1, 'a2) entry -> 'a3) -> (('a1, 'a2) final -> 'a3) -> ('a1, 'a2)
    decision -> 'a3

  val decision_rec :
    (('a1, 'a2) entry -> 'a3) -> (('a1, 'a2) final -> 'a3) -> ('a1, 'a2)
    decision -> 'a3

  val decide :
    ('a1 -> retrypolicy) -> ('a1, 'a2) entry -> n -> n -> copy_result ->
    ('a1, 'a2) decision

  val schedule :
    ('a1 -> retrypolicy) -> ('a3 -> 'a1 -> 'a2 -> 'a3 * copy_result) -> ('a3
    -> 'a3 * n) -> ('a3 -> n -> 'a3 * n) -> nat -> 'a3 -> ('a1, 'a2) entry
    list -> ('a1, 'a2) final list -> 'a1 event list -> ('a3 * ('a1, 'a2)
    final list) * 'a1 event list

  val fuel_for : ('a1 -> retrypolicy) -> ('a1, 'a2) entry list -> nat

  val run_plan :
    ('a1 -> retrypolicy) -> ('a3 -> 'a1 -> 'a2 -> 'a3 * copy_result) -> ('a3
    -> 'a3 * n) -> ('a3 -> n -> 'a3 * n) -> 'a3 -> ('a1 * 'a2 list) list ->
    ('a3 * ('a1, 'a2) final list) * 'a1 event list

  val distribution_ok : ('a1, 'a2) final list -> bool

  val sk_e : ('a1, 'a2) entry -> 'a1 * 'a2

  val sk_f : ('a1, 'a2) final -> 'a1 * 'a2

  val remaining : ('a1 -> retrypolicy) -> ('a1, 'a2) entry -> nat

  val sink_policy : sink_type -> retrypolicy

  val put_chunk : sink_type -> string -> copy_result

  val get_file : sink_type -> string -> string -> copy_result

  type measurement = { m_sink : string; m_result : copy_result; m_us : 
                       n; m_lat_us : n }

  val m_sink : measurement -> string

  val m_result : measurement -> copy_result

  val m_us : measurement -> n

  val m_lat_us : measurement -> n

  val timed : (unit -> 'a1) -> 'a1 * (n * n)

  val parallel_map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

  val race :
    n -> ('a1 -> bool) -> (n -> 'a1) -> (unit -> 'a1) -> (unit -> 'a1) ->
    'a1 * 'a1 option

  val is_hedged_out : copy_result -> bool

  val settled : copy_result -> copy_result

  type world = measurement list * (sink_type, string) final list

  val attempt :
    (sink_type -> string -> copy_result) -> sink_type -> string -> unit ->
    copy_result * (n * n)

  val given_up : n -> copy_result * (n * n)

  val note :
    sink_type -> (copy_result * (n * n)) -> measurement list -> measurement
    list

  val measured :
    (sink_type -> string -> copy_result) -> (sink_type -> string ->
    (n * sink_type) option) -> world -> sink_type -> string ->
    world * copy_result

  val run_group :
    (sink_type -> string -> copy_result) -> (sink_type -> string ->
    (n * sink_type) option) -> (sink_type * string list) -> (sink_type,
    string) final list * measurement list

  val has_work : (sink_type * string list) -> bool

  val run_all :
    (sink_type -> string -> copy_result) -> (sink_type -> string ->
    (n * sink_type) option) -> (sink_type * string list) list -> (sink_type,
    string) final list * measurement list

  val planned : (sink_type * string list) list -> (sink_type * string) list

  val no_hedge : sink_type -> string -> (n * sink_type) option

  val sink_size : sink_type -> string -> n lookup

  val sink_digest : sink_type -> string -> string -> n -> n -> string lookup

  val sink_hash_range : sink_type -> string -> n -> n -> string lookup

  val sink_put_side : sink_type -> string -> string -> copy_result

  val sink_get_side : sink_type -> string -> n -> string -> bool lookup

  val sink_transient : sink_type -> z -> bool

  val sink_remove : sink_type -> string -> copy_result

  val restore_ok : string list -> ('a1, string) final list -> bool

  val segment_size : n

  val segments : n

  type probe_mode =
  | ProbeExists
  | ProbeRange of n * string
  | ProbeFull of string

  val probe_mode_rect :
    'a1 -> (n -> string -> 'a1) -> (string -> 'a1) -> probe_mode -> 'a1

  val probe_mode_rec :
    'a1 -> (n -> string -> 'a1) -> (string -> 'a1) -> probe_mode -> 'a1

  type probe_result =
  | Healthy
  | Lost
  | WrongSize
  | Damaged
  | NoAnswer of z

  val probe_result_rect :
    'a1 -> 'a1 -> 'a1 -> 'a1 -> (z -> 'a1) -> probe_result -> 'a1

  val probe_result_rec :
    'a1 -> 'a1 -> 'a1 -> 'a1 -> (z -> 'a1) -> probe_result -> 'a1

  val probe_data : probe_mode -> ((n * n) * string) option

  val probe :
    n lookup -> (n -> n -> string lookup) -> probe_mode -> probe_result

  val probe_bytes : probe_mode -> probe_result -> n

  val remember : probe_result -> probe_result -> probe_result

  val is_healthy : probe_result -> bool

  val at_risk : (string * probe_result list) list -> string list

  val chunk_tag_key : string -> string -> string

  val tag_name : string -> string

  val tag_ranges : (n * n) list

  val tags_size : n

  val tag_at : string -> nat -> string

  val make_tags : string -> string -> (n * n) list -> string option

  val write_file : string -> string -> bool

  val read_file : string -> string option

  val discard : string -> copy_result -> copy_result

  val sink_local : sink_type -> string -> string

  val put_tags : sink_type -> string -> string -> copy_result

  val get_tags : sink_type -> string -> string -> string lookup

  val tag_mode : n option -> string -> probe_mode

  val probe_tagged :
    n lookup -> (unit -> string lookup) -> (n -> n -> string lookup) -> n
    option -> probe_result * bool

  val has_hash : string -> string -> bool

  val taggable : string -> string -> string -> bool

  val put_tagged :
    (string -> string) -> (string -> string) -> sink_type -> string ->
    copy_result

  val run :
    (string -> string) -> (string -> string) -> (sink_type * string list)
    list -> (sink_type, string) final list * measurement list

  val chunk_challenge_key : string -> string -> string -> string

  val challenges_kept : n

  val new_challenges : n -> n -> n -> n list

  val make_challenges :
    string -> string -> string -> string -> string list -> (string * string)
    list

  val respond : sink_type -> string -> string -> n lookup * string

  val challenge_verdict : n lookup -> string -> string -> probe_result

  type candidate = { c_id : n; c_hashed : bool; c_damaged : bool;
                     c_sampled : n; c_full : n; c_lot : n }

  val c_id : candidate -> n

  val c_hashed : candidate -> bool

  val c_damaged : candidate -> bool

  val c_sampled : candidate -> n

  val c_full : candidate -> n

  val c_lot : candidate -> n

  type depth =
  | ByExists
  | ByRange
  | ByFull

  val depth_rect : 'a1 -> 'a1 -> 'a1 -> depth -> 'a1

  val depth_rec : 'a1 -> 'a1 -> 'a1 -> depth -> 'a1

  module KeyOrder :
   sig
    type t = n * candidate

    val leb : t -> t -> bool
   end

  module KeySort :
   sig
    val merge :
      (n * candidate) list -> (n * candidate) list -> (n * candidate) list

    val merge_list_to_stack :
      (n * candidate) list option list -> (n * candidate) list ->
      (n * candidate) list option list

    val merge_stack : (n * candidate) list option list -> (n * candidate) list

    val iter_merge :
      (n * candidate) list option list -> (n * candidate) list ->
      (n * candidate) list

    val sort : (n * candidate) list -> (n * candidate) list

    val flatten_stack :
      (n * candidate) list option list -> (n * candidate) list
   end

  val by_key : (candidate -> n) -> candidate list -> candidate list

  val quota : n -> n -> nat

  val first_by :
    (candidate -> n) -> nat -> candidate list -> candidate list * candidate
    list

  val pick_some :
    (candidate -> n) -> nat -> candidate list -> candidate list * candidate
    list

  val select : n -> n -> candidate list -> (candidate * depth) list

  val segment_of : candidate -> n

  type local_state =
  | LocalReady
  | LocalAbsent
  | LocalDiffers of string
  | LocalUnreadable

  val local_state_rect :
    'a1 -> 'a1 -> (string -> 'a1) -> 'a1 -> local_state -> 'a1

  val local_state_rec :
    'a1 -> 'a1 -> (string -> 'a1) -> 'a1 -> local_state -> 'a1

  val local_chunk : string -> string -> local_state

  val part_file : string -> sink_type -> string -> string

  val install : string -> string -> string -> copy_result

  val check_tags : sink_type -> string -> string -> string -> copy_result

  val check_received :
    string -> string -> sink_type -> string -> string -> copy_result

  val get_verified :
    string -> (string -> string) -> (string -> string) -> sink_type -> string
    -> copy_result

  val needs_repair : probe_result -> bool

  val probe_full : sink_type -> string -> string -> probe_result

  val rewrite : sink_type -> string -> string -> string -> copy_result

  val repair_copy :
    (string -> string) -> (string -> string) -> sink_type -> string ->
    copy_result

  val repair :
    (string -> string) -> (string -> string) -> (sink_type * string list)
    list -> (sink_type, string) final list * measurement list

  module DurationOrder :
   sig
    type t = n

    val leb : t -> t -> bool
   end

  module DurationSort :
   sig
    val merge : n list -> n list -> n list

    val merge_list_to_stack :
      n list option list -> n list -> n list option list

    val merge_stack : n list option list -> n list

    val iter_merge : n list option list -> n list -> n list

    val sort : n list -> n list

    val flatten_stack : n list option list -> n list
   end

  type stats = { st_lat_us : n; st_bw : n; st_samples : n; st_ok : n;
                 st_failed : n; st_consec : n; st_recent : n list }

  val st_lat_us : stats -> n

  val st_bw : stats -> n

  val st_samples : stats -> n

  val st_ok : stats -> n

  val st_failed : stats -> n

  val st_consec : stats -> n

  val st_recent : stats -> n list

  val no_stats : stats

  val ewma : n -> n -> n

  val bandwidth : n -> n -> n

  val recent_max : nat

  val recent : n -> n list -> n list

  val failure : stats -> stats

  val observe_abandoned : stats -> n -> stats

  val observe : stats -> measurement -> stats

  val half_life_s : n

  val aged : n -> stats -> stats

  val p95_min : nat

  val p95 : stats -> n option

  val prior_weight : n

  val blend : n -> n -> n -> n

  type gate =
  | Closed
  | HalfOpen
  | Open

  val gate_rect : 'a1 -> 'a1 -> 'a1 -> gate -> 'a1

  val gate_rec : 'a1 -> 'a1 -> 'a1 -> gate -> 'a1

  val max_consecutive : n

  val backoff_s : n

  val breaker : n -> stats -> gate

  type source = { src_name : string; src_prior_lat_us : n; src_prior_bw : 
                  n; src_egress : n; src_get : n; src_stats : stats;
                  src_age_s : n }

  val src_name : source -> string

  val src_prior_lat_us : source -> n

  val src_prior_bw : source -> n

  val src_egress : source -> n

  val src_get : source -> n

  val src_stats : source -> stats

  val src_age_s : source -> n

  val update_source : measurement list -> source -> source

  val transfer_us : source -> n

  val money_us : n -> source -> n

  val score : n -> source -> n -> n

  module CountOrder :
   sig
    type t = nat * (string * string list)

    val leb : t -> t -> bool
   end

  module CountSort :
   sig
    val merge :
      (nat * (string * string list)) list -> (nat * (string * string list))
      list -> (nat * (string * string list)) list

    val merge_list_to_stack :
      (nat * (string * string list)) list option list ->
      (nat * (string * string list)) list -> (nat * (string * string list))
      list option list

    val merge_stack :
      (nat * (string * string list)) list option list ->
      (nat * (string * string list)) list

    val iter_merge :
      (nat * (string * string list)) list option list ->
      (nat * (string * string list)) list -> (nat * (string * string list))
      list

    val sort :
      (nat * (string * string list)) list -> (nat * (string * string list))
      list

    val flatten_stack :
      (nat * (string * string list)) list option list ->
      (nat * (string * string list)) list
   end

  type hedge = { h_key : string; h_sink : string; h_after_us : n;
                 h_backup : string }

  val h_key : hedge -> string

  val h_sink : hedge -> string

  val h_after_us : hedge -> n

  val h_backup : hedge -> string

  val candidates_of : source list -> (string * string list) -> source list

  val load : ((string * string list) * string option) list -> string -> n

  val allowed :
    ((string * string list) * string option) list -> source -> bool

  val usable :
    ((string * string list) * string option) list -> source list -> source
    list

  val best :
    n -> ((string * string list) * string option) list -> source list ->
    source option

  val min_samples : n

  val explore_ppm : n

  val select_source :
    n -> bool -> ((string * string list) * string option) list -> n -> source
    list -> source option

  val assign_one :
    n -> bool -> (string -> n) -> source list -> ((string * string
    list) * string option) list -> (string * string list) -> (string * string
    list) * string option

  val fewest_first :
    source list -> (string * string list) list -> (string * string list) list

  val assign :
    n -> bool -> (string -> n) -> source list -> (string * string list) list
    -> ((string * string list) * string option) list

  val backup_of :
    n -> source list -> ((string * string list) * string option) list ->
    (string * string list) -> string -> string option

  val hedge_after : source -> n option

  val hedges :
    n -> source list -> ((string * string list) * string option) list ->
    hedge list

  val grouped :
    ('a1 -> string) -> 'a1 list -> ((string * string list) * string option)
    list -> ('a1 * string list) list

  val fetched : ('a1, string) final list -> string -> bool

  val left_over :
    ('a1, string) final list -> ((string * string list) * string option) list
    -> (string * string list) list

  val fetch :
    ('a1 -> string) -> (hedge list -> ('a1 * string list) list -> ('a1,
    string) final list * measurement list) -> 'a1 list -> n -> bool ->
    (string -> n) -> nat -> source list -> (string * string list) list ->
    ('a1, string) final list -> measurement list -> ('a1, string) final
    list * measurement list

  val weight : (string * string list) list -> nat

  val hedge_lookup :
    sink_type list -> hedge list -> sink_type -> string -> (n * sink_type)
    option

  val get_chunks :
    string -> n -> bool -> (string -> n) -> (string -> string) -> (string ->
    string) -> sink_type list -> source list -> (string * string list) list
    -> (sink_type, string) final list * measurement list
 end

module Processor :
 sig
  type processor = { config : Configuration.configuration;
                     cache : AssemblyCache.assemblycache }

  val config : processor -> Configuration.configuration

  val cache : processor -> AssemblyCache.assemblycache

  val cache_sz : positive

  val prepare_processor : Configuration.configuration -> bool -> processor

  val update_cache : processor -> AssemblyCache.assemblycache -> processor

  val backup_block :
    processor -> AssemblyCache.writequeueentity -> processor option

  val run_write_requests : processor -> processor option

  val close : processor -> processor option

  val block_sz : n

  val read_block :
    Cstdio.fptr -> Assembly.blockinformation -> Cstdio.BufferPlain.buffer_t
    option

  val rec_file_backup_inner :
    Assembly.blockinformation list -> processor -> string -> Cstdio.fptr ->
    (bool * processor) option

  val open_file_backup :
    processor -> Filesupport.fileinformation -> Assembly.blockinformation
    list -> processor option

  val internal_restore_to :
    processor -> Cstdio.fptr -> AssemblyCache.readqueueresult list -> n

  val restore_block_to :
    processor -> Cstdio.fptr -> AssemblyCache.assemblycache ->
    Assembly.blockinformation -> n * AssemblyCache.assemblycache

  val restore_file_to :
    processor -> Cstdio.fptr -> Assembly.blockinformation list ->
    n * AssemblyCache.assemblycache

  val prepare_blocks' :
    nat -> positive -> n -> n -> Assembly.blockinformation list ->
    Assembly.blockinformation list

  val zip_blocks :
    Assembly.blockinformation list -> Assembly.blockinformation list ->
    Assembly.blockinformation list -> Assembly.blockinformation list

  val prepare_blocks :
    Assembly.blockinformation list -> n -> Assembly.blockinformation list

  val file_backup :
    processor -> (string -> string option) -> (string ->
    Assembly.blockinformation list) -> Filesystem.path -> processor option

  val file_restore :
    processor -> Filesystem.path -> Filesystem.path ->
    Assembly.blockinformation list -> n * processor

  val list_directory_entries :
    Filesystem.path -> Filesystem.path list * Filesystem.path list
 end

module Version :
 sig
  val major : string

  val minor : string

  val build : string

  val version : string
 end

module Paths :
 sig
  val contains : char -> string -> bool

  val split : string -> string list

  val join : string list -> string

  val keep_component : string -> bool

  val components : string -> string list

  type relpath =
  | RelOk of string
  | RelDotDot
  | RelEmpty

  val relpath_rect : (string -> 'a1) -> 'a1 -> 'a1 -> relpath -> 'a1

  val relpath_rec : (string -> 'a1) -> 'a1 -> 'a1 -> relpath -> 'a1

  val restore_relpath : string -> relpath

  val ends_slash : string -> bool

  val with_slash : string -> string

  val is_below : string -> string -> bool

  val norm_dir : string -> string option

  val split_dir : string -> string * string
 end

module SinkRules :
 sig
  val code : char -> nat

  val lower : char -> char

  val lowercase : string -> string

  val printable : char -> bool

  val str_forall : (char -> bool) -> string -> bool

  val is_digit : char -> bool

  val is_lower_letter : char -> bool

  val is_local_host : string -> bool

  type protocol_check =
  | ProtoOk
  | ProtoClear
  | ProtoUnsupported

  val protocol_check_rect : 'a1 -> 'a1 -> 'a1 -> protocol_check -> 'a1

  val protocol_check_rec : 'a1 -> 'a1 -> 'a1 -> protocol_check -> 'a1

  val check_protocol :
    string -> string -> bool -> string -> string -> protocol_check

  val host_char : char -> bool

  val valid_host : string -> bool

  val valid_port : string -> bool

  val valid_path : string -> bool

  val valid_remote : string -> bool

  val valid_prefix : string -> bool

  val resolve_secret :
    (string -> string option) -> string option -> string option -> string
    option

  val has_inline_secret : string option -> string option -> bool

  val config_mode_ok : bool -> bool -> n -> bool

  val max_max_attempts : z

  val retry_int_ok : bool -> z -> bool

  val with_retry :
    Distribution.retrypolicy -> z option -> z option -> z option -> z option
    -> Distribution.retrypolicy

  val unique_names_from :
    ('a1 -> string) -> string list -> 'a1 option list -> 'a1 option list

  val unique_names : ('a1 -> string) -> 'a1 option list -> 'a1 option list

  val names_of : ('a1 -> string) -> 'a1 option list -> string list
 end

module KeyringRules :
 sig
  val in_range : nat -> nat -> char -> bool

  val is_hex : char -> bool

  val upper : char -> char

  val uppercase : string -> string

  val is_blank : char -> bool

  val drop_blanks : string -> string

  val trim_right : string -> string

  val trim : string -> string

  val remove_spaces : string -> string

  val fingerprint_clean : string -> string

  val is_hex_string : string -> bool

  val fingerprint : string -> string option

  val is_upper_hex : char -> bool

  val insert_uniq : string -> string list -> string list

  val sort_uniq : string list -> string list

  type recipients_result =
  | RecOk of string list
  | RecBad of string
  | RecFew

  val recipients_result_rect :
    (string list -> 'a1) -> (string -> 'a1) -> 'a1 -> recipients_result -> 'a1

  val recipients_result_rec :
    (string list -> 'a1) -> (string -> 'a1) -> 'a1 -> recipients_result -> 'a1

  val first_bad : string list -> string option

  val fingerprints_of : string list -> string list

  val recipient_list : string list -> recipients_result

  type payload = { p_version : string; p_my_id : string; p_kid : string;
                   p_data_key : string; p_name_key : string;
                   p_recipients : string list }

  val p_version : payload -> string

  val p_my_id : payload -> string

  val p_kid : payload -> string

  val p_data_key : payload -> string

  val p_name_key : payload -> string

  val p_recipients : payload -> string list

  type kr_result =
  | KrOk of string * string * string list
  | KrErr of string

  val kr_result_rect :
    (string -> string -> string list -> 'a1) -> (string -> 'a1) -> kr_result
    -> 'a1

  val kr_result_rec :
    (string -> string -> string list -> 'a1) -> (string -> 'a1) -> kr_result
    -> 'a1

  val keyring_version : string

  val hex_key : string -> string -> string option

  val check_payload : string -> string -> payload -> kr_result

  val load_keyring :
    (string -> string -> payload option) -> string -> string -> string ->
    string -> kr_result
 end

module RelchunksRules :
 sig
  type copy = { csink : string; cstored : string }

  val csink : copy -> string

  val cstored : copy -> string

  type challenge = { cnumber : z; cexpected : string }

  val cnumber : challenge -> z

  val cexpected : challenge -> string

  type chunk = { ccid : z; ckey : string; csha3 : string;
                 csegments : string list; ccopies : copy list; clast : 
                 z; cchallenges : challenge list }

  val ccid : chunk -> z

  val ckey : chunk -> string

  val csha3 : chunk -> string

  val csegments : chunk -> string list

  val ccopies : chunk -> copy list

  val clast : chunk -> z

  val cchallenges : chunk -> challenge list

  val has_sink : string -> copy list -> bool

  val merge_chunk : chunk -> chunk -> chunk option

  val find_key : string -> chunk list -> chunk option

  val merge_step :
    chunk list -> (chunk list * string list) -> chunk -> chunk list * string
    list

  val insert_cid : chunk -> chunk list -> chunk list

  val sort_cid : chunk list -> chunk list

  val merge : chunk list -> chunk list -> chunk list * string list

  val step_result : chunk list -> chunk -> chunk

  val step_conflict : chunk list -> chunk -> string list

  val take_challenge : string -> chunk list -> (challenge * chunk list) option

  val extend_challenges : chunk -> challenge list -> chunk

  val sinks_of : string -> chunk list -> string list
 end

module ReaderRules :
 sig
  val cover : z -> (z * z) list -> z option

  val positive_lengths : (z * z) list -> bool

  val covers : z -> (z * z) list -> bool

  val total : (z * z) list -> z

  val read_len : z -> z -> z -> z

  val plan : (z * z) list -> z -> z -> z -> (z * z) list

  val search : (nat -> z) -> z -> nat -> nat -> nat -> nat
 end

module PolicyRules :
 sig
  val clean_aux : string list -> string list -> string list

  val clean_stack : string -> string list

  val clean_sub : string -> string

  val valid_glob : string -> bool

  val glob_match : string -> string -> bool

  type policy = { pol_repository : string; pol_namespaces : string list;
                  pol_snapshots : string list; pol_subpaths : string list }

  val pol_repository : policy -> string

  val pol_namespaces : policy -> string list

  val pol_snapshots : policy -> string list

  val pol_subpaths : policy -> string list

  val ns_ok : string list -> string -> bool

  val snapshot_ok : string list -> string -> bool

  val subpath_ok : string list -> string -> bool

  val policy_valid : policy -> bool

  val allowed : policy list -> string -> string -> string -> string -> bool
 end

module ListingRules :
 sig
  type ('e, 'k) seen =
  | Seen of 'e
  | Keep of 'k

  val seen_rect : ('a1 -> 'a3) -> ('a2 -> 'a3) -> ('a1, 'a2) seen -> 'a3

  val seen_rec : ('a1 -> 'a3) -> ('a2 -> 'a3) -> ('a1, 'a2) seen -> 'a3

  val decide :
    ('a1 -> 'a2) -> ('a2 -> 'a2 -> bool) -> bool -> 'a1 option -> ('a1, 'a2)
    seen option -> 'a1 option

  val dir_gone : ('a1 -> bool) -> 'a1 -> 'a1 option -> bool

  type 'a state =
  | Absent
  | Listed of 'a
  | Damaged

  val state_rect : 'a2 -> ('a1 -> 'a2) -> 'a2 -> 'a1 state -> 'a2

  val state_rec : 'a2 -> ('a1 -> 'a2) -> 'a2 -> 'a1 state -> 'a2

  type action =
  | NoWrite
  | Write
  | Refuse

  val action_rect : 'a1 -> 'a1 -> 'a1 -> action -> 'a1

  val action_rec : 'a1 -> 'a1 -> 'a1 -> action -> 'a1

  val plan : bool -> ('a1 -> bool) -> 'a1 state -> action
 end
