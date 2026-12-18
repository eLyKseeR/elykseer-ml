
From Stdlib Require extraction.Extraction.
Extraction Language OCaml.

From Stdlib Require Import ZArith NArith.
Open Scope positive_scope.

From LXR Require Import Assembly.
From LXR Require Import AssemblyCache.
From LXR Require Import Store.
From LXR Require Import Cstdio.
From LXR Require Import Configuration.
From LXR Require Import Conversion.
From LXR Require Import Distribution.
From LXR Require Import Environment.
From LXR Require Import Filesupport.
From LXR Require Import Filesystem.
From LXR Require Import Nchunks.
From LXR Require Import Processor.
From LXR Require Import Utilities.
From LXR Require Import Tracer.
From LXR Require Import Version.
From LXR Require Import Paths.
From LXR Require Import SinkRules.
From LXR Require Import KeyringRules.
From LXR Require Import Relchunks.
From LXR Require Import Reader.
From LXR Require Import Policy.
From LXR Require Import Listing.

From Stdlib Require Import ExtrOcamlBasic.
From Stdlib Require Import ExtrOcamlNativeString.


Extract Inductive bool => "bool" [ "true" "false" ].
Extract Inductive sumbool => "bool" ["true" "false"].
Extract Inductive option => option [ Some None ].

(** the following were found in: https://github.com/coq-contribs/zchinese
    and are very useful to convert standard OCaml 'int' into positive|N|Z *)

Extract Inlined Constant int => "int".

Extract Constant i2p =>
   "
    let rec i2p = function
       1 -> XH
     | n when n < 1 -> invalid_arg (""i2p: not positive: "" ^ string_of_int n)
     | n -> let n' = i2p (n/2) in if (n mod 2)=0 then XO n' else XI n'
     in i2p
   ".

Extract Constant p2i =>
   "
    let rec p2i = function
       XH -> 1
     | XO p -> 2*(p2i p)
     | XI p -> 2*(p2i p)+1
     in p2i
   ".

Extract Constant i2z =>
   "
    function
      0 -> Z0
    | n -> if n < 0 then Zneg (i2p (-n)) else Zpos (i2p n)
   ".

Extract Constant z2i =>
   "
    function
      Z0 -> 0
    | Zpos p -> p2i p
    | Zneg p -> -(p2i p)
   ".

Extract Constant i2n =>
   "
    function
      0 -> N0
    | n when n < 0 -> invalid_arg (""i2n: negative: "" ^ string_of_int n)
    | n -> Npos (i2p n)
   ".

Extract Constant n2i =>
   "
    function
      N0 -> 0
    | Npos p -> p2i p
   ".

Extract Constant i2s => "string_of_int".

Extract Constant rnd =>
   "
    function
     _ -> Elykseer_crypto.Random.random32 () |> Conversion.i2n
   ".

(* 256 random bits (not only 32 as before): an aid collision would let the
   key of the second assembly overwrite the key of the first in the key store *)
Extract Constant rnd256 =>
   "
   function
   x -> Elykseer_crypto.Key256.mk () |> Elykseer_crypto.Key256.to_hex |>
     String.cat x |>
     Elykseer_crypto.Sha3_256.string
   ".

Extract Constant chunk_identifier =>
   "fun config aid cid ->
      let s = (Configuration.my_id config) ^
              (string_of_int (Conversion.p2i cid)) ^
              aid in
      Elykseer_crypto.Sha3_256.string s
   ".

Extract Constant chunk_identifier_path =>
   "fun config aid cid -> let cident = chunk_identifier config aid cid in
      let subd = Elykseer_base.Helper.mk_cid_subdir cident in
      (Configuration.path_chunks config ^ ""/"" ^ subd ^ ""/"" ^ cident ^ "".lxr"")
   ".

Extract Constant Filesystem.path => "Mlcpp_filesystem.Filesystem.path".
Extract Constant Filesystem.Path.to_string => "Mlcpp_filesystem.Filesystem.Path.to_string".
Extract Constant Filesystem.Path.from_string => "Mlcpp_filesystem.Filesystem.Path.from_string".
Extract Constant Filesystem.Path.append => "Mlcpp_filesystem.Filesystem.Path.append".
Extract Constant Filesystem.Path.temp_directory => "Mlcpp_filesystem.Filesystem.Path.temp_directory".
Extract Constant Filesystem.Path.file_exists => "Mlcpp_filesystem.Filesystem.Path.exists".
Extract Constant Filesystem.Path.file_size => "fun p -> Conversion.i2n (Mlcpp_filesystem.Filesystem.Path.file_size p)".
Extract Constant Filesystem.Path.filename => "Mlcpp_filesystem.Filesystem.Path.filename".
Extract Constant Filesystem.Path.extension => "Mlcpp_filesystem.Filesystem.Path.extension".
Extract Constant Filesystem.Path.parent => "Mlcpp_filesystem.Filesystem.Path.parent".
Extract Constant Filesystem.Path.root => "Mlcpp_filesystem.Filesystem.Path.root".
Extract Constant Filesystem.Path.absolute => "Mlcpp_filesystem.Filesystem.Path.absolute".
Extract Constant Filesystem.Path.relative => "Mlcpp_filesystem.Filesystem.Path.relative".
Extract Constant Filesystem.Path.proximate => "Mlcpp_filesystem.Filesystem.Path.proximate".
Extract Constant Filesystem.Path.canonical => "Mlcpp_filesystem.Filesystem.Path.canonical".
Extract Constant Filesystem.Path.weakly_canonical => "Mlcpp_filesystem.Filesystem.Path.weakly_canonical".
Extract Constant Filesystem.Path.path_type => "Mlcpp_filesystem.Filesystem.Path.path_type".
Extract Constant Filesystem.Path.is_regular_file => "Mlcpp_filesystem.Filesystem.Path.is_regular_file".
Extract Constant Filesystem.Path.is_directory => "Mlcpp_filesystem.Filesystem.Path.is_directory".
Extract Constant Filesystem.Path.is_fifo => "Mlcpp_filesystem.Filesystem.Path.is_fifo".
Extract Constant Filesystem.Path.is_block_file => "Mlcpp_filesystem.Filesystem.Path.is_block_file".
Extract Constant Filesystem.Path.is_character_file => "Mlcpp_filesystem.Filesystem.Path.is_character_file".
Extract Constant Filesystem.Path.is_socket => "Mlcpp_filesystem.Filesystem.Path.is_socket".
Extract Constant Filesystem.Path.is_symlink => "Mlcpp_filesystem.Filesystem.Path.is_symlink".
Extract Constant Filesystem.Path.is_other => "Mlcpp_filesystem.Filesystem.Path.is_other".
Extract Constant Filesystem.Permissions.permissions => "Mlcpp_filesystem.Filesystem.Permissions.permissions".
Extract Constant Filesystem.Permissions.get => "Mlcpp_filesystem.Filesystem.Permissions.get".
Extract Constant Filesystem.Permissions.set => "Mlcpp_filesystem.Filesystem.Permissions.set".
Extract Constant Filesystem.Permissions.add => "Mlcpp_filesystem.Filesystem.Permissions.add".
Extract Constant Filesystem.Permissions.remove => "Mlcpp_filesystem.Filesystem.Permissions.remove".
Extract Constant Filesystem.Permissions.to_string => "Mlcpp_filesystem.Filesystem.Permissions.to_string".
Extract Constant Filesystem.Permissions.to_string => "Mlcpp_filesystem.Filesystem.Permissions.to_string".
Extract Constant Filesystem.Permissions.to_dec => "fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.Permissions.to_dec p)".
Extract Constant Filesystem.Permissions.to_oct => "fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.Permissions.to_oct p)".
Extract Constant Filesystem.Permissions.from_oct => "fun o -> Mlcpp_filesystem.Filesystem.Permissions.from_oct (Conversion.p2i o)".
Extract Constant Filesystem.get_cwd => "Mlcpp_filesystem.Filesystem.get_cwd".
Extract Constant Filesystem.set_cwd => "Mlcpp_filesystem.Filesystem.set_cwd".
Extract Constant Filesystem.copy => "Mlcpp_filesystem.Filesystem.copy".
Extract Constant Filesystem.copy_file => "Mlcpp_filesystem.Filesystem.copy_file".
Extract Constant Filesystem.copy_symlink => "Mlcpp_filesystem.Filesystem.copy_symlink".
Extract Constant Filesystem.create_directory => "Mlcpp_filesystem.Filesystem.create_directory".
Extract Constant Filesystem.create_directories => "Mlcpp_filesystem.Filesystem.create_directories".
Extract Constant Filesystem.create_hard_link => "Mlcpp_filesystem.Filesystem.create_hard_link".
Extract Constant Filesystem.create_symlink => "Mlcpp_filesystem.Filesystem.create_symlink".
Extract Constant Filesystem.create_directory_symlink => "Mlcpp_filesystem.Filesystem.create_directory_symlink".
Extract Constant Filesystem.equivalent => "Mlcpp_filesystem.Filesystem.equivalent".
Extract Constant Filesystem.hard_link_count => "fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.hard_link_count p)".
Extract Constant Filesystem.read_symlink => "Mlcpp_filesystem.Filesystem.read_symlink".
Extract Constant Filesystem.remove => "Mlcpp_filesystem.Filesystem.remove".
Extract Constant Filesystem.remove_all => "fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.remove_all p)".
Extract Constant Filesystem.rename => "Mlcpp_filesystem.Filesystem.rename".
Extract Constant Filesystem.resize_file => "fun p sz -> Mlcpp_filesystem.Filesystem.resize_file p (Conversion.n2i sz)".
Extract Constant Filesystem.space => "fun p -> List.map (fun i -> Conversion.i2n i) (Mlcpp_filesystem.Filesystem.space p)".
Extract Constant Filesystem.direntry => "Mlcpp_filesystem.Filesystem.direntry".
Extract Constant Filesystem.Direntry.as_path => "Mlcpp_filesystem.Filesystem.Direntry.as_path".
Extract Constant Filesystem.Direntry.direntry_exists => "Mlcpp_filesystem.Filesystem.Direntry.direntry_exists".
Extract Constant Filesystem.Direntry.is_regular_file => "Mlcpp_filesystem.Filesystem.Direntry.is_regular_file".
Extract Constant Filesystem.Direntry.is_block_file => "Mlcpp_filesystem.Filesystem.Direntry.is_block_file".
Extract Constant Filesystem.Direntry.is_character_file => "Mlcpp_filesystem.Filesystem.Direntry.is_character_file".
Extract Constant Filesystem.Direntry.is_directory => "Mlcpp_filesystem.Filesystem.Direntry.is_directory".
Extract Constant Filesystem.Direntry.is_fifo => "Mlcpp_filesystem.Filesystem.Direntry.is_fifo".
Extract Constant Filesystem.Direntry.is_other => "Mlcpp_filesystem.Filesystem.Direntry.is_other".
Extract Constant Filesystem.Direntry.is_socket => "Mlcpp_filesystem.Filesystem.Direntry.is_socket".
Extract Constant Filesystem.Direntry.is_symlink => "Mlcpp_filesystem.Filesystem.Direntry.is_symlink".
Extract Constant Filesystem.Direntry.file_size => "fun de -> Mlcpp_filesystem.Filesystem.Direntry.file_size de |> Conversion.i2n".
Extract Constant Filesystem.Direntry.hard_link_count => "fun de -> Mlcpp_filesystem.Filesystem.Direntry.hard_link_count de |> Conversion.i2n".
Extract Constant Filesystem.list_directory => "Mlcpp_filesystem.Filesystem.list_directory".

Extract Constant Cstdio.fptr => "Mlcpp_cstdio.Cstdio.File.file".
Extract Constant Cstdio.fopen =>
   "fun fname mode ->
      match Mlcpp_cstdio.Cstdio.File.fopen fname mode with
      | Ok fptr -> Some fptr
      | Error (errno, errstr) -> Printf.printf ""fopen '%s' error: %d/%s\n"" fname errno errstr; None
   ".
Extract Constant Cstdio.fclose =>
   "fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.fclose fptr with
      | Ok () -> Some ()
      | Error (errno, errstr) -> Printf.printf ""fclose error: %d/%s\n"" errno errstr; None
   ".
Extract Constant Cstdio.fflush =>
   "fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.fflush fptr with
      | Ok () -> Some fptr
      | Error (errno, errstr) -> Printf.printf ""fflush error: %d/%s\n"" errno errstr; None
   ".
Extract Constant Cstdio.ftell =>
   "fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.ftell fptr with
      | Ok pos -> Some (Conversion.i2n pos)
      | Error (errno, errstr) -> Printf.printf ""ftell error: %d/%s\n"" errno errstr; None
   ".
Extract Constant Cstdio.fseek =>
   "fun fptr pos ->
      match Mlcpp_cstdio.Cstdio.File.fseek fptr (Conversion.n2i pos) with
      | Ok () -> Some fptr
      | Error (errno, errstr) -> Printf.printf ""fseek error: %d/%s\n"" errno errstr; None
   ".
Extract Constant Cstdio.fread =>
   "fun fptr sz ->
      let b = Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i sz) in
      match Mlcpp_cstdio.Cstdio.File.fread b (Conversion.n2i sz) fptr with
      | Ok nread -> Some (Conversion.i2n nread, b)
      | Error (errno, errstr) -> Printf.printf ""fread error: %d/%s\n"" errno errstr; None
   ".
Extract Constant Cstdio.fwrite =>
   "fun fptr sz b ->
      match Mlcpp_cstdio.Cstdio.File.fwrite b (Conversion.n2i sz) fptr with
      | Ok nwritten -> Some (Conversion.i2n nwritten)
      | Error (errno, errstr) -> Printf.printf ""fwrite error: %d/%s\n"" errno errstr; None
   ".

Extract Constant Cstdio.cstdio_buffer => "Mlcpp_cstdio.Cstdio.File.Buffer.ta".

Extract Constant BufferEncrypted.buffer_t => "Mlcpp_cstdio.Cstdio.File.Buffer.ta".
Extract Constant BufferEncrypted.buffer_create => "fun n -> Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n)".
Extract Constant BufferEncrypted.buffer_len => "fun b -> Conversion.i2n (Mlcpp_cstdio.Cstdio.File.Buffer.size b)".
Extract Constant BufferEncrypted.calc_checksum => "fun b -> Elykseer_crypto.Sha3_256.buffer b".
Extract Constant BufferEncrypted.from_buffer => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant BufferEncrypted.to_buffer => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".

Extract Constant BufferPlain.buffer_t => "Mlcpp_cstdio.Cstdio.File.Buffer.ta".
Extract Constant BufferPlain.buffer_create => "fun n -> Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n)".
Extract Constant BufferPlain.buffer_len => "fun b -> Conversion.i2n (Mlcpp_cstdio.Cstdio.File.Buffer.size b)".
Extract Constant BufferPlain.calc_checksum => "fun b -> Elykseer_crypto.Sha3_256.buffer b".
Extract Constant BufferPlain.from_buffer => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant BufferPlain.to_buffer => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".

Extract Constant id_buffer_t_from_enc => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant id_buffer_t_from_full => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
(* decrypted assemblies are held as sealed, linearised slots (elykseer-base/slot_core.cpp) *)
Extract Constant sealed_slot => "Elykseer_base.Slot.t".
Extract Constant sealed_slot_len => "fun s -> Conversion.i2n (Elykseer_base.Slot.length s)".
Extract Constant sealed_slot_create => "fun n -> Elykseer_base.Slot.adopt (Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n))".
Extract Constant adopt_sealed => "fun b -> try Some (Elykseer_base.Slot.adopt b) with Elykseer_base.Assembly.Content_error _ -> None".
Extract Constant id_assembly_enc_buffer_t_from_buf => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant id_enc_from_buffer_t => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant id_assembly_full_buffer_from_writable => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".
Extract Constant id_assembly_full_ainfo_from_writable => "fun b -> Elykseer_base.Helper.cpp_buffer_id b".

(* AES-256-GCM: nonce = first 12 bytes of the 16-byte ivec; a negative count signals failure *)
Extract Constant cpp_encrypt_buffer => "fun b dlen saad siv spk -> if String.length siv < 24 then None else Elykseer_crypto.Aes256gcm.encrypt (Elykseer_crypto.Key96.from_hex (String.sub siv 0 24)) (Elykseer_crypto.Key256.from_hex spk) saad (Mlcpp_cstdio.Cstdio.File.Buffer.size b) b (Conversion.n2i dlen) |> fun (cnt, b') -> if cnt < 0 then None else Some (Conversion.i2n cnt, b')".
Extract Constant cpp_decrypt_buffer => "fun b saad siv spk -> if String.length siv < 24 then None else Elykseer_crypto.Aes256gcm.decrypt (Elykseer_crypto.Key96.from_hex (String.sub siv 0 24)) (Elykseer_crypto.Key256.from_hex spk) saad (Mlcpp_cstdio.Cstdio.File.Buffer.size b) b |> fun (cnt, b') -> if cnt < 0 then None else Some (Conversion.i2n cnt, b')".

Extract Constant cpp_mk_key256 => "fun () -> Elykseer_crypto.Key256.mk () |> Elykseer_crypto.Key256.to_hex".
Extract Constant cpp_mk_key128 => "fun () -> Elykseer_crypto.Key128.mk () |> Elykseer_crypto.Key128.to_hex".

Extract Constant assembly_add_content => (* BufferPlain.buffer_t -> N -> N -> AssemblyPlainWritable.B -> N. *)
   "
    fun src sz_N pos_N tgt ->
      let sz = Conversion.n2i sz_N
      and pos = Conversion.n2i pos_N in
      Elykseer_base.Assembly.add_content ~src:src ~sz:sz ~pos:pos ~tgt:tgt |> Conversion.i2n
   ".

Extract Constant assembly_get_content => (* AssemblyPlainSealed.B -> N -> N -> BufferPlain.buffer_t -> N. *)
   "
    fun src sz_N pos_N tgt ->
      let sz = Conversion.n2i sz_N
      and pos = Conversion.n2i pos_N in
      Elykseer_base.Slot.get ~src:src ~sz:sz ~pos:pos ~tgt:tgt |> Conversion.i2n
   ".

Extract Constant BufferEncrypted.copy_sz_pos =>
   "
    fun bsrc npos1 nsz btgt npos2 -> Conversion.i2n @@
      Mlcpp_cstdio.Cstdio.File.Buffer.copy_sz_pos bsrc ~pos1:(Conversion.n2i npos1) ~sz:(Conversion.n2i nsz) btgt ~pos2:(Conversion.n2i npos2)
   ".

Extract Constant BufferPlain.copy_sz_pos =>
   "
    fun bsrc npos1 nsz btgt npos2 -> Conversion.i2n @@
      Mlcpp_cstdio.Cstdio.File.Buffer.copy_sz_pos bsrc ~pos1:(Conversion.n2i npos1) ~sz:(Conversion.n2i nsz) btgt ~pos2:(Conversion.n2i npos2)
   ".

Extract Constant get_file_information =>
   "
    fun (c : Configuration.configuration) fn ->
        { fname = fn;
          fhash = Elykseer_crypto.Sha3_256.string (fn ^ c.my_id);
          fsize = Conversion.i2n (Elykseer_base.Fsutils.fsize fn);
          fowner = string_of_int (Elykseer_base.Fsutils.fowner fn);
          fpermissions = Conversion.i2n (Elykseer_base.Fsutils.fperm fn);
          fmodified = Elykseer_base.Fsutils.fmod fn;
          fchecksum = Elykseer_base.Fsutils.fchksum fn }
   ".

Extract Constant sha3_256 => "Elykseer_crypto.Sha3_256.string".

Extract Constant output_stdout => "fun ll m ->
   let _ = match ll with
   | Coq_debug -> print_string ""DEBUG ""
   | Coq_info -> print_string ""INFO ""
   | Coq_warning -> print_string ""WARNING ""
   | Coq_error -> print_string ""ERROR ""
   in
   print_endline m; Some ()".

Extract Constant s3_put_object => "fun c cr res lp ->
   Elykseer_base.S3access.put_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res ~file:lp |> Conversion.i2z".
Extract Constant s3_get_object => "fun c cr res lp ->
   Elykseer_base.S3access.get_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res ~file:lp |> Conversion.i2z".
Extract Constant s3_list_objects => "fun c cr prefix ->
   Elykseer_base.S3access.list_objects ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~prefix".

Extract Constant s3_head_object => "fun c cr res ->
   let code, n = Elykseer_base.S3access.head_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)".
Extract Constant s3_get_range => "fun c cr res key offset len ->
   let code, n, h = Elykseer_base.S3access.get_range ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))".

Extract Constant s3_delete_object => "fun c cr res ->
   Elykseer_base.S3access.delete_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res |> Conversion.i2z".
Extract Constant dav_put => "fun c cr res part lp ->
   Elykseer_base.Davaccess.put { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res ~part ~file:lp |> Conversion.i2z".
Extract Constant dav_get => "fun c cr res lp ->
   Elykseer_base.Davaccess.get { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res ~file:lp |> Conversion.i2z".
Extract Constant dav_head => "fun c cr res ->
   let code, n = Elykseer_base.Davaccess.head { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)".
Extract Constant dav_range => "fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Davaccess.range { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))".
Extract Constant dav_delete => "fun c cr res ->
   Elykseer_base.Davaccess.delete { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res |> Conversion.i2z".
Extract Constant dav_list => "fun c cr ->
   Elykseer_base.Davaccess.list { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~base:c.davbase".
Extract Constant sftp_put => "fun c cr res part lp ->
   Elykseer_base.Sftpaccess.put { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res ~part ~file:lp |> Conversion.i2z".
Extract Constant sftp_get => "fun c cr res lp ->
   Elykseer_base.Sftpaccess.get { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res ~file:lp |> Conversion.i2z".
Extract Constant sftp_head => "fun c cr res ->
   let code, n = Elykseer_base.Sftpaccess.head { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)".
Extract Constant sftp_range => "fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Sftpaccess.range { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))".
Extract Constant sftp_delete => "fun c cr res ->
   Elykseer_base.Sftpaccess.delete { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res |> Conversion.i2z".
Extract Constant sftp_list => "fun c cr ->
   Elykseer_base.Sftpaccess.list { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~base:c.sftpbase".
Extract Constant rclone_put => "fun c _ res part lp ->
   Elykseer_base.Rcloneaccess.put { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res ~part ~file:lp |> Conversion.i2z".
Extract Constant rclone_get => "fun c _ res lp ->
   Elykseer_base.Rcloneaccess.get { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res ~file:lp |> Conversion.i2z".
Extract Constant rclone_head => "fun c _ res ->
   let code, n = Elykseer_base.Rcloneaccess.head { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)".
Extract Constant rclone_range => "fun c _ res key offset len ->
   let code, n, h = Elykseer_base.Rcloneaccess.range { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))".
Extract Constant rclone_delete => "fun c _ res ->
   Elykseer_base.Rcloneaccess.delete { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res |> Conversion.i2z".
Extract Constant rclone_list => "fun c _ ->
   Elykseer_base.Rcloneaccess.list { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~base:(c.rcremote ^ "":"" ^ c.rcpath)".
Extract Constant imap_put => "fun c cr res lp ->
   Elykseer_base.Imapaccess.put { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res ~file:lp |> Conversion.i2z".
Extract Constant imap_get => "fun c cr res lp ->
   Elykseer_base.Imapaccess.get { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res ~file:lp |> Conversion.i2z".
Extract Constant imap_head => "fun c cr res ->
   let code, n = Elykseer_base.Imapaccess.head { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res in
   (Conversion.i2z code, Conversion.i2n n)".
Extract Constant imap_range => "fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Imapaccess.range { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))".
Extract Constant imap_delete => "fun c cr res ->
   Elykseer_base.Imapaccess.delete { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res |> Conversion.i2z".
Extract Constant imap_list => "fun c cr ->
   Elykseer_base.Imapaccess.list { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~prefix:c.imapprefix".

(* the tags next to the chunks *)
Extract Constant hmac_sha3_256 => "Elykseer_crypto.Hmac.Sha3_256.string".
Extract Constant buffer_mac => "fun key offset len b ->
   Elykseer_base.Curlio.mac ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len)
     (String.init (Mlcpp_cstdio.Cstdio.File.Buffer.size b) (Mlcpp_cstdio.Cstdio.File.Buffer.get b))".
Extract Constant write_file => "Elykseer_base.Curlio.write_new".
Extract Constant read_file => "Elykseer_base.Curlio.read_file".

Extract Constant source_chunks => "fun _ aid chunks -> Elykseer_base.Source_hook.source aid chunks".

Extract Constant timed => "fun f -> Elykseer_base.Parallel.timed Conversion.i2n f".
Extract Constant parallel_map => "fun f l -> Elykseer_base.Parallel.map f l".
Extract Constant race => "fun after ok cancelled f g ->
   Elykseer_base.Parallel.race (Conversion.n2i after) ok (fun us -> cancelled (Conversion.i2n us)) f g".

Extract Constant now_ms => "fun () -> Conversion.i2n (Elykseer_base.Clock.now_ms ())".
Extract Constant sleep_until => "fun due -> Conversion.i2n (Elykseer_base.Clock.sleep_until (Conversion.n2i due))".

(* extract into "lxr.ml" all named modules and definitions, and their dependencies *)
Extraction "lxr.ml"  Version Conversion Utilities Filesupport Nchunks Assembly
                     Tracer Configuration Environment Cstdio Filesystem
                     AssemblyCache Processor Store Distribution
                     Paths SinkRules KeyringRules RelchunksRules ReaderRules PolicyRules ListingRules.
