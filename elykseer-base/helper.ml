
external cpp_buffer_id : 'a -> 'b = "cpp_buffer_id"
  
(** the chunk will be stored in a subdirectory
    which is the last two chars of the cid (cid[-2], cid[-1]),
    in a subdirectory (cid[-4], cid[-3])
*)
external mk_cid_subdir : string -> string = "cpp_mk_cid_subdir"
