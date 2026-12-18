open Elykseer__Lxr

type pl = (string * Assembly.blockinformation) list
type t = (string * Assembly.blockinformation list) list

(* groups the blocks by file, in n log n: per file the blocks are sorted by file
   position, numbered from 1, and returned in reverse order; files in reverse
   order of their names (theories/Environment.v) *)
let consolidate_files (bis : pl) : t = Environment.consolidate_files bis
