(* for Assembly.recall (axiom source_chunks in theories/Assembly.v): called with the
   identifier of an assembly before its chunks are read. lxr_restore --sources sets
   one that brings missing chunks into the chunk directory; by default there is none.
   shortcut: one hook for the whole process; pass it with the configuration once two
   assembly caches need different sources *)
let hook : (string -> unit) ref = ref (fun _ -> ())

let source aid chunks = !hook aid; chunks
