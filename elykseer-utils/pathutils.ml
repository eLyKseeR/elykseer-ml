open Elykseer__Lxr

(* the rules are in theories/Paths.v *)
let restore_relpath fname =
  match Paths.restore_relpath fname with
  | Paths.RelOk p -> Ok p
  | Paths.RelDotDot -> Error (Printf.sprintf "file name '%s' contains '..'" fname)
  | Paths.RelEmpty -> Error (Printf.sprintf "file name '%s' is empty" fname)

let is_below ~base p = Paths.is_below base p
