(* writes the test vectors of the access check of the CSI plugin (csi/policy.go) on stdout:
   random policies and requests with the verdict of theories/Policy.v.
   csi/policy_test.go checks the Go code against them; `dune test` fails if
   csi/testdata/policy_vectors.json is stale (dune promote to accept) *)

open Elykseer__Lxr

let st = Random.State.make [| 42 |]
let pick l = List.nth l (Random.State.int st (List.length l))
let some l = List.filter (fun _ -> Random.State.int st 3 = 0) l

let repos = [ "r"; "other" ]
let namespaces = [ "team-a"; "team-b"; "*"; ""; "team-a2" ]
let patterns = [ "latest"; "2026-*"; "*"; "pub*"; "*-*"; "a?"; "[ab]*"; "x\\y"; ""; "2026-12-01" ]
let snapshots = [ "latest"; "2026-12-01"; "public"; "a/b"; ""; "2025-01-01"; "ab"; "pub/lic"; "2026-" ]
let prefixes = [ "docs"; "data/public"; "data"; ""; "."; "/"; "a/../b"; "docs/"; "../x" ]
let subpaths = [ ""; "docs"; "docs/x"; "docsx"; "data"; "data2"; "data/public/z"; "data/public"; "docs/../secret";
                 "../.."; "//docs//x/"; "./docs"; "docs/."; "docs/.."; "a/b/../c"; "b"; "/"; "x"; "docs/x/../.." ]

let policy () =
  { PolicyRules.pol_repository = pick repos
  ; pol_namespaces = (match some namespaces with [] -> [ pick namespaces ] | l -> l)
  ; pol_snapshots = some patterns
  ; pol_subpaths = some prefixes }

let strs l = `List (List.map (fun s -> `String s) l)

let case () =
  let policies = List.init (Random.State.int st 4) (fun _ -> policy ()) in
  let repository = pick repos and namespace = pick namespaces and snapshot = pick snapshots and sub = pick subpaths in
  let allowed = PolicyRules.allowed policies repository namespace snapshot sub in
  Yojson.Basic.to_string
    (`Assoc [ "policies", `List (List.map (fun (p : PolicyRules.policy) ->
          `Assoc [ "repository", `String p.pol_repository; "namespaces", strs p.pol_namespaces
                 ; "snapshots", strs p.pol_snapshots; "subPaths", strs p.pol_subpaths ]) policies)
            ; "repository", `String repository; "namespace", `String namespace
            ; "snapshot", `String snapshot; "subPath", `String sub; "allowed", `Bool allowed ])

let () =
  print_string "{\"cases\": [\n";
  let n = 800 in
  for i = 1 to n do
    print_string (case ());
    print_string (if i < n then ",\n" else "\n")
  done;
  print_string "]}\n"
